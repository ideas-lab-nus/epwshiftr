# Offline mocked helpers for unified incremental ERA5 store tests.

reanalysis_store_test__write_point_nc <- function(
    path,
    variable_nc,
    units,
    utc_time,
    values,
    grid_lat,
    grid_lon
) {
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    nc <- RNetCDF::create.nc(path)
    on.exit(RNetCDF::close.nc(nc), add = TRUE)
    RNetCDF::dim.def.nc(nc, "valid_time", length(utc_time))
    RNetCDF::var.def.nc(nc, "valid_time", "NC_DOUBLE", "valid_time")
    RNetCDF::att.put.nc(
        nc,
        "valid_time",
        "units",
        "NC_CHAR",
        "seconds since 1970-01-01 00:00:00"
    )
    RNetCDF::att.put.nc(nc, "valid_time", "calendar", "NC_CHAR", "standard")
    RNetCDF::var.put.nc(nc, "valid_time", as.numeric(utc_time))

    RNetCDF::var.def.nc(nc, "latitude", "NC_DOUBLE", character())
    RNetCDF::att.put.nc(nc, "latitude", "units", "NC_CHAR", "degrees_north")
    RNetCDF::var.put.nc(nc, "latitude", grid_lat)

    RNetCDF::var.def.nc(nc, "longitude", "NC_DOUBLE", character())
    RNetCDF::att.put.nc(nc, "longitude", "units", "NC_CHAR", "degrees_east")
    RNetCDF::var.put.nc(nc, "longitude", grid_lon)

    RNetCDF::var.def.nc(nc, variable_nc, "NC_DOUBLE", "valid_time")
    RNetCDF::att.put.nc(nc, variable_nc, "units", "NC_CHAR", units)
    RNetCDF::var.put.nc(nc, variable_nc, values)
    invisible(path)
}

reanalysis_store_test__write_geopot_nc <- function(
    path,
    z_value,
    grid_lat,
    grid_lon
) {
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    nc <- RNetCDF::create.nc(path)
    on.exit(RNetCDF::close.nc(nc), add = TRUE)
    RNetCDF::dim.def.nc(nc, "latitude", 1L)
    RNetCDF::dim.def.nc(nc, "longitude", 1L)
    RNetCDF::dim.def.nc(nc, "valid_time", 1L)
    RNetCDF::var.def.nc(nc, "latitude", "NC_DOUBLE", "latitude")
    RNetCDF::var.def.nc(nc, "longitude", "NC_DOUBLE", "longitude")
    RNetCDF::var.def.nc(nc, "valid_time", "NC_DOUBLE", "valid_time")
    RNetCDF::var.put.nc(nc, "latitude", grid_lat)
    RNetCDF::var.put.nc(nc, "longitude", grid_lon)
    RNetCDF::var.put.nc(nc, "valid_time", 0)
    RNetCDF::var.def.nc(
        nc,
        "z",
        "NC_DOUBLE",
        c("longitude", "latitude", "valid_time")
    )
    RNetCDF::att.put.nc(nc, "z", "units", "NC_CHAR", "m**2 s**-2")
    RNetCDF::var.put.nc(nc, "z", array(z_value, dim = c(1L, 1L, 1L)))
    invisible(path)
}

reanalysis_store_test__mock_cds <- function(
    env = parent.frame(),
    zip_payload = FALSE,
    z_value = 980.665
) {
    state <- new.env(parent = emptyenv())
    state$requests <- list()
    state$jobs <- new.env(parent = emptyenv())
    state$counter <- 0L

    manifest <- era5__variable_manifest()
    var_values <- c(
        tas = 293.15,
        tdps = 285.15,
        ps = 101325,
        uas = 3,
        vas = 4,
        rsds = 0,
        fdir = 0,
        rlds = 1080000,
        clt = 0.4,
        pr = 0.002
    )
    var_units <- c(
        tas = "K",
        tdps = "K",
        ps = "Pa",
        uas = "m s-1",
        vas = "m s-1",
        rsds = "J m-2",
        fdir = "J m-2",
        rlds = "J m-2",
        clt = "1",
        pr = "m"
    )

    testthat::local_mocked_bindings(
        cds__config = function(...) {
            list(
                url = "https://cds.example.invalid/api",
                key = "mock-test-key"
            )
        },
        cds__submit = function(dataset_id, request, ...) {
            state$counter <- state$counter + 1L
            job_id <- sprintf("mock-job-%04d", state$counter)
            rec <- list(
                job_id = job_id,
                dataset_id = dataset_id,
                request = request
            )
            state$requests[[state$counter]] <- rec
            state$jobs[[job_id]] <- rec
            list(
                dataset_id = dataset_id,
                request_id = job_id,
                monitor_url = paste0(
                    "https://cds.example.invalid/api/retrieve/v1/jobs/",
                    job_id
                ),
                status = "accepted"
            )
        },
        cds__wait = function(job, ...) {
            job$status <- "successful"
            job
        },
        cds__result = function(job, ...) {
            list(
                url = paste0(
                    "https://cds.example.invalid/asset/",
                    job$request_id
                ),
                job_id = job$request_id
            )
        },
        cds__download = function(asset, target, ...) {
            job_id <- basename(asset$url)
            rec <- state$jobs[[job_id]]
            req <- rec$request
            era_var <- req$variable[[1L]]
            if (identical(era_var, "geopotential")) {
                area <- req$area
                mid_lat <- mean(c(area[[1L]], area[[3L]]))
                mid_lon <- mean(c(area[[2L]], area[[4L]]))
                snap_lat <- round(mid_lat * 4) / 4
                snap_lon <- reanalysis__longitude(round(mid_lon * 4) / 4)
                reanalysis_store_test__write_geopot_nc(
                    target,
                    z_value = z_value,
                    grid_lat = snap_lat,
                    grid_lon = snap_lon
                )
                return(normalizePath(target, winslash = "/", mustWork = TRUE))
            }

            idx <- match(era_var, manifest$era_variable)
            cf_var <- manifest$variable_id[[idx]]
            nc_var <- manifest$aliases[[idx]][[1L]]

            if (
                identical(
                    rec$dataset_id,
                    "reanalysis-era5-single-levels-timeseries"
                )
            ) {
                bounds <- as.Date(strsplit(req$date, "/", fixed = TRUE)[[1L]])
                utc_time <- seq(
                    as.POSIXct(
                        sprintf("%s 00:00:00", bounds[[1L]]),
                        tz = "UTC"
                    ),
                    as.POSIXct(
                        sprintf("%s 23:00:00", bounds[[2L]]),
                        tz = "UTC"
                    ),
                    by = "hour"
                )
                grid_lat <- round(req$location$latitude * 4) / 4
                grid_lon <- reanalysis__longitude(
                    round(req$location$longitude * 4) / 4
                )
            } else {
                d_start <- as.Date(sprintf(
                    "%s-%s-%s",
                    req$year[[1L]],
                    req$month[[1L]],
                    req$day[[1L]]
                ))
                d_end <- as.Date(sprintf(
                    "%s-%s-%s",
                    req$year[[1L]],
                    req$month[[1L]],
                    req$day[[length(req$day)]]
                ))
                utc_time <- seq(
                    as.POSIXct(sprintf("%s 00:00:00", d_start), tz = "UTC"),
                    as.POSIXct(sprintf("%s 23:00:00", d_end), tz = "UTC"),
                    by = "hour"
                )
                area <- req$area
                grid_lat <- round(mean(c(area[[1L]], area[[3L]])) * 4) / 4
                grid_lon <- reanalysis__longitude(
                    round(mean(c(area[[2L]], area[[4L]])) * 4) / 4
                )
            }

            # Vary temperature slightly by latitude so distinct sites are verifiable.
            base_val <- unname(var_values[[cf_var]])
            if (identical(cf_var, "tas")) {
                base_val <- base_val + grid_lat * 0.1
            }
            vals <- rep(base_val, length(utc_time))
            dir.create(dirname(target), recursive = TRUE, showWarnings = FALSE)
            if (isTRUE(zip_payload) && nzchar(Sys.which("zip"))) {
                tmp_zip_dir <- tempfile("mock-arco-zip-")
                dir.create(tmp_zip_dir, recursive = TRUE, showWarnings = FALSE)
                on.exit(
                    unlink(tmp_zip_dir, recursive = TRUE, force = TRUE),
                    add = TRUE
                )
                nc_path <- file.path(tmp_zip_dir, "data.nc")
                reanalysis_store_test__write_point_nc(
                    nc_path,
                    variable_nc = nc_var,
                    units = unname(var_units[[cf_var]]),
                    utc_time = utc_time,
                    values = vals,
                    grid_lat = grid_lat,
                    grid_lon = grid_lon
                )
                old_wd <- setwd(tmp_zip_dir)
                on.exit(setwd(old_wd), add = TRUE)
                utils::zip(target, "data.nc", flags = "-q")
            } else {
                reanalysis_store_test__write_point_nc(
                    target,
                    variable_nc = nc_var,
                    units = unname(var_units[[cf_var]]),
                    utc_time = utc_time,
                    values = vals,
                    grid_lat = grid_lat,
                    grid_lon = grid_lon
                )
            }
            normalizePath(target, winslash = "/", mustWork = TRUE)
        },
        .env = env
    )
    state
}

test_that("unified reanalysis store appends cities and years incrementally with zero duplicate downloads", {
    store_dir <- withr::local_tempdir()
    mock <- reanalysis_store_test__mock_cds()

    city1 <- shift_site(
        "gz",
        lon = 113.2644,
        lat = 23.1291,
        metadata = list(timezone = 8, elevation = 41)
    )
    city2 <- shift_site(
        "sh",
        lon = 121.4737,
        lat = 31.2304,
        metadata = list(timezone = 8, elevation = 4)
    )
    city3 <- shift_site(
        "bj",
        lon = 116.4074,
        lat = 39.9042,
        metadata = list(timezone = 8, elevation = 55)
    )

    # First call: 2 cities x 2020 x 2 variables => 4 ARCO requests
    first <- reanalysis_store__acquire(
        source = shift_era5(2020, variables = c("tas", "ps")),
        sites = list(city1, city2),
        store = store_dir
    )
    expect_identical(first$access, "arco")
    expect_identical(first$downloaded_requests, 4L)
    expect_identical(first$acquired_series, 4L)
    expect_identical(first$reused_series, 0L)
    expect_identical(mock$counter, 4L)
    expect_true(file.exists(file.path(
        store_dir,
        "reanalysis",
        "reanalysis.duckdb"
    )))
    expect_true(file.exists(file.path(
        store_dir,
        "reanalysis",
        "parquet",
        "era5",
        "gz",
        "tas",
        "2020.parquet"
    )))

    # Repeat identical call => 0 downloads, 4 reused
    second <- reanalysis_store__acquire(
        source = shift_era5(2020, variables = c("tas", "ps")),
        sites = list(city1, city2),
        store = store_dir
    )
    expect_identical(second$downloaded_requests, 0L)
    expect_identical(second$reused_series, 4L)
    expect_identical(mock$counter, 4L)

    # Incremental append: add 3rd city + year 2019
    # Missing slices: city1/city2 x 2019 (4 requests) + city3 x 2019:2020 (2 contiguous requests) = 6
    third <- reanalysis_store__acquire(
        source = shift_era5(2019:2020, variables = c("tas", "ps")),
        sites = list(city1, city2, city3),
        store = store_dir
    )
    expect_identical(third$reused_series, 4L)
    expect_identical(third$acquired_series, 8L)
    expect_identical(third$downloaded_requests, 6L)
    expect_identical(mock$counter, 10L)

    # Read back multi-year series via store_parquet__read_chunks()
    gz_tas <- reanalysis_store__read_series(
        store_dir,
        site_id = "gz",
        variable_id = "tas",
        years = 2019:2020
    )
    expect_identical(gz_tas$units, "K")
    expect_false(anyDuplicated(gz_tas$data$utc_time) > 0L)
    expect_equal(
        unique(gz_tas$data$value),
        293.15 + 23.25 * 0.1,
        tolerance = 1e-12
    )
    expect_equal(nrow(gz_tas$data), (365L + 366L + 2L) * 24L)
})

test_that("shift_epw_reanalysis uses ARCO fast path, ZIP extraction, default precipitation, and shared store", {
    store_dir <- withr::local_tempdir()
    out_dir1 <- withr::local_tempdir()
    out_dir2 <- withr::local_tempdir()
    mock <- reanalysis_store_test__mock_cds(zip_payload = TRUE)

    site <- shift_site(
        "gz",
        lon = 113.2644,
        lat = 23.1291,
        metadata = list(timezone = 8, elevation = 41, country = "China")
    )

    res1 <- shift_epw_reanalysis(
        source = shift_era5(2020),
        sites = site,
        dir = out_dir1,
        store = store_dir
    )
    expect_identical(res1$status, "complete")
    expect_identical(mock$counter, 10L)
    expect_true(all(vapply(
        mock$requests,
        function(r) {
            identical(r$dataset_id, "reanalysis-era5-single-levels-timeseries")
        },
        logical(1L)
    )))

    epw1 <- EpwFile$new(res1$epw)$data()
    expect_equal(nrow(epw1), 8760L)
    # Default precipitation is total_water_equivalent: 0.002 m => 2 mm
    expect_equal(epw1$liquid_precip_depth, rep(2, 8760L))
    expect_equal(epw1$liquid_precip_rate, rep(1, 8760L))
    expect_equal(epw1$total_sky_cover, rep(4L, 8760L))

    receipt1 <- jsonlite::read_json(res1$receipt, simplifyVector = TRUE)
    expect_identical(receipt1$provenance$elevation_source, "explicit")
    expect_identical(receipt1$provenance$access, "arco")

    # Second run in a separate output dir sharing the same store makes 0 network calls
    res2 <- shift_epw_reanalysis(
        source = shift_era5(2020),
        sites = site,
        dir = out_dir2,
        precipitation = "missing",
        store = store_dir
    )
    expect_identical(res2$status, "complete")
    expect_identical(mock$counter, 10L)
    expect_equal(
        EpwFile$new(res2$epw)$data()$liquid_precip_depth,
        rep(999, 8760L)
    )
})

test_that("static ERA5 geopotential fallback computes z / 9.80665, caches once, and never guesses timezone", {
    store_dir <- withr::local_tempdir()
    out_dir1 <- withr::local_tempdir()
    out_dir2 <- withr::local_tempdir()
    mock <- reanalysis_store_test__mock_cds(z_value = 980.665)

    site_no_elev <- shift_site(
        "gz_auto",
        lon = 113.2644,
        lat = 23.1291,
        metadata = list(timezone = 8, country = "China")
    )
    res1 <- shift_epw_reanalysis(
        source = shift_era5(2020),
        sites = site_no_elev,
        dir = out_dir1,
        store = store_dir
    )
    expect_identical(res1$status, "complete")
    # 1 geopotential CDS request + 10 ARCO variable requests = 11 total
    expect_identical(mock$counter, 11L)
    geo_reqs <- Filter(
        function(r) identical(r$request$variable[[1L]], "geopotential"),
        mock$requests
    )
    expect_length(geo_reqs, 1L)
    expect_match(readLines(res1$epw, n = 1L), ",8,100$")

    receipt1 <- jsonlite::read_json(res1$receipt, simplifyVector = TRUE)
    expect_identical(receipt1$provenance$elevation_source, "era5_geopotential")
    expect_equal(receipt1$site$elevation, 100, tolerance = 1e-12)

    # Second site on the same 0.25-deg grid cell reuses cached geopotential (0 new geo requests)
    site_nearby <- shift_site(
        "gz_nearby",
        lon = 113.24,
        lat = 23.22,
        metadata = list(timezone = 8)
    )
    geo2 <- reanalysis_store__geopotential(
        store = store_dir,
        lat = site_nearby@lat,
        lon = site_nearby@lon
    )
    expect_true(geo2$reused)
    expect_equal(geo2$elevation_m, 100, tolerance = 1e-12)
    expect_identical(mock$counter, 11L)

    # Explicit elevation makes 0 geopotential requests
    site_explicit <- shift_site(
        "sh_exp",
        lon = 121.4737,
        lat = 31.2304,
        metadata = list(timezone = 8, elevation = 7)
    )
    res_exp <- shift_epw_reanalysis(
        source = shift_era5(2020),
        sites = site_explicit,
        dir = out_dir2,
        store = store_dir
    )
    expect_identical(res_exp$status, "complete")
    geo_reqs_after <- Filter(
        function(r) identical(r$request$variable[[1L]], "geopotential"),
        mock$requests
    )
    expect_length(geo_reqs_after, 1L)
    expect_identical(
        jsonlite::read_json(
            res_exp$receipt,
            simplifyVector = TRUE
        )$provenance$elevation_source,
        "explicit"
    )

    # elevation_source = "explicit" strictly rejects missing elevation even when
    # geopotential is already cached in `store` for that grid cell.
    expect_error(
        shift_epw_reanalysis(
            source = shift_era5(2020),
            sites = site_no_elev,
            dir = withr::local_tempdir(),
            store = store_dir,
            elevation_source = "explicit"
        ),
        "elevation"
    )

    # Missing timezone must ALWAYS abort (never guess from longitude)
    site_no_tz <- shift_site("no_tz", lon = 113.2644, lat = 23.1291)
    expect_error(
        shift_epw_reanalysis(
            source = shift_era5(2020),
            sites = site_no_tz,
            dir = withr::local_tempdir(),
            store = store_dir
        )
    )
})

test_that("shift_extract(shift_era5()) produces ShiftClimate and Stage 3 reanalysis__materialize reuses store with zero network calls", {
    store_dir <- withr::local_tempdir()
    withr::local_options(list(epwshiftr.dir_store = store_dir))
    mock <- reanalysis_store_test__mock_cds()

    site <- shift_site(epw = get_cache_epw(), id = "SIN")

    # Stage 1: shift_extract(shift_era5(...))
    climate <- shift_extract(
        shift_era5(2020, variables = c("tas", "ps")),
        sites = site,
        ui = shift_ui(progress = "none")
    )
    expect_true(S7::S7_inherits(climate, ShiftClimate))
    expect_identical(shift_status(climate), "extracted")
    expect_identical(mock$counter, 2L)

    extracted <- shift_data(climate, n = Inf)
    expect_s3_class(extracted, "data.table")
    expect_setequal(unique(extracted$variable_id), c("tas", "ps"))
    expect_gt(nrow(extracted), 17000L)

    # Repeating shift_extract reuses existing data with 0 network calls
    climate2 <- shift_extract(
        shift_era5(2020, variables = c("tas", "ps")),
        sites = site,
        ui = shift_ui(progress = "none")
    )
    expect_identical(mock$counter, 2L)
    expect_identical(shift_status(climate2), "extracted")

    # Stage 3: reanalysis__materialize() on the same store hydrates directly
    # from unified Parquet partitions with ZERO network calls
    local_mocked_bindings(
        cds__retrieve = function(...) stop("unexpected CDS retrieve"),
        cds__submit = function(...) stop("unexpected CDS submit")
    )
    stage <- shift_stage__new(ShiftFiles, "files", store_path = store_dir)
    recipe <- transform__recipe(daily_transform("isimip3basd"))
    cal <- reanalysis__materialize(
        stage,
        recipe,
        site,
        shift_era5(2020)
    )
    expect_true(S7::S7_inherits(cal, ShiftClimate))
    expect_identical(shift_status(cal), "extracted")
    expect_true(all(shift_inspect(cal, "coverage")$complete))
    cal_data <- shift_data(cal, n = Inf)
    expect_gt(nrow(cal_data), 360L)
    expect_true(all(cal_data$variable_id == "tas"))
})

test_that("reanalysis_store__normalize_sites accepts ShiftSites containers and CDS planning accepts arbitrary city coordinates", {
    s1 <- shift_site("a", lon = 113.2644, lat = 23.1291)
    s2 <- shift_site("b", lon = 121.4737, lat = 31.2304)
    collection <- shift_sites(s1, s2)
    normalized <- reanalysis_store__normalize_sites(collection)
    expect_length(normalized, 2L)
    expect_identical(normalized[[1L]]@id, "a")
    expect_identical(normalized[[2L]]@id, "b")

    plan_nearest <- shift_plan_reanalysis(
        shift_era5(2020, variables = "tas", frequency = "hour", access = "cds"),
        collection,
        dates = as.Date("2020-01-02")
    )
    expect_equal(nrow(plan_nearest$requests), 2L)
    idx_a <- which(vapply(
        plan_nearest$requests$site_ids,
        function(ids) "a" %in% ids,
        logical(1L)
    ))
    expect_equal(
        plan_nearest$requests$request[[idx_a]]$area,
        c(23.1291 + 0.125, 113.2644 - 0.125, 23.1291 - 0.125, 113.2644 + 0.125)
    )

    plan_bilinear <- shift_plan_reanalysis(
        shift_era5(2020, variables = "tas", frequency = "hour", access = "cds"),
        s1,
        dates = as.Date("2020-01-02"),
        extraction_method = "bilinear"
    )
    expect_equal(
        plan_bilinear$requests$request[[1L]]$area,
        c(23.1291 + 0.25, 113.2644 - 0.25, 23.1291 - 0.25, 113.2644 + 0.25)
    )
})

test_that("gridded CDS spatial interpolation acquires enclosing 0.25-deg cells and reuses Parquet slices", {
    store_dir <- withr::local_tempdir()
    submitted <- 0L
    seen_datasets <- character()
    seen_areas <- list()

    testthat::local_mocked_bindings(
        cds__config = function(...) {
            list(
                url = "https://cds.example.invalid/api",
                key = "mock-test-key"
            )
        },
        cds__submit = function(dataset_id, request, ...) {
            submitted <<- submitted + 1L
            seen_datasets <<- c(seen_datasets, dataset_id)
            seen_areas[[submitted]] <<- request$area
            list(
                dataset_id = dataset_id,
                request_id = sprintf("cds-grid-%03d", submitted),
                monitor_url = sprintf(
                    "https://cds.example.invalid/api/retrieve/v1/jobs/cds-grid-%03d",
                    submitted
                ),
                status = "accepted",
                request = request
            )
        },
        cds__wait = function(job, ...) {
            job$status <- "successful"
            job
        },
        cds__result = function(job, ...) {
            list(
                url = paste0(
                    "https://cds.example.invalid/asset/",
                    job$request_id
                ),
                request = job$request
            )
        },
        cds__download = function(asset, target, ...) {
            req <- asset$request
            d_start <- as.Date(sprintf(
                "%s-%s-%s",
                req$year[[1L]],
                req$month[[1L]],
                req$day[[1L]]
            ))
            d_end <- as.Date(sprintf(
                "%s-%s-%s",
                req$year[[1L]],
                req$month[[1L]],
                req$day[[length(req$day)]]
            ))
            utc_time <- seq(
                as.POSIXct(sprintf("%s 00:00:00", d_start), tz = "UTC"),
                as.POSIXct(sprintf("%s 23:00:00", d_end), tz = "UTC"),
                by = "hour"
            )
            dir.create(dirname(target), recursive = TRUE, showWarnings = FALSE)
            nc <- RNetCDF::create.nc(target)
            on.exit(RNetCDF::close.nc(nc), add = TRUE)
            RNetCDF::dim.def.nc(nc, "longitude", 2L)
            RNetCDF::dim.def.nc(nc, "latitude", 2L)
            RNetCDF::dim.def.nc(nc, "valid_time", length(utc_time))
            RNetCDF::var.def.nc(nc, "longitude", "NC_DOUBLE", "longitude")
            RNetCDF::var.def.nc(nc, "latitude", "NC_DOUBLE", "latitude")
            RNetCDF::var.def.nc(nc, "valid_time", "NC_DOUBLE", "valid_time")
            RNetCDF::att.put.nc(
                nc,
                "valid_time",
                "units",
                "NC_CHAR",
                "seconds since 1970-01-01 00:00:00"
            )
            RNetCDF::var.put.nc(nc, "longitude", c(113.0, 113.25))
            RNetCDF::var.put.nc(nc, "latitude", c(23.0, 23.25))
            RNetCDF::var.put.nc(nc, "valid_time", as.numeric(utc_time))
            RNetCDF::var.def.nc(
                nc,
                "t2m",
                "NC_DOUBLE",
                c("longitude", "latitude", "valid_time")
            )
            RNetCDF::att.put.nc(nc, "t2m", "units", "NC_CHAR", "K")
            # Corner temperatures: 280, 284 (lat 23.0); 288, 292 (lat 23.25)
            corners <- c(280, 284, 288, 292)
            RNetCDF::var.put.nc(
                nc,
                "t2m",
                array(
                    rep(corners, length(utc_time)),
                    dim = c(2L, 2L, length(utc_time))
                )
            )
            normalizePath(target, winslash = "/", mustWork = TRUE)
        }
    )

    site <- shift_site("interp_gz", lon = 113.125, lat = 23.0625)
    # Bilinear cannot use ARCO
    expect_error(
        reanalysis_store__acquire(
            shift_era5(2020, variables = "tas", access = "arco"),
            site,
            store = store_dir,
            extraction_method = "bilinear"
        ),
        "gridded CDS"
    )

    # Auto + bilinear routes to gridded CDS with +-0.25-deg bounding box
    res <- reanalysis_store__acquire(
        shift_era5(2020, variables = "tas"),
        site,
        store = store_dir,
        extraction_method = "bilinear"
    )
    expect_identical(res$access, "cds")
    expect_true(all(seen_datasets == "reanalysis-era5-single-levels"))
    # 12 months of 2020 + Dec 2019 + Jan 2021 = 14 monthly CDS requests
    expect_identical(submitted, 14L)
    expect_equal(
        seen_areas[[1L]],
        c(23.0625 + 0.25, 113.125 - 0.25, 23.0625 - 0.25, 113.125 + 0.25)
    )

    # Bilinear at lon midpoint (0.5) and lat quarter (0.25):
    # 0.75 * mean(280, 284) + 0.25 * mean(288, 292) = 0.75 * 282 + 0.25 * 290 = 284 K
    read <- reanalysis_store__read_series(
        store_dir,
        site_id = "interp_gz",
        variable_id = "tas",
        years = 2020L,
        extraction_method = "bilinear"
    )
    expect_equal(unique(read$data$value), 284, tolerance = 1e-12)

    # Second call reuses Parquet with 0 downloads
    res2 <- reanalysis_store__acquire(
        shift_era5(2020, variables = "tas"),
        site,
        store = store_dir,
        extraction_method = "bilinear"
    )
    expect_identical(res2$downloaded_requests, 0L)
    expect_identical(submitted, 14L)
})

test_that("Phase 1 end-to-end chain: shift_sites -> shift_extract(store) -> shift_data -> shift_epw_reanalysis -> shift_epw_aggregate -> shift_site preflight", {
    shared_store <- withr::local_tempdir()
    epw_dir <- withr::local_tempdir()
    tmy_dir <- withr::local_tempdir()
    mock <- reanalysis_store_test__mock_cds()

    cities_df <- data.frame(
        id = c("gz", "sg"),
        label = c("Guangzhou", "Singapore"),
        lon = c(113.2644, 103.8198),
        lat = c(23.1291, 1.3521),
        timezone = c(8, 8),
        elevation = c(41, 16),
        state = c("GD", "SG"),
        country = c("CHN", "SGP"),
        stringsAsFactors = FALSE
    )
    sites <- shift_sites(cities_df)
    expect_true(S7::S7_inherits(sites, ShiftSites))
    expect_identical(length(sites), 2L)

    # 1) Stage 1 extraction directly into an explicit shared_store without
    #    setting global epwshiftr.dir_store options.
    climate <- shift_extract(
        shift_era5(2019:2020),
        sites = sites,
        store = shared_store,
        ui = shift_ui(progress = "none")
    )
    expect_true(S7::S7_inherits(climate, ShiftClimate))
    expect_identical(
        climate@store_path,
        normalizePath(shared_store, winslash = "/", mustWork = TRUE)
    )
    expect_identical(shift_status(climate), "extracted")
    expect_true(S7::S7_inherits(climate@meta$site, ShiftSites))
    expect_identical(mock$counter, 20L)

    # Verify multi-site ShiftClimate printing and persisted run round-trip.
    climate_msg <- paste(
        cli::ansi_strip(capture.output(
            print(climate, width = 100L),
            type = "message"
        )),
        collapse = "\n"
    )
    expect_match(climate_msg, "gz", fixed = TRUE)
    expect_match(climate_msg, "sg", fixed = TRUE)

    # 2) shift_data() with variables and n filters on both live stage & persisted run.
    tas_preview <- shift_data(climate, variables = "tas", n = 25L)
    expect_s3_class(tas_preview, "data.table")
    expect_identical(nrow(tas_preview), 25L)
    expect_identical(unique(tas_preview$variable_id), "tas")

    full_subset <- shift_data(climate, variables = c("tas", "pr"), n = Inf)
    expect_setequal(unique(full_subset$site_id), c("gz", "sg"))
    expect_setequal(unique(full_subset$variable_id), c("tas", "pr"))
    expect_gt(nrow(full_subset), 35000L)

    reopened <- shift_get(climate@ids$run_id, store = shared_store)
    reopened_preview <- shift_data(reopened, variables = "tas", n = 10L)
    expect_identical(nrow(reopened_preview), 10L)
    expect_identical(unique(reopened_preview$variable_id), "tas")

    # 3) shift_epw_reanalysis() reuses shared_store with ZERO extra CDS/ARCO calls
    #    and defaults to precipitation = "total_water_equivalent".
    calls_before_epw <- mock$counter
    annual_epws <- shift_epw_reanalysis(
        shift_era5(2019:2020),
        sites = sites,
        dir = epw_dir,
        store = shared_store
    )
    expect_identical(mock$counter, calls_before_epw)
    expect_identical(nrow(annual_epws), 4L)
    expect_true(all(annual_epws$status == "complete"))
    expect_setequal(unique(annual_epws$site), c("gz", "sg"))

    # 4) shift_epw_aggregate() accepts ShiftSites filter and produces 8760h TMY EPWs.
    tmy_res <- suppressWarnings(shift_epw_aggregate(
        annual_epws,
        method = epw_aggregate("tmy"),
        dir = tmy_dir,
        sites = sites
    ))
    expect_identical(nrow(tmy_res), 2L)
    expect_true(all(tmy_res$status == "complete"))
    expect_true(all(tmy_res$n_years == 2L))
    expect_setequal(tmy_res$site, c("gz", "sg"))

    # 5) TMY EPWs pass straight into shift_site() & Stage 3 baseline preflight
    #    with timezone, elevation, and non-missing liquid_precip_depth intact.
    gz_tmy_path <- tmy_res[site == "gz", epw][[1L]]
    sg_tmy_path <- tmy_res[site == "sg", epw][[1L]]

    gz_site <- shift_site(epw = gz_tmy_path)
    sg_site <- shift_site(epw = sg_tmy_path)
    expect_equal(gz_site@metadata$timezone, 8)
    expect_equal(gz_site@metadata$elevation, 41)
    expect_equal(sg_site@metadata$timezone, 8)
    expect_equal(sg_site@metadata$elevation, 16)

    gz_weather <- epw_file_read(gz_tmy_path)$data()
    expect_identical(nrow(gz_weather), 8760L)
    expect_true(all(is.finite(gz_weather$liquid_precip_depth)))
    expect_true(all(gz_weather$liquid_precip_depth < 999))
    expect_equal(unique(gz_weather$liquid_precip_depth), 2, tolerance = 1e-6)

    preflight <- shift_batch__sites(shift_sites(gz_site, sg_site))
    expect_identical(nrow(preflight), 2L)
    expect_true(all(nzchar(preflight$checksum)))
})

test_that("in-year timestamp guard rejects padding-only years without committing", {
    tmp <- tempfile("reanalysis-inyear-guard-")
    on.exit(unlink(tmp, recursive = TRUE, force = TRUE), add = TRUE)

    site <- shift_site(
        "gz",
        lon = 113.3,
        lat = 23.1,
        metadata = list(timezone = 8, elevation = 41)
    )
    utc_2020 <- seq(
        as.POSIXct("2020-01-01 00:00:00", tz = "UTC"),
        as.POSIXct("2020-12-31 23:00:00", tz = "UTC"),
        by = "hour"
    )
    field_2020 <- data.table::data.table(
        utc_time = utc_2020,
        value = rep(295, length(utc_2020)),
        grid_lat = 23.0,
        grid_lon = 113.25,
        grid_dist_km = 0
    )

    expect_error(
        reanalysis_store__ingest_series(
            store = tmp,
            site = site,
            variable_id = "tas",
            years = c(2020L, 2021L),
            field_data = field_2020,
            units = "K",
            product = "single_levels",
            access = "arco",
            extraction_method = "nearest"
        ),
        "No in-year hourly ERA5 records"
    )

    # Neither 2021.parquet nor 2020.parquet should be committed on failure.
    pq_2021 <- reanalysis_store__parquet_path(
        reanalysis_store__root(tmp),
        "gz",
        "tas",
        2021L
    )
    expect_false(file.exists(pq_2021))
    rows <- reanalysis_store__query_series(tmp, site_ids = "gz")
    expect_identical(nrow(rows), 0L)

    # Valid single-year ingest succeeds and respects overwrite = FALSE.
    ingested <- reanalysis_store__ingest_series(
        store = tmp,
        site = site,
        variable_id = "tas",
        years = 2020L,
        field_data = field_2020,
        units = "K",
        overwrite = FALSE
    )
    expect_identical(nrow(ingested), 1L)
    expect_error(
        reanalysis_store__ingest_series(
            store = tmp,
            site = site,
            variable_id = "tas",
            years = 2020L,
            field_data = field_2020,
            units = "K",
            overwrite = FALSE
        )
    )
})

test_that("reanalysis_store__safe_slug disambiguates sanitized site IDs without disk collisions", {
    tmp <- tempfile("reanalysis-slug-collision-")
    on.exit(unlink(tmp, recursive = TRUE, force = TRUE), add = TRUE)

    expect_identical(reanalysis_store__safe_slug("city_a"), "city_a")
    expect_false(identical(
        reanalysis_store__safe_slug("city.a"),
        reanalysis_store__safe_slug("city_a")
    ))
    expect_match(reanalysis_store__safe_slug("city.a"), "^city_a_[0-9a-f]{8}$")

    s_dot <- shift_site(
        "city.a",
        lon = 113.3,
        lat = 23.1,
        metadata = list(timezone = 8, elevation = 10)
    )
    s_und <- shift_site(
        "city_a",
        lon = 121.5,
        lat = 31.2,
        metadata = list(timezone = 8, elevation = 20)
    )
    utc <- seq(
        as.POSIXct("2020-01-01 00:00:00", tz = "UTC"),
        as.POSIXct("2020-01-02 23:00:00", tz = "UTC"),
        by = "hour"
    )
    reanalysis_store__ingest_series(
        store = tmp,
        site = s_dot,
        variable_id = "tas",
        years = 2020L,
        field_data = data.table::data.table(
            utc_time = utc,
            value = rep(290, length(utc)),
            grid_lat = 23.0,
            grid_lon = 113.25,
            grid_dist_km = 0
        ),
        units = "K"
    )
    reanalysis_store__ingest_series(
        store = tmp,
        site = s_und,
        variable_id = "tas",
        years = 2020L,
        field_data = data.table::data.table(
            utc_time = utc,
            value = rep(305, length(utc)),
            grid_lat = 31.25,
            grid_lon = 121.5,
            grid_dist_km = 0
        ),
        units = "K"
    )

    r_dot <- reanalysis_store__read_series(tmp, "city.a", "tas", 2020L)
    r_und <- reanalysis_store__read_series(tmp, "city_a", "tas", 2020L)
    expect_false(identical(r_dot$path, r_und$path))
    expect_equal(unique(r_dot$data$value), 290)
    expect_equal(unique(r_und$data$value), 305)
})

test_that("shift_extract(shift_era5(...)) records non-resumable step so shift_resume() fails cleanly", {
    tmp <- tempfile("reanalysis-nonresumable-")
    on.exit(unlink(tmp, recursive = TRUE, force = TRUE), add = TRUE)
    reanalysis_store_test__mock_cds()

    site <- shift_site(
        "gz",
        lon = 113.3,
        lat = 23.1,
        metadata = list(timezone = 8, elevation = 41)
    )
    climate <- shift_extract(
        shift_era5(2020L, variables = "tas"),
        sites = site,
        store = tmp,
        ui = shift_ui(progress = "none")
    )
    run_id <- climate@ids$run_id
    run_store <- shift_inspect__store(tmp, create = FALSE)
    on.exit(try(run_store$close(), silent = TRUE), add = TRUE)

    step <- shift_run_store__latest_step(run_store, run_id)
    expect_false(isTRUE(step$resumable[[1L]]))
    expect_match(
        step$nonresumable_reason[[1L]],
        "shift_extract\\(\\) is called again"
    )

    # Simulate an interrupted run and verify shift_resume() gives a clear
    # non-resumable message rather than crashing on NULL input.
    shift_run_store__run_update(run_store, run_id, status = "failed")
    run_store$close()
    failed_run <- shift_get(run_id, store = tmp)
    expect_error(
        shift_resume(failed_run, ui = shift_ui(progress = "none")),
        "cannot be resumed across sessions"
    )
})

test_that("reanalysis_store__geopotential keys by product, validates units, and isolates per-site failures", {
    tmp <- tempfile("reanalysis-geopot-units-")
    on.exit(unlink(tmp, recursive = TRUE, force = TRUE), add = TRUE)

    # Direct unit handling in reanalysis_store__read_geopotential_nc()
    write_geo <- function(path, val, units_attr = "m**2 s**-2") {
        nc <- RNetCDF::create.nc(path)
        on.exit(RNetCDF::close.nc(nc), add = TRUE)
        RNetCDF::dim.def.nc(nc, "latitude", 1L)
        RNetCDF::dim.def.nc(nc, "longitude", 1L)
        RNetCDF::var.def.nc(nc, "latitude", "NC_DOUBLE", "latitude")
        RNetCDF::var.def.nc(nc, "longitude", "NC_DOUBLE", "longitude")
        RNetCDF::var.put.nc(nc, "latitude", 23.0)
        RNetCDF::var.put.nc(nc, "longitude", 113.25)
        RNetCDF::var.def.nc(nc, "z", "NC_DOUBLE", c("longitude", "latitude"))
        if (!is.null(units_attr)) {
            RNetCDF::att.put.nc(nc, "z", "units", "NC_CHAR", units_attr)
        }
        RNetCDF::var.put.nc(nc, "z", array(val, dim = c(1L, 1L)))
        path
    }
    dir.create(tmp, recursive = TRUE, showWarnings = FALSE)
    g_m2s2 <- write_geo(file.path(tmp, "g1.nc"), 980.665, "m2/s2")
    g_m <- write_geo(file.path(tmp, "g2.nc"), 125.0, "m")
    g_bad <- write_geo(file.path(tmp, "g3.nc"), 500.0, "Pa")

    p1 <- reanalysis_store__read_geopotential_nc(g_m2s2, 23.1, 113.3)
    expect_equal(p1$elevation_m, 100.0, tolerance = 1e-12)
    p2 <- reanalysis_store__read_geopotential_nc(g_m, 23.1, 113.3)
    expect_equal(p2$elevation_m, 125.0, tolerance = 1e-12)
    expect_equal(p2$geopotential_m2_s2, 125.0 * 9.80665, tolerance = 1e-12)
    expect_error(
        reanalysis_store__read_geopotential_nc(g_bad, 23.1, 113.3),
        "Unsupported ERA5 geopotential units"
    )

    # Product-keyed geopotential cache separates single_levels and land.
    store_prod <- file.path(tmp, "store_prod")
    mock <- reanalysis_store_test__mock_cds(z_value = 980.665)
    geo_sl <- reanalysis_store__geopotential(
        store_prod,
        lat = 23.1,
        lon = 113.3,
        product = "single_levels"
    )
    expect_match(geo_sl$grid_key, "^single_levels:")
    n_after_sl <- mock$counter
    geo_land <- reanalysis_store__geopotential(
        store_prod,
        lat = 23.1,
        lon = 113.3,
        product = "land"
    )
    expect_match(geo_land$grid_key, "^land:")
    expect_identical(mock$counter, n_after_sl + 1L)
    expect_false(isTRUE(geo_land$reused))

    # Per-site error boundary for geopotential in shift_epw_reanalysis()
    store_err <- file.path(tmp, "store_err")
    out_err <- file.path(tmp, "out_err")
    testthat::local_mocked_bindings(
        reanalysis_store__geopotential = function(store, lat, lon, ...) {
            if (lat > 30) {
                cli::cli_abort("Simulated geopotential CDS failure")
            }
            list(
                grid_key = "single_levels:23.0000_113.2500",
                grid_lat = 23.0,
                grid_lon = 113.25,
                geopotential_m2_s2 = 402.07265,
                elevation_m = 41.0,
                asset_sha256 = "mock",
                elevation_source = "era5_geopotential",
                reused = FALSE
            )
        }
    )
    sites_mix <- shift_sites(
        shift_site(
            "fail_north",
            lon = 116.4,
            lat = 39.9,
            metadata = list(timezone = 8)
        ),
        shift_site(
            "ok_south",
            lon = 113.3,
            lat = 23.1,
            metadata = list(timezone = 8)
        )
    )
    res_mix <- suppressWarnings(shift_epw_reanalysis(
        shift_era5(2020L),
        sites = sites_mix,
        dir = out_err,
        store = store_err
    ))
    expect_identical(nrow(res_mix), 2L)
    expect_identical(res_mix[site == "fail_north", status][[1L]], "failed")
    expect_match(
        res_mix[site == "fail_north", error][[1L]],
        "Simulated geopotential CDS failure"
    )
    expect_true(file.exists(res_mix[site == "fail_north", receipt][[1L]]))
    expect_identical(res_mix[site == "ok_south", status][[1L]], "complete")
    expect_true(file.exists(res_mix[site == "ok_south", epw][[1L]]))
})

test_that("split monthly CDS reads abort when extraction grid coordinates shift across months", {
    tmp <- tempfile("reanalysis-cds-grid-shift-")
    on.exit(unlink(tmp, recursive = TRUE, force = TRUE), add = TRUE)

    site <- shift_site(
        "gz",
        lon = 113.3,
        lat = 23.1,
        metadata = list(timezone = 8, elevation = 41)
    )
    read_call <- 0L
    testthat::local_mocked_bindings(
        reanalysis_store__fetch_raw_asset = function(
            store,
            dataset_id,
            request,
            ...
        ) {
            list(
                path = file.path(tmp, "dummy.nc"),
                sha256 = state__hash(request),
                bytes = 100,
                asset_row = data.frame(
                    asset_id = state__hash(request),
                    product = "single_levels",
                    access = "cds",
                    variable_id = "tas",
                    site_key = "23.100000_113.300000",
                    year_start = 2020L,
                    year_end = 2020L,
                    request_hash = state__hash(request),
                    path = "dummy.nc",
                    sha256 = state__hash(request),
                    bytes = 100,
                    created_at = state__now_utc(),
                    stringsAsFactors = FALSE
                ),
                reused = FALSE
            )
        },
        reanalysis_store__read_raw_netcdf = function(...) {
            read_call <<- read_call + 1L
            glat <- if (read_call == 1L) 23.0 else 23.25
            t0 <- as.POSIXct("2020-01-01 00:00:00", tz = "UTC") +
                (read_call - 1L) * 3600
            list(
                data = data.table::data.table(
                    utc_time = t0,
                    value = 295,
                    grid_lat = glat,
                    grid_lon = 113.25,
                    grid_dist_km = 0
                ),
                units = "K",
                variable = "tas",
                grid_lat = glat,
                grid_lon = 113.25,
                grid_dist_km = 0
            )
        }
    )

    expect_error(
        reanalysis_store__acquire(
            shift_era5(2020L, variables = "tas", access = "cds"),
            sites = site,
            store = tmp,
            extraction_method = "nearest"
        ),
        "changed extraction grid coordinates"
    )
})

test_that("reanalysis store validates timezone, circular longitude, and missing table guard", {
    tmp <- tempfile("reanalysis-nits-")
    on.exit(unlink(tmp, recursive = TRUE, force = TRUE), add = TRUE)

    # Circular longitude equality across the antimeridian
    expect_true(reanalysis_store__coords_equal(23.1, 180, 23.1, -180))
    expect_true(reanalysis_store__coords_equal(
        23.1,
        179.9999999,
        23.1,
        -179.9999999
    ))
    expect_false(reanalysis_store__coords_equal(23.1, 179.9, 23.1, -179.9))

    # Missing reanalysis_series table in an existing DuckDB file aborts cleanly
    empty_store <- file.path(tmp, "empty_db")
    dir.create(reanalysis_store__root(empty_store), recursive = TRUE)
    conn <- ddb_connect(
        reanalysis_store__db_path(empty_store),
        read_only = FALSE
    )
    ddb_disconnect(conn)
    expect_error(
        reanalysis_store__read_series(empty_store, "gz", "tas", 2020L),
        "no indexed series"
    )

    # Invalid site@metadata$timezone is rejected in shift_extract(shift_era5(...))
    reanalysis_store_test__mock_cds()
    bad_site <- shift_site(
        "bad_tz",
        lon = 113.3,
        lat = 23.1,
        metadata = list(timezone = "UTC+8")
    )
    expect_error(
        shift_extract(
            shift_era5(2020L, variables = "tas"),
            sites = bad_site,
            store = file.path(tmp, "tz_store"),
            ui = shift_ui(progress = "none")
        ),
        "timezone"
    )
})

test_that("Stage 1 -> Stage 3 shift_epw_future(calibration = shift_era5(), store = shared_store) achieves 0 CDS calls via root store and coordinate fallback", {
    skip_on_cran()
    local_test_cache()

    tmp <- tempfile("reanalysis-stage1-to-stage3-")
    on.exit(unlink(tmp, recursive = TRUE, force = TRUE), add = TRUE)
    shared_store <- file.path(tmp, "shared_store")
    epw_dir <- file.path(tmp, "annual_epws")
    tmy_dir <- file.path(tmp, "tmy_epws")
    future_dir <- file.path(tmp, "future_epws")
    nc_dir <- file.path(tmp, "cmip6_nc")
    cache_dir <- file.path(tmp, "cache")
    dir.create(nc_dir, recursive = TRUE, showWarnings = FALSE)
    dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
    withr::local_options(epwshiftr.dir_cache = cache_dir)

    mock_cds <- reanalysis_store_test__mock_cds()

    # Stage 1: populate shared_store with ERA5 2019:2020 under site_id = "Singapore"
    # (within the local CMIP6 fixture grid lon = [103.5, 104.5], lat = [1.0, 2.0]).
    stage1_site <- shift_site(
        id = "Singapore",
        lon = 103.98,
        lat = 1.37,
        metadata = list(timezone = 8, elevation = 16, country = "Singapore")
    )
    climate <- shift_extract(
        shift_era5(2019:2020),
        sites = stage1_site,
        store = shared_store,
        ui = shift_ui(progress = "none")
    )
    expect_true(S7::S7_inherits(climate, ShiftClimate))
    expect_identical(mock_cds$counter, 10L)

    # Stage 2: synthesize reference EPWs + TMY EPW from shared_store (0 CDS calls).
    # Loading baseline_sites from TMY EPW assigns id = "Singapore-tmy" at the
    # exact same coordinates (103.98, 1.37) as Stage 1 "Singapore".
    annual_epws <- shift_epw_reanalysis(
        shift_era5(2019:2020),
        sites = stage1_site,
        dir = epw_dir,
        store = shared_store
    )
    tmy <- suppressWarnings(shift_epw_aggregate(
        annual_epws,
        method = epw_aggregate("tmy"),
        dir = tmy_dir
    ))
    expect_identical(mock_cds$counter, 10L)

    baseline_sites <- shift_sites(tmy$epw)
    expect_false(identical(baseline_sites@sites[[1L]]@id, stage1_site@id))
    expect_equal(
        baseline_sites@sites[[1L]]@lat,
        stage1_site@lat,
        tolerance = 1e-6
    )
    expect_equal(
        baseline_sites@sites[[1L]]@lon,
        stage1_site@lon,
        tolerance = 1e-6
    )

    # Build minimal local daily CMIP6 NetCDF fixtures for daily_transform("qm_morphing")
    # (which requires daily `tas` for model_future, model_historical, and observed_reference).
    fut_nc <- file.path(nc_dir, "tas_day_2060.nc")
    hist_nc <- file.path(nc_dir, "tas_day_2019_2020.nc")
    write_local_cmip6_netcdf_fixture(
        fut_nc,
        year = 2060L,
        variable_id = "tas",
        n_years = 1L,
        frequency = "day"
    )
    write_local_cmip6_netcdf_fixture(
        hist_nc,
        year = 2019L,
        variable_id = "tas",
        n_years = 2L,
        frequency = "day"
    )

    make_cmip_doc <- function(path, exp_id, act_id, dt_start, dt_end) {
        doc <- esgf_test__file_docs(
            basename(path),
            opendap_url = path,
            download_url = path,
            variable_id = "tas",
            datetime_start = dt_start,
            datetime_end = dt_end
        )
        doc$checksum <- checksum_file(path)
        doc$size <- file.size(path)
        doc$activity_id <- act_id
        doc$source_id <- "EC-Earth3"
        doc$experiment_id <- exp_id
        doc$variant_label <- "r1i1p1f1"
        doc$grid_label <- "gr"
        doc$frequency <- "day"
        doc$table_id <- "day"
        doc$dataset_id <- sprintf("ds-%s-tas", exp_id)
        doc$master_id <- sprintf("ms-%s-tas", exp_id)
        doc$instance_id <- sprintf("inst-%s-tas.v1", exp_id)
        doc$tracking_id <- sprintf("hdl:test/%s-tas", exp_id)
        doc$id <- sprintf("%s-tas|%s", exp_id, doc$dataset_id)
        doc
    }
    fut_doc <- make_cmip_doc(
        fut_nc,
        "ssp585",
        "ScenarioMIP",
        "2060-01-01T00:00:00Z",
        "2060-12-31T23:59:59Z"
    )
    hist_doc <- make_cmip_doc(
        hist_nc,
        "historical",
        "CMIP",
        "2019-01-01T00:00:00Z",
        "2020-12-31T23:59:59Z"
    )

    ds_exps <- character()
    testthat::local_mocked_bindings(
        query__collect = function(
            index_node,
            params,
            required_fields = NULL,
            ...
        ) {
            type <- query_param__value(params$type())
            exps <- as.character(shift_test__param_value(
                params,
                "experiment_id"
            ))
            exps <- exps[!is.na(exps) & nzchar(exps)]
            if (identical(type, "Dataset")) {
                ds_exps <<- exps
                docs <- data.table::rbindlist(
                    lapply(
                        if (length(exps)) exps else c("ssp585", "historical"),
                        function(ex) {
                            d <- esgf_test__dataset_docs("tas")
                            d$source_id <- "EC-Earth3"
                            d$experiment_id <- ex
                            d$variant_label <- "r1i1p1f1"
                            d$grid_label <- "gr"
                            d$frequency <- "day"
                            d$table_id <- "day"
                            d$activity_id <- if (identical(ex, "historical")) {
                                "CMIP"
                            } else {
                                "ScenarioMIP"
                            }
                            d
                        }
                    ),
                    fill = TRUE
                )
            } else {
                req_exps <- if (length(exps)) exps else ds_exps
                docs <- if ("historical" %in% req_exps) {
                    as.data.frame(hist_doc)
                } else {
                    as.data.frame(fut_doc)
                }
            }
            fields <- query_param__value(params$fields())
            if (is.null(fields) || identical(fields, "*")) {
                fields <- names(docs)
            }
            params$fields(unique(c(fields, required_fields)))
            response <- esgf_test__response(docs)
            list(
                response = response,
                docs = response$response$docs,
                parameter = params
            )
        }
    )

    # Stage 3: shift_epw_future(..., calibration = shift_era5(2019:2020), store = shared_store)
    # MUST make 0 CDS network calls despite running in a child store beneath
    # <shared_store>/batches/<batch_id>/... AND using a different site_id!
    cds_before_stage3 <- mock_cds$counter
    batch <- shift_epw_future(
        sites = baseline_sites,
        climate = shift_cmip6(
            model = "EC-Earth3",
            scenarios = "ssp585",
            member = "r1i1p1f1",
            grid = "gr",
            frequency = "day",
            table = "day",
            index_nodes = "https://example.org"
        ),
        periods = list(`2060s` = 2060L),
        transform = daily_transform("qm_morphing"),
        reference = shift_reference(2019:2020),
        calibration = shift_era5(2019:2020),
        dir = future_dir,
        store = shared_store,
        control = shift_control(strict = FALSE),
        ui = shift_ui(progress = "none")
    )

    expect_identical(mock_cds$counter, cds_before_stage3)
    expect_identical(shift_status(batch), "completed")
    outs <- shift_outputs(batch)
    expect_identical(nrow(outs), 1L)
    expect_true(file.exists(outs$export_path[[1L]]))
})

test_that("reanalysis_store__acquire() reuses cached Parquet via coordinate fallback for renamed sites with 0 downloads", {
    store_dir <- withr::local_tempdir()
    out_epw <- withr::local_tempdir()
    mock <- reanalysis_store_test__mock_cds()

    orig_site <- shift_site(
        "gz_orig",
        lon = 113.2644,
        lat = 23.1291,
        metadata = list(timezone = 8, elevation = 41, country = "China")
    )
    climate1 <- shift_extract(
        shift_era5(2020L),
        sites = orig_site,
        store = store_dir,
        ui = shift_ui(progress = "none")
    )
    expect_true(S7::S7_inherits(climate1, ShiftClimate))
    expect_identical(mock$counter, 10L)

    # Renamed site at identical coordinates reuses cached Parquet in both
    # shift_epw_reanalysis() and shift_extract(shift_era5(...)) with 0 downloads.
    renamed_site <- shift_site(
        "gz_renamed",
        lon = 113.2644,
        lat = 23.1291,
        metadata = list(timezone = 8, elevation = 41, country = "China")
    )
    res_epw <- shift_epw_reanalysis(
        source = shift_era5(2020L),
        sites = renamed_site,
        dir = out_epw,
        store = store_dir
    )
    expect_identical(res_epw$status, "complete")
    expect_identical(mock$counter, 10L)

    climate2 <- shift_extract(
        shift_era5(2020L, variables = c("tas", "ps")),
        sites = renamed_site,
        store = store_dir,
        ui = shift_ui(progress = "none")
    )
    expect_true(S7::S7_inherits(climate2, ShiftClimate))
    expect_identical(mock$counter, 10L)
    expect_identical(climate2@meta$reanalysis_store$downloaded_requests, 0L)
    expect_identical(climate2@meta$reanalysis_store$reused_series, 2L)

    # Circular longitude match across antimeridian (180 vs -180) also reuses cache.
    dl_east <- shift_site(
        "fiji_pos180",
        lon = 180,
        lat = -16.5,
        metadata = list(timezone = 12, elevation = 5)
    )
    dl_west <- shift_site(
        "fiji_neg180",
        lon = -180,
        lat = -16.5,
        metadata = list(timezone = 12, elevation = 5)
    )
    acq1 <- reanalysis_store__acquire(
        shift_era5(2020L, variables = "tas"),
        sites = dl_east,
        store = store_dir
    )
    expect_identical(acq1$downloaded_requests, 1L)
    count_after_dl <- mock$counter
    acq2 <- reanalysis_store__acquire(
        shift_era5(2020L, variables = "tas"),
        sites = dl_west,
        store = store_dir
    )
    expect_identical(acq2$downloaded_requests, 0L)
    expect_identical(acq2$reused_series, 1L)
    expect_identical(mock$counter, count_after_dl)
})

# vim: fdm=marker :
