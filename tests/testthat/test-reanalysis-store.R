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
    expect_identical(receipt1$elevation_source, "explicit")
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
    expect_identical(receipt1$elevation_source, "era5_geopotential")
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
        )$elevation_source,
        "explicit"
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

# vim: fdm=marker :
