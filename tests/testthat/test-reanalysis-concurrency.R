# Offline unit and multi-process mirai tests for bounded ERA5 concurrency,
# request deduplication, global-blocker fail-fast, and partial-failure recovery.

reanalysis_conc_test__write_point_nc <- function(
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

reanalysis_conc_test__write_grid_nc <- function(
    path,
    variable_nc,
    units,
    utc_time,
    grid_lats,
    grid_lons,
    base_value
) {
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    nc <- RNetCDF::create.nc(path)
    on.exit(RNetCDF::close.nc(nc), add = TRUE)
    RNetCDF::dim.def.nc(nc, "longitude", length(grid_lons))
    RNetCDF::dim.def.nc(nc, "latitude", length(grid_lats))
    RNetCDF::dim.def.nc(nc, "valid_time", length(utc_time))
    RNetCDF::var.def.nc(nc, "longitude", "NC_DOUBLE", "longitude")
    RNetCDF::var.def.nc(nc, "latitude", "NC_DOUBLE", "latitude")
    RNetCDF::var.def.nc(nc, "valid_time", "NC_DOUBLE", "valid_time")
    RNetCDF::att.put.nc(nc, "longitude", "units", "NC_CHAR", "degrees_east")
    RNetCDF::att.put.nc(nc, "latitude", "units", "NC_CHAR", "degrees_north")
    RNetCDF::att.put.nc(
        nc,
        "valid_time",
        "units",
        "NC_CHAR",
        "seconds since 1970-01-01 00:00:00"
    )
    RNetCDF::att.put.nc(nc, "valid_time", "calendar", "NC_CHAR", "standard")
    RNetCDF::var.put.nc(nc, "longitude", grid_lons)
    RNetCDF::var.put.nc(nc, "latitude", grid_lats)
    RNetCDF::var.put.nc(nc, "valid_time", as.numeric(utc_time))
    RNetCDF::var.def.nc(
        nc,
        variable_nc,
        "NC_DOUBLE",
        c("longitude", "latitude", "valid_time")
    )
    RNetCDF::att.put.nc(nc, variable_nc, "units", "NC_CHAR", units)
    arr <- array(
        base_value,
        dim = c(length(grid_lons), length(grid_lats), length(utc_time))
    )
    RNetCDF::var.put.nc(nc, variable_nc, arr)
    invisible(path)
}

# Local webfakes CDS/ARCO HTTP server serving real NetCDF payloads to separate
# mirai worker processes over loopback TCP without in-process mocking.
reanalysis_conc_test__http_server <- function(
    fixture_dir,
    year = 2020L,
    delay_sec = 0.05
) {
    testthat::skip_if_not_installed("webfakes")
    dir.create(fixture_dir, recursive = TRUE, showWarnings = FALSE)
    utc_time <- seq(
        as.POSIXct(sprintf("%04d-12-31 00:00:00", year - 1L), tz = "UTC"),
        as.POSIXct(sprintf("%04d-01-01 23:00:00", year + 1L), tz = "UTC"),
        by = "hour"
    )

    # Pre-generate deterministic point NetCDF fixtures for (var, lat_tag).
    specs <- list(
        list(
            key = "2m_temperature__231",
            nc_var = "t2m",
            units = "K",
            val = 295.15,
            lat = 23.0,
            lon = 113.25
        ),
        list(
            key = "surface_pressure__231",
            nc_var = "sp",
            units = "Pa",
            val = 101200,
            lat = 23.0,
            lon = 113.25
        ),
        list(
            key = "2m_temperature__399",
            nc_var = "t2m",
            units = "K",
            val = 285.15,
            lat = 40.0,
            lon = 116.5
        ),
        list(
            key = "surface_pressure__399",
            nc_var = "sp",
            units = "Pa",
            val = 101500,
            lat = 40.0,
            lon = 116.5
        )
    )
    fixture_paths <- list()
    for (sp in specs) {
        p <- file.path(fixture_dir, paste0(sp$key, ".nc"))
        vals <- sp$val + (seq_along(utc_time) %% 24L) * 0.1
        reanalysis_conc_test__write_point_nc(
            path = p,
            variable_nc = sp$nc_var,
            units = sp$units,
            utc_time = utc_time,
            values = vals,
            grid_lat = sp$lat,
            grid_lon = sp$lon
        )
        fixture_paths[[sp$key]] <- p
    }

    app <- webfakes::new_app()
    app$use(webfakes::mw_json())
    app$locals$fixture_paths <- fixture_paths
    app$locals$delay_sec <- delay_sec
    app$locals$jobs <- list()
    app$locals$post_count <- 0L
    app$locals$fail_key <- ""

    app$post("/admin/fail-key", function(req, res, locals) {
        body <- req$json
        locals$fail_key <- if (is.null(body$key)) "" else as.character(body$key)
        res$send_json(list(fail_key = locals$fail_key), auto_unbox = TRUE)
    })

    app$get("/admin/stats", function(req, res, locals) {
        res$send_json(
            list(posts = locals$post_count, fail_key = locals$fail_key),
            auto_unbox = TRUE
        )
    })

    app$post(
        "/api/retrieve/v1/processes/:dataset/execution",
        function(req, res, locals) {
            locals$post_count <- locals$post_count + 1L
            body <- req$json
            inputs <- body$inputs
            var_name <- as.character(inputs$variable)[[1L]]
            lat_tag <- as.integer(round(
                as.numeric(inputs$location$latitude)[[1L]] * 10
            ))
            key <- sprintf("%s__%d", var_name, lat_tag)
            job_id <- sprintf("job-%d", locals$post_count)
            locals$jobs[[job_id]] <- list(
                key = key,
                fail = nzchar(locals$fail_key) &&
                    identical(key, locals$fail_key)
            )
            if (is.numeric(locals$delay_sec) && locals$delay_sec > 0) {
                Sys.sleep(locals$delay_sec)
            }
            res$set_status(201L)$send_json(
                list(
                    status = "accepted",
                    links = list(list(
                        rel = "monitor",
                        href = paste0("/api/retrieve/v1/jobs/", job_id)
                    ))
                ),
                auto_unbox = TRUE
            )
        }
    )

    app$get("/api/retrieve/v1/jobs/:job", function(req, res, locals) {
        info <- locals$jobs[[req$params$job]]
        if (!is.null(info) && isTRUE(info$fail)) {
            return(res$send_json(
                list(
                    status = "failed",
                    message = paste0("simulated server error for ", info$key)
                ),
                auto_unbox = TRUE
            ))
        }
        res$send_json(list(status = "successful"), auto_unbox = TRUE)
    })

    app$get("/api/retrieve/v1/jobs/:job/results", function(req, res, locals) {
        info <- locals$jobs[[req$params$job]]
        fpath <- locals$fixture_paths[[info$key]]
        sz <- as.integer(file.info(fpath)$size)
        res$send_json(
            list(
                asset = list(
                    value = list(
                        href = paste0("/assets/", info$key),
                        `file:size` = sz
                    )
                )
            ),
            auto_unbox = TRUE
        )
    })

    app$get("/assets/:key", function(req, res, locals) {
        fpath <- locals$fixture_paths[[req$params$key]]
        raw_bytes <- readBin(
            fpath,
            what = "raw",
            n = file.info(fpath)$size
        )
        res$set_type("application/octet-stream")$send(raw_bytes)
    })

    webfakes::new_app_process(app)
}

test_that("shift_execution__reanalysis_workers resolves conservative default cap and explicit overrides", {
    withr::local_options(
        epwshiftr.mirai_workers = 4L,
        epwshiftr.reanalysis_workers = NULL
    )
    expect_identical(shift_execution__reanalysis_workers(), 3L)

    withr::local_options(
        epwshiftr.mirai_workers = 2L,
        epwshiftr.reanalysis_workers = NULL
    )
    expect_identical(shift_execution__reanalysis_workers(), 2L)

    withr::local_options(
        epwshiftr.mirai_workers = 1L,
        epwshiftr.reanalysis_workers = NULL
    )
    expect_identical(shift_execution__reanalysis_workers(), 1L)

    withr::local_options(
        epwshiftr.mirai_workers = 1L,
        epwshiftr.reanalysis_workers = 4L
    )
    expect_identical(shift_execution__reanalysis_workers(), 4L)
    expect_identical(shift_execution__reanalysis_workers(workers = 2L), 2L)

    # Worker settings pin both mirai_workers and reanalysis_workers to 1L.
    ws <- mirai_runtime__worker_settings()
    expect_identical(ws$epwshiftr.mirai_workers, 1L)
    expect_identical(ws$epwshiftr.reanalysis_workers, 1L)

    withr::local_options(epwshiftr.reanalysis_workers = 0L)
    expect_error(shift_execution__reanalysis_workers(), "positive|>=|greater")
})

test_that("multi-process mirai ERA5 acquisition matches serial output bit-for-bit and deduplicates co-located sites", {
    skip_on_cran()
    fixture_dir <- withr::local_tempdir()
    server <- reanalysis_conc_test__http_server(
        fixture_dir,
        year = 2020L,
        delay_sec = 0.05
    )
    on.exit(server$stop(), add = TRUE)

    withr::local_envvar(
        ECMWF_DATASTORES_URL = server$url("/api"),
        ECMWF_DATASTORES_KEY = "test-pat-token"
    )

    gz <- shift_site(
        "gz",
        lon = 113.3,
        lat = 23.1,
        metadata = list(timezone = 8, elevation = 41)
    )
    gz_alias <- shift_site(
        "gz_alias",
        lon = 113.3,
        lat = 23.1,
        metadata = list(timezone = 8, elevation = 41)
    )
    bj <- shift_site(
        "bj",
        lon = 116.4,
        lat = 39.9,
        metadata = list(timezone = 8, elevation = 55)
    )

    # Run with workers = 2L in real mirai worker processes + co-located alias.
    store_par <- withr::local_tempdir()
    withr::local_options(epwshiftr.reanalysis_workers = 2L)
    res_par <- reanalysis_store__acquire(
        source = shift_era5(
            2020L,
            variables = c("tas", "ps"),
            poll_interval = 0.01
        ),
        sites = list(gz, gz_alias, bj),
        store = store_par
    )
    expect_true(res_par$complete)
    expect_identical(res_par$workers, 2L)
    expect_identical(res_par$failed_series, 0L)
    expect_identical(nrow(res_par$failures), 0L)
    # 3 sites x 2 vars = 6 ingested series, but gz + gz_alias share coordinates
    # so only 4 unique remote requests are submitted.
    expect_identical(res_par$acquired_series, 6L)
    expect_identical(res_par$downloaded_requests, 4L)

    # Compare against serial workers = 1L run: values must match bit-for-bit.
    store_ser <- withr::local_tempdir()
    withr::local_options(epwshiftr.reanalysis_workers = 1L)
    res_ser <- reanalysis_store__acquire(
        source = shift_era5(
            2020L,
            variables = c("tas", "ps"),
            poll_interval = 0.01
        ),
        sites = list(gz, bj),
        store = store_ser
    )
    expect_identical(res_ser$workers, 1L)
    for (sid in c("gz", "bj")) {
        for (v in c("tas", "ps")) {
            s_par <- reanalysis_store__read_series(store_par, sid, v, 2020L)
            s_ser <- reanalysis_store__read_series(store_ser, sid, v, 2020L)
            expect_equal(s_par$data$value, s_ser$data$value, tolerance = 0)
            expect_identical(
                as.numeric(s_par$data$utc_time),
                as.numeric(s_ser$data$utc_time)
            )
        }
    }
    # Alias site has exact same data as gz.
    s_alias <- reanalysis_store__read_series(
        store_par,
        "gz_alias",
        "tas",
        2020L
    )
    s_gz <- reanalysis_store__read_series(store_par, "gz", "tas", 2020L)
    expect_equal(s_alias$data$value, s_gz$data$value, tolerance = 0)
})

test_that("shift_extract(shift_era5()) continues past slice failures and resumes cleanly under multi-worker mirai", {
    skip_on_cran()
    fixture_dir <- withr::local_tempdir()
    server <- reanalysis_conc_test__http_server(
        fixture_dir,
        year = 2020L,
        delay_sec = 0.02
    )
    on.exit(server$stop(), add = TRUE)

    withr::local_envvar(
        ECMWF_DATASTORES_URL = server$url("/api"),
        ECMWF_DATASTORES_KEY = "test-pat-token"
    )
    withr::local_options(epwshiftr.reanalysis_workers = 2L)

    # Inject transient failure for bj's surface_pressure only.
    h <- curl::new_handle()
    curl::handle_setheaders(h, "Content-Type" = "application/json")
    curl::handle_setopt(
        h,
        postfields = '{"key":"surface_pressure__399"}'
    )
    curl::curl_fetch_memory(server$url("/admin/fail-key"), handle = h)

    store_dir <- withr::local_tempdir()
    sites <- shift_sites(
        shift_site(
            "gz",
            lon = 113.3,
            lat = 23.1,
            metadata = list(timezone = 8, elevation = 41)
        ),
        shift_site(
            "bj",
            lon = 116.4,
            lat = 39.9,
            metadata = list(timezone = 8, elevation = 55)
        )
    )

    partial_climate <- shift_extract(
        shift_era5(2020L, variables = c("tas", "ps"), poll_interval = 0.01),
        sites = sites,
        store = store_dir,
        ui = shift_ui("none")
    )
    expect_identical(shift_status(partial_climate), "partial")
    expect_false(isTRUE(partial_climate@meta$complete))
    expect_identical(nrow(partial_climate@meta$failures), 1L)
    expect_identical(partial_climate@meta$failures$site_id, "bj")
    expect_identical(partial_climate@meta$failures$variable_id, "ps")
    expect_identical(partial_climate@meta$reanalysis_store$acquired_series, 3L)
    expect_identical(partial_climate@meta$reanalysis_store$failed_series, 1L)
    expect_true(
        "reanalysis_incomplete_acquisition" %in%
            partial_climate@diagnostics$code
    )
    # Healthy city persisted cleanly while incomplete city was not written as a broken plan.
    gz_rows <- shift_data(partial_climate, sites = "gz", n = 5L)
    expect_gt(nrow(gz_rows), 0L)
    expect_true(all(gz_rows$site_id == "gz"))

    # Clear server failure and resume: ONLY the 1 failed slice downloads!
    h2 <- curl::new_handle()
    curl::handle_setheaders(h2, "Content-Type" = "application/json")
    curl::handle_setopt(h2, postfields = '{"key":""}')
    curl::curl_fetch_memory(server$url("/admin/fail-key"), handle = h2)

    full_climate <- shift_extract(
        shift_era5(2020L, variables = c("tas", "ps"), poll_interval = 0.01),
        sites = sites,
        store = store_dir,
        resume = TRUE,
        ui = shift_ui("none")
    )
    expect_identical(shift_status(full_climate), "extracted")
    expect_true(isTRUE(full_climate@meta$complete))
    expect_identical(nrow(full_climate@meta$failures), 0L)
    expect_identical(full_climate@meta$reanalysis_store$reused_series, 3L)
    expect_identical(full_climate@meta$reanalysis_store$acquired_series, 1L)
    expect_identical(full_climate@meta$reanalysis_store$downloaded_requests, 1L)
})

test_that("shift_extract(shift_era5()) reports status 'failed' when all sites fail and fails fast on global auth/license blockers", {
    withr::local_options(epwshiftr.reanalysis_workers = 1L)
    store_dir <- withr::local_tempdir()
    sites <- shift_sites(
        shift_site(
            "gz",
            lon = 113.3,
            lat = 23.1,
            metadata = list(timezone = 8, elevation = 41)
        ),
        shift_site(
            "bj",
            lon = 116.4,
            lat = 39.9,
            metadata = list(timezone = 8, elevation = 55)
        )
    )

    # All slices fail with transient error -> status == "failed", no broken plans.
    local_mocked_bindings(
        reanalysis_store__fetch_raw_asset = function(...) {
            cli::cli_abort(
                "transient 503",
                class = "epwshiftr_cds_processing_error"
            )
        }
    )
    failed_climate <- shift_extract(
        shift_era5(2020L, variables = "tas"),
        sites = sites,
        store = store_dir,
        ui = shift_ui("none")
    )
    expect_identical(shift_status(failed_climate), "failed")
    expect_false(isTRUE(failed_climate@meta$complete))
    expect_identical(nrow(failed_climate@meta$failures), 2L)
    expect_length(failed_climate@ids$plan_id, 0L)

    # Global auth blocker aborts immediately after first attempt (fail-fast).
    calls <- 0L
    local_mocked_bindings(
        reanalysis_store__fetch_raw_asset = function(...) {
            calls <<- calls + 1L
            cli::cli_abort(
                "invalid PAT",
                class = c(
                    "epwshiftr_cds_auth_error",
                    "epwshiftr_cds_request_error"
                )
            )
        }
    )
    expect_error(
        reanalysis_store__acquire(
            shift_era5(2020L, variables = c("tas", "ps")),
            sites = sites,
            store = store_dir,
            allow_partial = TRUE
        ),
        class = "epwshiftr_cds_auth_error"
    )
    expect_identical(calls, 1L)

    # Global license blocker also fails fast.
    calls <- 0L
    local_mocked_bindings(
        reanalysis_store__fetch_raw_asset = function(...) {
            calls <<- calls + 1L
            cli::cli_abort(
                "licence not accepted",
                class = c(
                    "epwshiftr_cds_license_error",
                    "epwshiftr_cds_request_error"
                )
            )
        }
    )
    expect_error(
        reanalysis_store__acquire(
            shift_era5(2020L, variables = c("tas", "ps")),
            sites = sites,
            store = store_dir,
            allow_partial = TRUE
        ),
        class = "epwshiftr_cds_license_error"
    )
    expect_identical(calls, 1L)
})

test_that("gridded CDS partial monthly failure persists completed raw assets for zero-redownload resume", {
    withr::local_options(epwshiftr.reanalysis_workers = 1L)
    store_dir <- withr::local_tempdir()
    site <- shift_site(
        "gz",
        lon = 113.3,
        lat = 23.1,
        metadata = list(timezone = 8, elevation = 41)
    )

    fail_month <- "06"
    download_calls <- character()
    local_mocked_bindings(
        cds__retrieve_durable = function(dataset_id, request, target, ...) {
            ym <- paste0(request$year, "-", request$month)
            download_calls <<- c(download_calls, ym)
            if (identical(request$month, fail_month)) {
                cli::cli_abort(
                    "simulated june CDS failure",
                    class = "epwshiftr_cds_processing_error"
                )
            }
            days <- as.integer(request$day)
            t0 <- as.POSIXct(
                sprintf(
                    "%s-%s-%02d 00:00:00",
                    request$year,
                    request$month,
                    min(days)
                ),
                tz = "UTC"
            )
            t1 <- as.POSIXct(
                sprintf(
                    "%s-%s-%02d 23:00:00",
                    request$year,
                    request$month,
                    max(days)
                ),
                tz = "UTC"
            )
            utc <- seq(t0, t1, by = "hour")
            reanalysis_conc_test__write_grid_nc(
                path = target,
                variable_nc = "t2m",
                units = "K",
                utc_time = utc,
                grid_lats = c(23.0, 23.25),
                grid_lons = c(113.25, 113.5),
                base_value = 295.15
            )
            resolved <- normalizePath(target, winslash = "/", mustWork = TRUE)
            list(
                path = resolved,
                sha256 = checksum_file(resolved),
                reused = FALSE
            )
        }
    )

    first <- reanalysis_store__acquire(
        shift_era5(2020L, variables = "tas", access = "cds"),
        sites = site,
        store = store_dir,
        extraction_method = "bilinear",
        allow_partial = TRUE
    )
    expect_false(first$complete)
    expect_identical(nrow(first$failures), 1L)
    expect_identical(first$acquired_series, 0L)
    expect_identical(first$downloaded_requests, 13L)
    expect_length(download_calls, 14L)

    # Resume after June recovers: all 13 previously downloaded raw months are
    # reused from reanalysis_assets; ONLY June downloads!
    fail_month <- ""
    download_calls <- character()
    second <- reanalysis_store__acquire(
        shift_era5(2020L, variables = "tas", access = "cds"),
        sites = site,
        store = store_dir,
        extraction_method = "bilinear",
        resume = TRUE,
        allow_partial = TRUE
    )
    expect_true(second$complete)
    expect_identical(second$acquired_series, 1L)
    expect_identical(second$downloaded_requests, 1L)
    expect_identical(download_calls, "2020-06")
})

test_that("shift_epw_reanalysis isolates per-site partial acquisition failure and resumes cleanly", {
    withr::local_options(epwshiftr.reanalysis_workers = 1L)
    store_dir <- withr::local_tempdir()
    out_dir <- withr::local_tempdir()

    sites <- shift_sites(
        shift_site(
            "fail_city",
            lon = 116.4,
            lat = 39.9,
            metadata = list(timezone = 8, elevation = 55)
        ),
        shift_site(
            "ok_city",
            lon = 113.3,
            lat = 23.1,
            metadata = list(timezone = 8, elevation = 41)
        )
    )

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
    fail_active <- TRUE
    n_downloads <- 0L
    local_mocked_bindings(
        cds__retrieve_durable = function(dataset_id, request, target, ...) {
            n_downloads <<- n_downloads + 1L
            era_var <- as.character(request$variable)[[1L]]
            lat <- as.numeric(request$location$latitude)[[1L]]
            lon <- as.numeric(request$location$longitude)[[1L]]
            if (
                isTRUE(fail_active) &&
                    lat > 35 &&
                    identical(era_var, "surface_solar_radiation_downwards")
            ) {
                cli::cli_abort(
                    "simulated rsds failure",
                    class = "epwshiftr_cds_processing_error"
                )
            }
            cf_var <- manifest[era_variable == era_var, variable_id][[1L]]
            nc_var <- manifest[era_variable == era_var, aliases][[1L]][[1L]]
            parts <- strsplit(request$date, "/", fixed = TRUE)[[1L]]
            utc <- seq(
                as.POSIXct(paste0(parts[[1L]], " 00:00:00"), tz = "UTC"),
                as.POSIXct(paste0(parts[[2L]], " 23:00:00"), tz = "UTC"),
                by = "hour"
            )
            reanalysis_conc_test__write_point_nc(
                path = target,
                variable_nc = nc_var,
                units = unname(var_units[[cf_var]]),
                utc_time = utc,
                values = rep(unname(var_values[[cf_var]]), length(utc)),
                grid_lat = round(lat * 4) / 4,
                grid_lon = round(lon * 4) / 4
            )
            resolved <- normalizePath(target, winslash = "/", mustWork = TRUE)
            list(
                path = resolved,
                sha256 = checksum_file(resolved),
                reused = FALSE
            )
        }
    )

    res1 <- suppressWarnings(shift_epw_reanalysis(
        shift_era5(2020L),
        sites = sites,
        dir = out_dir,
        store = store_dir
    ))
    expect_identical(res1[site == "ok_city", status][[1L]], "complete")
    expect_true(file.exists(res1[site == "ok_city", epw][[1L]]))
    expect_identical(res1[site == "fail_city", status][[1L]], "failed")
    expect_match(
        res1[site == "fail_city", error][[1L]],
        "simulated rsds failure"
    )
    # 10 vars for ok_city + 10 attempted for fail_city (9 succeeded, 1 failed).
    expect_identical(n_downloads, 20L)

    # Resume after failure clears: only 1 missing variable downloads; ok_city EPW reused!
    fail_active <- FALSE
    n_downloads <- 0L
    res2 <- shift_epw_reanalysis(
        shift_era5(2020L),
        sites = sites,
        dir = out_dir,
        store = store_dir,
        resume = TRUE
    )
    expect_identical(n_downloads, 1L)
    expect_true(all(res2$status == "complete"))
    expect_true(res2[site == "ok_city", reused][[1L]])
    expect_false(res2[site == "fail_city", reused][[1L]])
})

# vim: fdm=marker :
