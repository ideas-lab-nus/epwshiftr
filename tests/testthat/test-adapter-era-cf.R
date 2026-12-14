test_that("ERA NetCDF reading selects the nearest returned grid centre", {
    path <- tempfile(fileext = ".nc")
    time <- 0:2
    values <- array(
        c(280, 290, 281, 291, 282, 292),
        dim = c(2, 1, 3)
    )
    write_test_era_netcdf(path, values = values, time = time)
    site <- shift_site(
        id = "SFO",
        lon = -122.49,
        lat = 37.75,
        epw = get_cache_epw()
    )

    result <- era__read_netcdf(path, "tas", site)

    expect_equal(result$data$grid_lon, rep(-122.5, 3))
    expect_equal(result$data$value, c(280, 281, 282))
    expect_identical(result$units, "K")
})

test_that("ERA normalization closes humidity, wind, flux, and local-day fields", {
    utc_time <- seq(
        as.POSIXct("1999-12-31 00:00:00", tz = "UTC"),
        as.POSIXct("2000-01-03 23:00:00", tz = "UTC"),
        by = "hour"
    )
    row <- function(value) {
        list(
            data = data.table::data.table(
                utc_time = utc_time,
                value = value,
                grid_lat = 37.75,
                grid_lon = -122.5,
                grid_dist_km = 11
            ),
            units = ""
        )
    }
    raw <- list(
        tas = row(273.15 + rep(0:23, length.out = length(utc_time))),
        tdps = row(268.15 + rep(0:23, length.out = length(utc_time))),
        ps = row(rep(101325, length(utc_time))),
        uas = row(rep(3, length(utc_time))),
        vas = row(rep(4, length(utc_time))),
        rsds = row(rep(3600000, length(utc_time))),
        pr = row(rep(0.0036, length(utc_time)))
    )
    raw$tas$units <- raw$tdps$units <- "K"
    raw$ps$units <- "Pa"
    raw$uas$units <- raw$vas$units <- "m s-1"
    raw$rsds$units <- "J m-2"
    raw$pr$units <- "m"
    variables <- c(
        "tas",
        "tasmin",
        "tasmax",
        "hurs",
        "huss",
        "sfcWind",
        "rsds",
        "pr"
    )
    canonical <- era__canonical_hourly(raw, variables)

    expect_equal(canonical$data$sfcWind, rep(5, nrow(canonical$data)))
    expect_true(all(canonical$data$hurs >= 0 & canonical$data$hurs <= 100))
    expect_true(all(canonical$data$huss >= 0))

    rsds <- era__convert_source(raw$rsds, "rsds", step_seconds = 3600)
    pr <- era__convert_source(raw$pr, "pr", step_seconds = 3600)
    expect_equal(rsds$value, rep(1000, length(utc_time)))
    expect_equal(pr$value, rep(1e-3, length(utc_time)))

    daily <- era__aggregate_variable(
        canonical$data,
        "tasmin",
        "day",
        timezone = -8,
        years = 2000,
        lon = -122.5,
        lat = 37.75
    )
    expect_true(all(daily$cf_year == 2000L))
    expect_equal(
        daily$value[[1L]],
        min(
            canonical$data[
                utc_time >= as.POSIXct("2000-01-01 08:00:00", tz = "UTC") &
                    utc_time < as.POSIXct("2000-01-02 08:00:00", tz = "UTC"),
                tas
            ]
        )
    )
    expect_identical(unique(daily$time_basis), "epw_local_standard")
})

test_that("reanalysis materialization persists and reuses ShiftClimate data", {
    store_path <- tempfile("era-store-")
    store <- EsgStore$new(store_path)
    store$close()
    site <- shift_site(epw = get_cache_epw(), id = "SIN")
    stage <- shift_stage__new(
        ShiftFiles,
        "files",
        store_path = store_path
    )
    recipe <- transform__recipe(daily_transform("isimip3basd"))
    source <- shift_era5(1999:2000)
    calls <- 0L
    retrieve <- function(dataset_id, request, target, reporter = NULL, ...) {
        calls <<- calls + 1L
        dir.create(dirname(target), recursive = TRUE, showWarnings = FALSE)
        writeBin(as.raw(1:10), target)
        list(
            path = target,
            job = list(request_id = sprintf("job-%d", calls)),
            reused = FALSE
        )
    }
    reader <- function(path, source_variable, site) {
        time <- seq(
            as.POSIXct("1998-12-31 00:00:00", tz = "UTC"),
            as.POSIXct("2001-01-02 23:00:00", tz = "UTC"),
            by = "hour"
        )
        list(
            path = path,
            units = "K",
            data = data.table::data.table(
                utc_time = time,
                value = 298 + sin(seq_along(time) / 24),
                grid_lat = site@lat,
                grid_lon = site@lon,
                grid_dist_km = 0
            )
        )
    }
    test_local_dependencies(list(
        cds__retrieve = retrieve,
        era__read_netcdf = reader,
        epwshiftr.dir.cache = tempfile("era-shared-cache-")
    ))

    climate <- reanalysis__materialize(
        stage,
        recipe,
        site,
        source
    )
    expect_true(S7::S7_inherits(climate, ShiftClimate))
    expect_true(all(shift_inspect(climate, "coverage")$complete))
    expect_identical(calls, 1L)
    store <- EsgStore$new(store_path, create = FALSE)
    on.exit(store$close(), add = TRUE)
    expect_true(
        "grid_elevation_m" %in%
            names(
                priv(store)$read_table("extraction_grid_source")
            )
    )

    reused <- reanalysis__materialize(stage, recipe, site, source)
    expect_true(reused@meta$reused)
    expect_identical(calls, 1L)
})

test_that("identical reanalysis requests are reused across child stores", {
    cache <- tempfile("era-shared-cache-")
    withr::local_options(list(epwshiftr.dir.cache = cache))
    spec <- shift_era5(1999:2000)
    request <- list(
        product_type = "reanalysis",
        variable = "2m_temperature",
        year = c("1999", "2000")
    )
    calls <- 0L
    retrieve <- function(dataset_id, request, target, reporter = NULL, ...) {
        calls <<- calls + 1L
        dir.create(dirname(target), recursive = TRUE, showWarnings = FALSE)
        writeBin(as.raw(1:10), target)
        list(
            path = target,
            job = list(request_id = "shared-job"),
            reused = FALSE
        )
    }
    first_target <- file.path(tempfile("era-child-a-"), "tas.nc")
    second_target <- file.path(tempfile("era-child-b-"), "tas.nc")

    first <- reanalysis__retrieve_cached(
        retrieve,
        "reanalysis-era5-single-levels",
        request,
        first_target,
        spec,
        "cds",
        "tas",
        1999:2000
    )
    second <- reanalysis__retrieve_cached(
        retrieve,
        "reanalysis-era5-single-levels",
        request,
        second_target,
        spec,
        "cds",
        "tas",
        1999:2000
    )

    expect_identical(calls, 1L)
    expect_false(first$reused)
    expect_true(second$reused)
    expect_true(file.exists(first$path))
    expect_true(file.exists(second$path))
    expect_identical(
        readBin(first$path, what = "raw", n = 10L),
        readBin(second$path, what = "raw", n = 10L)
    )
})

test_that("reanalysis identities include the EPW fixed time zone", {
    original <- epw_file_read(get_cache_epw())
    shifted <- epw_file_read(get_cache_epw())
    location <- shifted$header("LOCATION")
    location[[8L]] <- as.character(as.numeric(location[[8L]]) - 1)
    shifted$header("LOCATION", location)
    shifted_path <- tempfile(fileext = ".epw")
    shifted$save(shifted_path)
    source <- shift_era5(1999:2000)
    variables <- "tas"
    frequencies <- c(tas = "day")
    original_site <- shift_site(
        id = "same-site",
        lon = 103.98,
        lat = 1.37,
        epw = original
    )
    shifted_site <- shift_site(
        id = "same-site",
        lon = 103.98,
        lat = 1.37,
        epw = shifted
    )

    original_ids <- reanalysis__identities(
        source,
        original_site,
        variables,
        frequencies,
        "arco"
    )
    shifted_ids <- reanalysis__identities(
        source,
        shifted_site,
        variables,
        frequencies,
        "arco"
    )

    expect_false(identical(original_ids$query_id, shifted_ids$query_id))
})

# References without diffuse radiation must no longer reuse v1 cache entries.
test_that("reanalysis identities invalidate legacy reference caches", {
    spec <- shift_era5(2001)
    site <- shift_site(
        "identity",
        lon = 103.98,
        lat = 1.37,
        epw = get_cache_epw()
    )
    # These IDs were produced by the v1 algorithm for this fixed site and year.
    legacy <- c(
        query_id = "6b9a0742aca3c9c186899caad0f5b69bf77cdaba1fa0c51093b3b44225792961",
        file_key = "3a6eb190d959957f381c711389920751295fda59d650cbaff4bdaa7258fc3c77",
        plan_id = "8999d6e9956e0921b71553b84f77d90a7221b815e894b8a8435f83a9a9097fc9"
    )
    ids <- reanalysis__identities(spec, site, "tas", c(tas = "hour"), "cds")
    expect_false(identical(ids$query_id, unname(legacy[["query_id"]])))
    expect_false(identical(unname(ids$file_keys), unname(legacy[["file_key"]])))
    expect_false(identical(unname(ids$plan_ids), unname(legacy[["plan_id"]])))
    expect_identical(
        ids,
        reanalysis__identities(spec, site, "tas", c(tas = "hour"), "cds")
    )
})

test_that("era__convert_source requires explicit step_seconds and unit metadata without guessing", {
    utc_time <- as.POSIXct("2001-01-01 00:00:00", tz = "UTC") + 0:2 * 3600
    make_src <- function(value, units, step_seconds = NULL) {
        out <- list(
            data = data.table::data.table(utc_time = utc_time, value = value),
            units = units
        )
        if (!is.null(step_seconds)) {
            out$step_seconds <- step_seconds
        }
        out
    }

    expect_error(
        era__convert_source(make_src(c(3600, 7200, 10800), "J m-2"), "rsds"),
        "step_seconds"
    )
    expect_error(
        era__convert_source(make_src(c(0.0036, 0.0036, 0.0036), "m"), "pr"),
        "step_seconds"
    )

    three_hr <- era__convert_source(
        make_src(c(10800, 21600, 32400), "J m-2", step_seconds = 10800),
        "rsds"
    )
    expect_equal(three_hr$value, c(1, 2, 3))

    clt_pct <- era__convert_source(make_src(c(0.2, 0.4, 0.8), "%"), "clt")
    expect_equal(clt_pct$value, c(0.2, 0.4, 0.8))

    clt_frac <- era__convert_source(
        make_src(c(0.2, 0.4, 0.8), "fraction"),
        "clt"
    )
    expect_equal(clt_frac$value, c(20, 40, 80))

    expect_error(
        era__convert_source(make_src(c(280, 281, 282), ""), "tas"),
        "Unknown temperature units"
    )
    expect_error(
        era__convert_source(make_src(c(101325, 101325, 101325), "bad"), "ps"),
        "Unknown pressure units"
    )
    expect_error(
        era__convert_source(make_src(c(3, 4, 5), NA_character_), "uas"),
        "Unknown wind units"
    )
})

test_that("reanalysis__retrieve_cached respects state__with_lock and reclaims stale local locks", {
    cache <- withr::local_tempdir()
    withr::local_options(list(epwshiftr.dir.cache = cache))
    spec <- shift_era5(2001)
    request <- list(
        product_type = "reanalysis",
        variable = "2m_temperature",
        year = "2001"
    )
    dataset_id <- "reanalysis-era5-single-levels"
    cache_target <- reanalysis__cache_path(
        dataset_id,
        request,
        spec,
        "cds",
        "tas",
        2001
    )
    lock_dir <- state__lock_path(cache_target)
    dir.create(lock_dir, recursive = TRUE, showWarnings = FALSE)
    jsonlite::write_json(
        list(
            pid = 99999999L,
            hostname = unname(Sys.info()[["nodename"]]),
            token = "dead-process-token",
            created_at = "2020-01-01T00:00:00Z"
        ),
        file.path(lock_dir, "owner.json"),
        auto_unbox = TRUE
    )
    target <- file.path(withr::local_tempdir(), "tas.nc")
    retrieve <- function(dataset_id, request, target, reporter = NULL, ...) {
        dir.create(dirname(target), recursive = TRUE, showWarnings = FALSE)
        writeBin(as.raw(1:10), target)
        list(
            path = target,
            job = list(request_id = "reclaimed-job"),
            reused = FALSE
        )
    }
    res <- reanalysis__retrieve_cached(
        retrieve,
        dataset_id,
        request,
        target,
        spec,
        "cds",
        "tas",
        2001
    )
    expect_false(res$reused)
    expect_true(file.exists(target))
    expect_false(dir.exists(lock_dir))
})

test_that("era__aggregate_variable handles mon, 3hr, 3hrPt, tasmax, leap day, fractional tz, and all-NA/partial-NA", {
    # Span Feb 28 - Mar 2 of leap year 2020 (plus Jan-Dec 2020 for mon check)
    utc_time <- seq(
        as.POSIXct("2020-02-28 00:00:00", tz = "UTC"),
        as.POSIXct("2020-03-02 23:00:00", tz = "UTC"),
        by = 3600
    )
    dt <- data.table::data.table(
        utc_time = utc_time,
        tas = 290 + seq_along(utc_time) * 0.1,
        tasmax = 295 + seq_along(utc_time) * 0.2
    )
    dt$tas[25:48] <- NA_real_

    daily_max <- era__aggregate_variable(
        dt,
        "tasmax",
        "day",
        timezone = -5.5,
        years = 2020L,
        lon = -75,
        lat = 40
    )
    expect_true(any(daily_max$cf_month == 2L & daily_max$cf_day == 29L))

    daily_na <- era__aggregate_variable(
        dt,
        "tas",
        "day",
        timezone = 0,
        years = 2020L,
        lon = 0,
        lat = 0
    )
    # 2020-02-29 is all NA (rows 25:48), so it is filtered out by is.finite()
    expect_false(any(daily_na$cf_month == 2L & daily_na$cf_day == 29L))

    sub_3hr <- era__aggregate_variable(
        dt,
        "tasmax",
        "3hr",
        timezone = 0,
        years = 2020L,
        lon = 0,
        lat = 0
    )
    expect_equal(sub_3hr$value[[1L]], max(dt$tasmax[1:3]))

    sub_3hrpt <- era__aggregate_variable(
        dt,
        "tas",
        "3hrPt",
        timezone = 0,
        years = 2020L,
        lon = 0,
        lat = 0
    )
    expect_equal(sub_3hrpt$value[[1L]], dt$tas[[1L]])

    mon <- era__aggregate_variable(
        dt,
        "tasmax",
        "mon",
        timezone = 0,
        years = 2020L,
        lon = 0,
        lat = 0
    )
    expect_identical(sort(unique(mon$cf_month)), c(2L, 3L))
})

test_that("era__canonical_hourly inner-joins partial overlaps cleanly", {
    t1 <- as.POSIXct("2020-01-01 00:00:00", tz = "UTC") + c(0, 3600, 7200)
    t2 <- as.POSIXct("2020-01-01 00:00:00", tz = "UTC") + c(3600, 7200, 10800)
    mk <- function(tm, val, u) {
        list(
            data = data.table::data.table(
                utc_time = tm,
                grid_lon = 100,
                grid_lat = 1,
                grid_distance_km = 0,
                value = val
            ),
            units = u,
            step_seconds = 3600
        )
    }
    raw <- list(
        tas = mk(t1, c(290, 291, 292), "K"),
        ps = mk(t2, c(101000, 101100, 101200), "Pa")
    )
    out <- era__canonical_hourly(raw, c("tas", "ps"))
    expect_identical(
        out$data$utc_time,
        as.POSIXct(c("2020-01-01 01:00:00", "2020-01-01 02:00:00"), tz = "UTC")
    )
    expect_equal(out$data$tas, c(291, 292))
    expect_equal(out$data$ps, c(101000, 101100))
})

test_that("era__canonical_hourly falls back to Cartesian join when identical utc_time has duplicates", {
    t_dup <- as.POSIXct("2020-01-01 00:00:00", tz = "UTC") + c(0, 0, 3600)
    mk <- function(tm, val, u) {
        list(
            data = data.table::data.table(
                utc_time = tm,
                grid_lon = 100,
                grid_lat = 1,
                grid_dist_km = 0,
                value = val
            ),
            units = u,
            step_seconds = 3600
        )
    }
    raw <- list(
        tas = mk(t_dup, c(290, 295, 291), "K"),
        ps = mk(t_dup, c(101000, 101500, 101100), "Pa")
    )
    out <- era__canonical_hourly(raw, c("tas", "ps"))
    expect_identical(nrow(out$data), 5L)
    expect_equal(out$data$tas, c(290, 290, 295, 295, 291))
    expect_equal(out$data$ps, c(101000, 101500, 101000, 101500, 101100))
})

test_that("era__canonical_hourly matches era_epw__sanitize_hours packing parity, audits clamps, and strictly rejects violations", {
    tm_inst <- as.POSIXct("2020-01-01 00:00:00", tz = "UTC") + (0:3) * 3600
    tm_acc <- tm_inst + 3600
    mk <- function(val, u, tm = tm_inst) {
        list(
            data = data.table::data.table(
                utc_time = tm,
                grid_lon = 104,
                grid_lat = 1.25,
                grid_dist_km = 0,
                value = val
            ),
            units = u,
            step_seconds = 3600
        )
    }

    # Tiny ARCO float32 packing noise within ERA_PACKING_TOLERANCES (1e-3 W/m2
    # radiation, 0.01 K tdps > tas, 1e-6 fraction clt, 1e-6 mm = 1e-9 m pr) is
    # clamped identically across both CF adapter and EPW reanalysis sanitizers.
    raw_ok <- list(
        rsds = mk(c(-3.24e-4, 100, 200, -3.97e-7) * 3600, "J m-2", tm = tm_acc),
        fdir = mk(c(0, 100.0005, 150, -5e-4) * 3600, "J m-2", tm = tm_acc),
        rlds = mk(c(-2e-4, 350, 360, 340) * 3600, "J m-2", tm = tm_acc),
        tas = mk(c(300, 300, 301, 302), "K"),
        tdps = mk(c(300.0027, 298, 299, 300), "K"),
        ps = mk(c(101000, 101000, 101000, 101000), "Pa"),
        clt = mk(c(-1e-7, 0.5, 1 + 1e-7, 0.2), "1"),
        pr = mk(c(-5e-7 / 1000, 0, 1e-4, 0), "m")
    )
    res <- era__canonical_hourly(
        raw_ok,
        c("rsds", "rsdsdiff", "rlds", "hurs", "huss", "clt", "pr")
    )
    out <- res$data
    expect_equal(out$rsds, c(0, 100, 200, 0))
    expect_equal(out$rsdsdiff, c(0, 0, 50, 0))
    expect_equal(out$rlds, c(0, 350, 360, 340))
    expect_equal(out$clt, c(0, 50, 100, 20))
    expect_equal(out$pr[[1L]], 0)
    expect_equal(out$hurs[[1L]], 100)
    expect_equal(
        out$huss[[1L]],
        epwphys__huss_from_rh_si(300 - 273.15, 100, 101000)
    )

    # Cross-entrypoint parity: era_epw__sanitize_hours() reports identical
    # clamped hour counts across all 7 fields on the exact same physical values.
    epw_tbl <- data.table::data.table(
        rsds = c(-3.24e-4, 100, 200, -3.97e-7),
        fdir = c(0, 100.0005, 150, -5e-4),
        rlds = c(-2e-4, 350, 360, 340),
        tas = c(300, 300, 301, 302),
        tdps = c(300.0027, 298, 299, 300),
        clt = c(-1e-7, 0.5, 1 + 1e-7, 0.2),
        pr = c(-5e-7, 0, 0.1, 0)
    )
    epw_san <- era_epw__sanitize_hours(epw_tbl)
    expect_identical(
        vapply(res$adjustments, `[[`, integer(1L), "hours"),
        vapply(epw_san$adjustments, `[[`, integer(1L), "hours")
    )
    expect_identical(
        vapply(res$adjustments, `[[`, integer(1L), "hours"),
        c(
            tdps_above_tas = 1L,
            rsds_negative = 2L,
            fdir_negative = 1L,
            rlds_negative = 1L,
            fdir_above_rsds = 1L,
            clt_bounds = 2L,
            pr_negative = 1L
        )
    )

    # Audit diagnostic is emitted only when clamping occurs.
    diag_hit <- reanalysis__packing_diagnostic(res$adjustments)
    expect_identical(diag_hit$code, "reanalysis_packing_tolerance_clamped")
    expect_identical(diag_hit$severity, "info")
    expect_null(reanalysis__packing_diagnostic(
        era__canonical_hourly(
            list(tas = mk(c(300, 301, 302, 303), "K")),
            "tas"
        )$adjustments
    ))

    # Strict post-sanitization aborts across both rsdsdiff and non-rsdsdiff paths.
    raw_bad_rsds <- list(rsds = mk(c(-0.05, 100, 200, 0) * 3600, "J m-2"))
    expect_error(
        era__canonical_hourly(raw_bad_rsds, "rsds"),
        "FDIR exceeds SSRD"
    )

    raw_bad_fdir <- raw_ok[c("rsds", "fdir")]
    raw_bad_fdir$fdir$data$value[[2L]] <- 100.05 * 3600
    expect_error(
        era__canonical_hourly(raw_bad_fdir, "rsdsdiff"),
        "FDIR exceeds SSRD"
    )

    raw_bad_rlds <- list(rlds = mk(c(-0.05, 350, 360, 340) * 3600, "J m-2"))
    expect_error(era__canonical_hourly(raw_bad_rlds, "rlds"), "longwave")

    # -5e-7 m = -5e-4 mm exceeds ERA_PACKING_TOLERANCES$pr_negative (1e-6 mm).
    raw_bad_pr <- list(pr = mk(c(-5e-7, 0, 1e-4, 0), "m"))
    expect_error(era__canonical_hourly(raw_bad_pr, "pr"), "precipitation")

    raw_bad_clt <- list(clt = mk(c(0.5, 1.01, 0.2, 0.3), "1"))
    expect_error(era__canonical_hourly(raw_bad_clt, "clt"), "cloud cover")

    raw_bad_tdps <- raw_ok[c("tas", "tdps", "ps")]
    raw_bad_tdps$tdps$data$value[[1L]] <- 300.5
    expect_error(
        era__canonical_hourly(raw_bad_tdps, c("hurs", "huss")),
        "dew point temperature exceeds air temperature"
    )
})

test_that("reanalysis__materialize surfaces packing clamp diagnostics through shift_inspect", {
    store_path <- tempfile("era-pack-store-")
    store <- EsgStore$new(store_path)
    store$close()
    site <- shift_site(epw = get_cache_epw(), id = "SIN")
    stage <- shift_stage__new(ShiftFiles, "files", store_path = store_path)
    recipe <- transform__recipe(hourly_transform("kernel_qdm"))
    source <- shift_era5(1999:2000)
    retrieve <- function(dataset_id, request, target, reporter = NULL, ...) {
        dir.create(dirname(target), recursive = TRUE, showWarnings = FALSE)
        writeBin(as.raw(1:10), target)
        list(path = target, job = list(request_id = "pack-job"), reused = FALSE)
    }
    reader <- function(path, source_variable, site) {
        time <- seq(
            as.POSIXct("1998-12-31 00:00:00", tz = "UTC"),
            as.POSIXct("2001-01-02 23:00:00", tz = "UTC"),
            by = "hour"
        )
        n <- length(time)
        if (source_variable %in% c("rsds", "fdir")) {
            time <- time + 3600
        }
        spec <- switch(
            source_variable,
            tas = list(units = "K", val = rep(300, n)),
            tdps = list(units = "K", val = c(300.0027, rep(298, n - 1L))),
            ps = list(units = "Pa", val = rep(101325, n)),
            uas = list(units = "m s-1", val = rep(3, n)),
            vas = list(units = "m s-1", val = rep(4, n)),
            rsds = list(
                units = "J m-2",
                val = c(-3.24e-4 * 3600, rep(500 * 3600, n - 1L))
            ),
            fdir = list(units = "J m-2", val = c(0, rep(300 * 3600, n - 1L)))
        )
        list(
            path = path,
            units = spec$units,
            step_seconds = 3600,
            data = data.table::data.table(
                utc_time = time,
                value = spec$val,
                grid_lat = site@lat,
                grid_lon = site@lon,
                grid_dist_km = 0
            )
        )
    }
    test_local_dependencies(list(
        cds__retrieve = retrieve,
        era__read_netcdf = reader,
        epwshiftr.dir.cache = tempfile("era-pack-cache-")
    ))

    climate <- reanalysis__materialize(stage, recipe, site, source)
    diags <- shift_inspect(climate, "diagnostics")
    expect_true("reanalysis_packing_tolerance_clamped" %in% diags$code)
})

# vim: fdm=marker :
