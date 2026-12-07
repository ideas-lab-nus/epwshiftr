# Helper to construct synthetic multi-year annual EPW files with controlled
# temperature and solar profiles for deterministic EPW aggregation tests.
# multi_year_test__write_annual_epw {{{
multi_year_test__write_annual_epw <- function(
    path,
    year,
    tdb_offset = 0,
    ghi_scale = 1,
    month_tdb_offsets = rep.int(0, 12L)
) {
    base_path <- system.file(
        "extdata",
        "examples",
        "SGP_Singapore.486980_IWEC.epw",
        package = "epwshiftr",
        mustWork = TRUE
    )
    epw <- epw_file_read(base_path)
    dt <- data.table::copy(epw$data())
    data.table::set(dt, j = "year", value = rep.int(as.integer(year), nrow(dt)))
    m_off <- month_tdb_offsets[as.integer(dt[["month"]])]
    tdb_new <- as.numeric(dt[["dry_bulb_temperature"]]) + tdb_offset + m_off
    tdp_new <- pmin(
        tdb_new - 1,
        as.numeric(dt[["dew_point_temperature"]]) + tdb_offset + m_off
    )
    rh_new <- pmin(
        100,
        pmax(
            0,
            100 *
                exp(
                    epwphys__psychro_ln_pws(tdp_new) -
                        epwphys__psychro_ln_pws(tdb_new)
                )
        )
    )
    ghi_new <- pmax(
        0,
        round(as.numeric(dt[["global_horizontal_radiation"]]) * ghi_scale)
    )
    dhi_new <- pmin(
        ghi_new,
        pmax(
            0,
            round(as.numeric(dt[["diffuse_horizontal_radiation"]]) * ghi_scale)
        )
    )
    dni_new <- pmax(
        0,
        round(as.numeric(dt[["direct_normal_radiation"]]) * ghi_scale)
    )
    data.table::set(dt, j = "dry_bulb_temperature", value = round(tdb_new, 2))
    data.table::set(dt, j = "dew_point_temperature", value = round(tdp_new, 2))
    data.table::set(dt, j = "relative_humidity", value = round(rh_new, 1))
    data.table::set(dt, j = "global_horizontal_radiation", value = ghi_new)
    data.table::set(dt, j = "diffuse_horizontal_radiation", value = dhi_new)
    data.table::set(dt, j = "direct_normal_radiation", value = dni_new)
    epw$set(dt)
    epw$save(path, overwrite = TRUE)
    normalizePath(path, winslash = "/", mustWork = TRUE)
}
# }}}

# Helper to build synthetic daily climate tables spanning multiple calendar
# years on a requested CF calendar.
# multi_year_test__daily_tas {{{
multi_year_test__daily_tas <- function(
    years,
    base_temp = 20,
    year_trend = 1.0,
    calendar = "proleptic_gregorian",
    include_extrema = FALSE
) {
    rows <- lapply(seq_along(years), function(yi) {
        yr <- as.integer(years[[yi]])
        if (identical(calendar, "360_day")) {
            n_days <- 360L
            months <- rep(seq_len(12L), each = 30L)
            days <- rep(seq_len(30L), times = 12L)
            phase <- (seq_len(n_days) - 0.5) / n_days
            times <- seq(
                as.POSIXct(sprintf("%04d-01-01 12:00:00", yr), tz = "UTC"),
                by = "1 day",
                length.out = n_days
            )
        } else {
            is_leap <- identical(calendar, "proleptic_gregorian") &&
                ((yr %% 4L == 0L && yr %% 100L != 0L) || yr %% 400L == 0L)
            d1 <- as.Date(sprintf("%04d-01-01", yr))
            d2 <- as.Date(sprintf("%04d-12-31", yr))
            dates <- seq(d1, d2, by = "1 day")
            if (!is_leap && length(dates) == 366L) {
                dates <- dates[format(dates, "%m-%d") != "02-29"]
            }
            n_days <- length(dates)
            months <- as.integer(format(dates, "%m"))
            days <- as.integer(format(dates, "%d"))
            phase <- (seq_len(n_days) - 0.5) / n_days
            times <- as.POSIXct(
                paste(format(dates, "%Y-%m-%d"), "12:00:00"),
                tz = "UTC"
            )
        }
        seasonal <- 8 * sin(2 * pi * (phase - 0.25))
        tas_val <- base_temp + (yi - 1L) * year_trend + seasonal
        base_dt <- data.table::data.table(
            variable_id = "tas",
            time = times,
            year = rep.int(yr, n_days),
            month = months,
            day = days,
            cf_calendar = rep.int(calendar, n_days),
            cf_year = rep.int(yr, n_days),
            cf_month = months,
            cf_day = days,
            cf_day_of_year = seq_len(n_days),
            cf_year_days = rep.int(as.integer(n_days), n_days),
            annual_phase = phase,
            calendar = rep.int(calendar, n_days),
            units = rep.int("degC", n_days),
            frequency = rep.int("day", n_days),
            value = tas_val
        )
        if (!isTRUE(include_extrema)) {
            return(base_dt)
        }
        dt_min <- data.table::copy(base_dt)
        data.table::set(dt_min, j = "variable_id", value = "tasmin")
        data.table::set(dt_min, j = "value", value = tas_val - 4)
        dt_max <- data.table::copy(base_dt)
        data.table::set(dt_max, j = "variable_id", value = "tasmax")
        data.table::set(dt_max, j = "value", value = tas_val + 4)
        data.table::rbindlist(list(base_dt, dt_min, dt_max), use.names = TRUE)
    })
    data.table::rbindlist(rows, use.names = TRUE)
}
# }}}

test_that("climate_aggregate() supports all built-in and custom strategies with exact edge-case behavior", {
    x <- c(10, 12, 14, 16, 40)
    yrs <- 2041:2045

    spec_mean <- climate_aggregate("mean")
    spec_med <- climate_aggregate("median")
    spec_q90 <- climate_aggregate("quantile", probs = 0.9, type = 7L)
    spec_trim <- climate_aggregate("trimmed_mean", trim = 0.2)
    spec_wlin <- climate_aggregate("weighted_mean", weights = "linear_trend")
    spec_wnam <- climate_aggregate(
        "weighted_mean",
        weights = c(
            "2041" = 1,
            "2042" = 1,
            "2043" = 1,
            "2044" = 1,
            "2045" = 6
        )
    )
    spec_cust <- climate_aggregate(
        "custom",
        id = "p75_custom",
        fn = function(vals, years) {
            as.numeric(stats::quantile(vals, 0.75, names = FALSE))
        }
    )

    expect_equal(climate_agg__apply_vector(x, yrs, spec_mean), mean(x))
    expect_equal(climate_agg__apply_vector(x, yrs, spec_med), stats::median(x))
    expect_equal(
        climate_agg__apply_vector(x, yrs, spec_q90),
        as.numeric(stats::quantile(x, 0.9, type = 7L, names = FALSE))
    )
    expect_equal(
        climate_agg__apply_vector(x, yrs, spec_trim),
        mean(x, trim = 0.2)
    )
    expect_equal(
        climate_agg__apply_vector(x, yrs, spec_wlin),
        stats::weighted.mean(x, w = 1:5)
    )
    expect_equal(
        climate_agg__apply_vector(x, yrs, spec_wnam),
        stats::weighted.mean(x, w = c(1, 1, 1, 1, 6))
    )
    expect_equal(
        climate_agg__apply_vector(x, yrs, spec_cust),
        as.numeric(stats::quantile(x, 0.75, names = FALSE))
    )

    # Empty, all-NA, and partial-NA edge cases.
    expect_true(is.na(climate_agg__apply_vector(
        numeric(),
        integer(),
        spec_med
    )))
    expect_true(is.na(climate_agg__apply_vector(
        c(NA_real_, Inf),
        2041:2042,
        spec_q90
    )))
    expect_equal(
        climate_agg__apply_vector(c(10, NA_real_, 20), 2041:2043, spec_med),
        15
    )

    # Missing explicit year weight must error rather than silently zero-filling.
    expect_error(
        climate_agg__apply_vector(
            c(10, 20),
            c(2041L, 2050L),
            spec_wnam
        ),
        "missing from"
    )

    # Custom spec validation: explicit id required, finite scalar return required.
    expect_error(
        climate_aggregate("custom", fn = function(x) mean(x)),
        "explicit non-empty `id`"
    )
    bad_cust <- climate_aggregate(
        "custom",
        id = "returns_vec",
        fn = function(x) c(mean(x), stats::median(x))
    )
    expect_error(
        climate_agg__apply_vector(x, yrs, bad_cust),
        "single finite numeric scalar"
    )

    # Grouped multi-period linear_trend gives each period its own 1..K weights.
    dt_grp <- data.table::data.table(
        period = rep(c("p1", "p2"), each = 3L),
        year = c(2041:2043, 2081:2083),
        value = c(1, 2, 10, 100, 200, 1000)
    )
    g <- collapse::GRP(dt_grp, "period", sort = FALSE)
    res_grp <- climate_agg__apply_grouped(
        dt_grp$value,
        g = g,
        years = dt_grp$year,
        spec = spec_wlin
    )
    expect_equal(
        res_grp,
        c(
            stats::weighted.mean(c(1, 2, 10), 1:3),
            stats::weighted.mean(c(100, 200, 1000), 1:3)
        )
    )

    # Distinct strategies produce distinct cache keys and clean print output.
    keys <- c(
        spec_mean@cache_key,
        spec_med@cache_key,
        spec_q90@cache_key,
        spec_trim@cache_key,
        spec_wlin@cache_key,
        spec_wnam@cache_key,
        spec_cust@cache_key
    )
    expect_identical(length(unique(keys)), length(keys))
    msg_q90 <- paste(
        utils::capture.output(print(spec_q90), type = "message"),
        collapse = "\n"
    )
    msg_cust <- paste(
        utils::capture.output(print(spec_cust), type = "message"),
        collapse = "\n"
    )
    expect_match(msg_q90, "Climate Aggregation Spec")
    expect_match(msg_cust, "p75_custom")
})

test_that("climate_aggregate integrates with transforms, JSON persistence, cache isolation, and temp-order repair", {
    # Default climate_aggregate("mean") matches omitted option identically.
    t_default <- monthly_transform("epwshiftr")
    t_mean <- monthly_transform(
        "epwshiftr",
        climate_aggregate = climate_aggregate("mean")
    )
    expect_identical(t_default@options, t_mean@options)

    # Non-default built-in and custom options round-trip through JSON spec.
    t_q90 <- monthly_transform(
        "epwshiftr",
        climate_aggregate = climate_aggregate(
            "quantile",
            probs = 0.9,
            type = 7L
        )
    )
    restored_q90 <- transform__from_spec(
        jsonlite::fromJSON(
            jsonlite::toJSON(
                transform__spec_value(t_q90),
                auto_unbox = TRUE,
                null = "null"
            ),
            simplifyVector = FALSE
        )
    )
    expect_identical(
        restored_q90@options$climate_aggregate$cache_key,
        t_q90@options$climate_aggregate$cache_key
    )

    t_cust <- daily_transform(
        "epwshiftr",
        climate_aggregate = climate_aggregate(
            "custom",
            id = "mid_hinge",
            fn = function(x) {
                mean(stats::quantile(x, c(0.25, 0.75), names = FALSE))
            }
        )
    )
    restored_cust <- transform__from_spec(
        jsonlite::fromJSON(
            jsonlite::toJSON(
                transform__spec_value(t_cust),
                auto_unbox = TRUE,
                null = "null"
            ),
            simplifyVector = FALSE
        )
    )
    expect_identical(
        restored_cust@options$climate_aggregate$id,
        "mid_hinge"
    )

    # Distribution-mapping / multi-year sequence transforms reject non-default climate_aggregate.
    expect_error(
        daily_transform(
            "qm_morphing",
            climate_aggregate = climate_aggregate("median")
        ),
        "epw_aggregate"
    )
    expect_error(
        hourly_transform(
            "kernel_qdm",
            climate_aggregate = climate_aggregate("median")
        ),
        "epw_aggregate"
    )
    expect_error(
        daily_transform(
            "qdm",
            output = "multi_year",
            climate_aggregate = climate_aggregate("median")
        ),
        "epw_aggregate"
    )

    # Marginal non-linear inversion guard repairs tasmin <= tas <= tasmax with explicit warning.
    inv_dt <- data.table::data.table(
        site_id = "s1",
        source_id = "M1",
        experiment_id = "ssp585",
        variant_label = "r1i1p1f1",
        frequency = "mon",
        table_id = "Amon",
        variable_id = rep(c("tas", "tasmin", "tasmax"), each = 3L),
        period = "2050s",
        month = 1L,
        units = "degC",
        year = rep(2050:2052, times = 3L),
        # Crafted custom aggregator returns min for tas and max for tasmin so tasmin > tas!
        value = c(10, 20, 30, 12, 15, 18, 25, 28, 35)
    )
    weird_agg <- climate_aggregate(
        "custom",
        id = "invert_check",
        fn = function(x) {
            if (max(x) == 30) {
                10
            } else if (max(x) == 18) {
                18
            } else {
                5
            }
        }
    )
    repaired_rows <- NULL
    expect_warning(
        repaired_rows <- morph_planner__stat_rows(
            inv_dt,
            climate_aggregate = weird_agg
        ),
        class = "epwshiftr_climate_aggregate_temp_order_repaired"
    )
    means <- repaired_rows[repaired_rows$stat == "mean"]
    tas_v <- means$value[means$variable_id == "tas"]
    min_v <- means$value[means$variable_id == "tasmin"]
    max_v <- means$value[means$variable_id == "tasmax"]
    expect_true(min_v <= tas_v && tas_v <= max_v)
})

test_that("daily__climatology() honors climate_aggregate() and matches mean bit-for-bit", {
    dt <- multi_year_test__daily_tas(2041:2045, base_temp = 15, year_trend = 2)
    c_default <- daily__climatology(
        dt,
        value = "value",
        by = "variable_id",
        window_days = 15L
    )
    c_mean <- daily__climatology(
        dt,
        value = "value",
        by = "variable_id",
        window_days = 15L,
        climate_aggregate = climate_aggregate("mean")
    )
    expect_identical(c_default$climatology, c_mean$climatology)

    c_q90 <- daily__climatology(
        dt,
        value = "value",
        by = "variable_id",
        window_days = 15L,
        climate_aggregate = climate_aggregate("quantile", probs = 0.9)
    )
    c_wlin <- daily__climatology(
        dt,
        value = "value",
        by = "variable_id",
        window_days = 15L,
        climate_aggregate = climate_aggregate(
            "weighted_mean",
            weights = "linear_trend"
        )
    )
    expect_true(all(c_q90$climatology > c_mean$climatology))
    expect_true(all(c_wlin$climatology > c_mean$climatology))
})

test_that("epw_aggregate() and shift_epw_aggregate() support xmy, select_year, and custom with physical closure", {
    tmp <- withr::local_tempdir()
    epw_dir <- file.path(tmp, "annual")
    dir.create(epw_dir, recursive = TRUE)

    # Create 5 annual EPWs with strictly ordered temperatures (2050 coolest .. 2054 hottest),
    # except month 7 is hottest in 2052 to verify scope = "month" stitching!
    m_off_2052 <- rep.int(0, 12L)
    m_off_2052[[7L]] <- 12
    paths <- c(
        multi_year_test__write_annual_epw(
            file.path(epw_dir, "y2050.epw"),
            2050L,
            tdb_offset = -2,
            ghi_scale = 0.8
        ),
        multi_year_test__write_annual_epw(
            file.path(epw_dir, "y2051.epw"),
            2051L,
            tdb_offset = 0,
            ghi_scale = 0.9
        ),
        multi_year_test__write_annual_epw(
            file.path(epw_dir, "y2052.epw"),
            2052L,
            tdb_offset = 1,
            ghi_scale = 1.0,
            month_tdb_offsets = m_off_2052
        ),
        multi_year_test__write_annual_epw(
            file.path(epw_dir, "y2053.epw"),
            2053L,
            tdb_offset = 3,
            ghi_scale = 1.1
        ),
        multi_year_test__write_annual_epw(
            file.path(epw_dir, "y2054.epw"),
            2054L,
            tdb_offset = 5,
            ghi_scale = 1.2
        )
    )

    # 1. XMY year scope (high cooling_degree_hours -> 2054; low -> 2050)
    res_xmy_hi <- shift_epw_aggregate(
        paths,
        method = epw_aggregate(
            "xmy",
            metric = "cooling_degree_hours",
            direction = "high",
            scope = "year"
        ),
        dir = file.path(tmp, "out-xmy-hi"),
        sites = "TestCity"
    )
    expect_identical(
        unname(res_xmy_hi$selected_years[[1L]]),
        rep.int(2054L, 12L)
    )
    expect_false(res_xmy_hi$reused[[1L]])

    # Reuse check
    res_xmy_hi_2 <- shift_epw_aggregate(
        paths,
        method = epw_aggregate(
            "xmy",
            metric = "cooling_degree_hours",
            direction = "high",
            scope = "year"
        ),
        dir = file.path(tmp, "out-xmy-hi"),
        sites = "TestCity"
    )
    expect_true(res_xmy_hi_2$reused[[1L]])

    res_xmy_lo <- shift_epw_aggregate(
        paths,
        method = epw_aggregate(
            "xmy",
            metric = "mean_dry_bulb",
            direction = "low",
            scope = "year"
        ),
        dir = file.path(tmp, "out-xmy-lo"),
        sites = "TestCity"
    )
    expect_identical(
        unname(res_xmy_lo$selected_years[[1L]]),
        rep.int(2050L, 12L)
    )

    # 2. XMY month scope (July picks 2052 while other months pick 2054)
    res_xmy_mon <- shift_epw_aggregate(
        paths,
        method = epw_aggregate(
            "xmy",
            metric = "mean_dry_bulb",
            direction = "high",
            scope = "month"
        ),
        dir = file.path(tmp, "out-xmy-mon"),
        sites = "TestCity"
    )
    sel_mon <- res_xmy_mon$selected_years[[1L]]
    expect_identical(unname(sel_mon[["Jul"]]), 2052L)
    expect_identical(unname(sel_mon[["Jan"]]), 2054L)

    # 3. select_year by solar_radiation quantile
    res_q0 <- shift_epw_aggregate(
        paths,
        method = epw_aggregate(
            "select_year",
            metric = "solar_radiation",
            quantile = 0
        ),
        dir = file.path(tmp, "out-sel-q0"),
        sites = "TestCity"
    )
    res_q50 <- shift_epw_aggregate(
        paths,
        method = epw_aggregate(
            "select_year",
            metric = "solar_radiation",
            quantile = 0.5
        ),
        dir = file.path(tmp, "out-sel-q50"),
        sites = "TestCity"
    )
    res_q100 <- shift_epw_aggregate(
        paths,
        method = epw_aggregate(
            "select_year",
            metric = "solar_radiation",
            quantile = 1
        ),
        dir = file.path(tmp, "out-sel-q100"),
        sites = "TestCity"
    )
    expect_identical(unname(res_q0$selected_years[[1L]]), rep.int(2050L, 12L))
    expect_identical(unname(res_q50$selected_years[[1L]]), rep.int(2052L, 12L))
    expect_identical(unname(res_q100$selected_years[[1L]]), rep.int(2054L, 12L))

    # 4. custom month-selection contract
    cust_months <- epw_aggregate(
        "custom",
        id = "alt_years",
        fn = function(years_dt, meta) {
            data.table::data.table(
                month = seq_len(12L),
                year = data.table::fifelse(
                    seq_len(12L) %% 2L == 1L,
                    2051L,
                    2053L
                )
            )
        }
    )
    res_cm <- shift_epw_aggregate(
        paths,
        method = cust_months,
        dir = file.path(tmp, "out-cust-m"),
        sites = "TestCity"
    )
    expect_identical(
        unname(res_cm$selected_years[[1L]]),
        as.integer(data.table::fifelse(
            seq_len(12L) %% 2L == 1L,
            2051L,
            2053L
        ))
    )
    rec_cm <- jsonlite::read_json(res_cm$receipt[[1L]], simplifyVector = TRUE)
    expect_identical(rec_cm$id, "alt_years")
    expect_true(nzchar(rec_cm$fn_hash))

    # 5. custom 8760-row hourly weather contract with mandatory ASHRAE closure
    cust_hourly <- epw_aggregate(
        "custom",
        id = "hourly_closure_test",
        fn = function(years_dt, meta) {
            sub <- data.table::copy(years_dt[years_dt$source_year == 2052L])
            # Deliberately violate Tdp <= Tdb, 0 <= RH <= 100, and GHI >= 0.
            data.table::set(
                sub,
                i = 1:5,
                j = "dew_point_temperature",
                value = sub$dry_bulb_temperature[1:5] + 5
            )
            data.table::set(sub, i = 1:5, j = "relative_humidity", value = 125)
            data.table::set(
                sub,
                i = 1:5,
                j = "global_horizontal_radiation",
                value = -25
            )
            sub
        }
    )
    res_ch <- shift_epw_aggregate(
        paths,
        method = cust_hourly,
        dir = file.path(tmp, "out-cust-h"),
        sites = "TestCity"
    )
    epw_ch <- epw_file_read(res_ch$epw[[1L]])$data()
    expect_identical(nrow(epw_ch), 8760L)
    expect_true(all(
        epw_ch$dew_point_temperature <= epw_ch$dry_bulb_temperature + 1e-6
    ))
    expect_true(all(
        epw_ch$relative_humidity >= 0 & epw_ch$relative_humidity <= 100
    ))
    expect_true(all(epw_ch$global_horizontal_radiation >= 0))

    # Changing custom fn body changes cache key (no stale reuse when overwrite = TRUE)
    cust_hourly_v2 <- epw_aggregate(
        "custom",
        id = "hourly_closure_test",
        fn = function(years_dt, meta) {
            years_dt[years_dt$source_year == 2054L]
        }
    )
    expect_error(
        shift_epw_aggregate(
            paths,
            method = cust_hourly_v2,
            dir = file.path(tmp, "out-cust-h"),
            sites = "TestCity",
            overwrite = FALSE,
            resume = TRUE
        ),
        "cannot be reused"
    )
    expect_error(
        epw_aggregate("custom", fn = function(years_dt) years_dt[1:12]),
        "explicit non-empty `id`"
    )
})

test_that("all 8 daily bias-adjustment methods support output = 'multi_year' and min_period_years preflight catches single-year misuse", {
    tbl <- weather_transforms()
    expect_true("min_period_years" %in% names(tbl))
    expect_identical(
        tbl[tbl$method == "sobie_curry"]$min_period_years[[1L]],
        2L
    )
    expect_identical(
        tbl[tbl$method == "kernel_qdm"]$min_period_years[[1L]],
        2L
    )
    expect_identical(
        tbl[
            tbl$scale == "monthly" & tbl$method == "epwshiftr"
        ]$min_period_years[[1L]],
        1L
    )

    # Preflight catches single-year periods for sobie_curry, kernel_qdm, and daily multi_year.
    single_period <- shift_spec__periods_from_input(2050L)
    multi_period <- shift_spec__periods_from_input(list(mid = 2050:2052))

    expect_error(
        shift_spec__validate_transform_periods(
            daily_transform("sobie_curry"),
            single_period
        ),
        "at least two weather years"
    )
    expect_error(
        shift_spec__validate_transform_periods(
            daily_transform("sobie_curry"),
            multi_period,
            reference = shift_reference(2014L)
        ),
        "at least two weather years"
    )
    expect_true(shift_spec__validate_transform_periods(
        daily_transform("sobie_curry"),
        multi_period,
        reference = shift_reference(2010:2014)
    ))

    daily_bias_methods <- c(
        "linear_scaling",
        "delta_change",
        "qm",
        "qdm",
        "sdm",
        "cdf_t",
        "edcdfm",
        "isimip3basd"
    )
    for (m in daily_bias_methods) {
        t_rep <- daily_transform(m)
        t_my <- daily_transform(m, output = "multi_year")
        expect_identical(t_rep@output_type, "representative_year")
        expect_identical(t_rep@min_period_years, 1L)
        expect_identical(t_my@output_type, "multi_year")
        expect_identical(t_my@min_period_years, 2L)
        expect_error(
            shift_spec__validate_transform_periods(t_my, single_period),
            "at least two weather years"
        )
        expect_true(shift_spec__validate_transform_periods(t_my, multi_period))
    }

    # End-to-end execution of daily_transform("qdm", output = "multi_year") and
    # daily_transform("linear_scaling", output = "multi_year") across Gregorian
    # (including leap year 2052) and 360_day calendars via pipeline__run().
    base_epw <- epw_file_read(system.file(
        "extdata",
        "examples",
        "SGP_Singapore.486980_IWEC.epw",
        package = "epwshiftr",
        mustWork = TRUE
    ))
    obs <- multi_year_test__daily_tas(
        2015:2017,
        base_temp = 18,
        year_trend = 0.2
    )
    hist <- multi_year_test__daily_tas(
        2015:2017,
        base_temp = 17,
        year_trend = 0.2
    )
    fut_greg <- multi_year_test__daily_tas(
        2050:2052,
        base_temp = 20,
        year_trend = 1.5,
        calendar = "proleptic_gregorian"
    )
    fut_360 <- multi_year_test__daily_tas(
        2050:2052,
        base_temp = 20,
        year_trend = 1.5,
        calendar = "360_day"
    )

    for (cfg in list(
        list(method = "linear_scaling", fut = fut_greg),
        list(method = "qdm", fut = fut_360)
    )) {
        tr <- daily_transform(cfg$method, output = "multi_year")
        recipe <- transform__recipe(tr)
        ctx <- morph_test__context(
            climate = cfg$fut,
            recipe = recipe,
            reference_climate = hist,
            observed_reference = obs,
            epw = base_epw
        )
        backend <- epw_morph_backend(recipe$backend)
        res <- backend$run(ctx)
        expect_true(S7::S7_inherits(res, WeatherSequenceResult))
        expect_identical(res@output_type, "multi_year")
        expect_identical(length(res@members), 3L)
        yrs_out <- vapply(res@members, function(m) m@weather_year, integer(1L))
        expect_identical(yrs_out, 2050:2052)
        mean_tdb <- numeric(3L)
        for (i in seq_len(3L)) {
            w <- res@members[[i]]@data
            expect_identical(nrow(w), 8760L)
            expect_identical(unique(as.integer(w$year)), yrs_out[[i]])
            expect_true(all(
                w$dew_point_temperature <= w$dry_bulb_temperature + 1e-6
            ))
            expect_true(all(
                w$relative_humidity >= 0 & w$relative_humidity <= 100
            ))
            mean_tdb[[i]] <- mean(w$dry_bulb_temperature)
        }
        # Year-to-year warming signal must be preserved (not flattened to a single mean).
        expect_true(
            mean_tdb[[3L]] > mean_tdb[[2L]] && mean_tdb[[2L]] > mean_tdb[[1L]]
        )
    }
})

test_that("shift_epw_future(..., aggregate = ...) synthesizes multi-year annual EPW outputs end-to-end", {
    skip_on_cran()
    tmp <- withr::local_tempdir()
    test_local_dependencies(list(
        availability = test_cmip6_availability,
        shift_resolve__cmip6_period_coverage = test_cmip6_period_coverage
    ))
    base_epw <- system.file(
        "extdata",
        "examples",
        "SGP_Singapore.486980_IWEC.epw",
        package = "epwshiftr",
        mustWork = TRUE
    )
    site <- shift_site("Guangzhou", epw = base_epw)

    # Validate upfront rejection of aggregate + background = TRUE.
    expect_error(
        shift_epw_future(
            sites = site,
            climate = shift_cmip6(
                model = "EC-Earth3",
                scenarios = "ssp585",
                member = "r1i1p1f1",
                grid = "gr",
                frequency = "day"
            ),
            periods = 2050:2052,
            transform = daily_transform("epwshiftr"),
            reference = shift_reference(2019:2020),
            dir = file.path(tmp, "bg-err"),
            store = file.path(tmp, "store-bg"),
            control = shift_control(background = TRUE),
            aggregate = epw_aggregate("xmy")
        ),
        "background = TRUE"
    )

    # Dry run preserves aggregate spec on batch metadata without writing aggregated EPWs.
    batch_dry <- shift_epw_future(
        sites = site,
        climate = shift_cmip6(
            model = "EC-Earth3",
            scenarios = "ssp585",
            member = "r1i1p1f1",
            grid = "gr",
            frequency = "mon"
        ),
        periods = 2050:2052,
        transform = monthly_transform("epwshiftr"),
        reference = shift_reference(2019:2020),
        dir = file.path(tmp, "dry-agg"),
        store = file.path(tmp, "store-dry"),
        control = shift_control(dry_run = TRUE, strict = FALSE),
        ui = shift_ui(progress = "none"),
        aggregate = epw_aggregate(
            "xmy",
            metric = "mean_dry_bulb",
            direction = "high"
        )
    )
    expect_true(S7::S7_inherits(
        batch_dry@meta$aggregate_spec,
        EpwAggregateSpec
    ))
    expect_identical(nrow(shift_outputs(batch_dry, aggregated = TRUE)), 0L)

    # Completed foreground run triggers shift_epw_aggregate() and exposes results
    # via shift_outputs(batch, aggregated = TRUE).
    ann_dir <- file.path(tmp, "annual-mock")
    dir.create(ann_dir, recursive = TRUE)
    ann_paths <- c(
        multi_year_test__write_annual_epw(
            file.path(ann_dir, "gz_2050.epw"),
            2050L,
            tdb_offset = 0
        ),
        multi_year_test__write_annual_epw(
            file.path(ann_dir, "gz_2051.epw"),
            2051L,
            tdb_offset = 2
        ),
        multi_year_test__write_annual_epw(
            file.path(ann_dir, "gz_2052.epw"),
            2052L,
            tdb_offset = 5
        )
    )
    testthat::local_mocked_bindings(
        shift_batch__run = function(batch, background = FALSE, ui = NULL) batch,
        shift_status = function(x, ...) "completed",
        shift_outputs = function(
            x,
            store = NULL,
            refresh = TRUE,
            aggregated = FALSE
        ) {
            if (isTRUE(aggregated)) {
                return(x@meta$aggregated)
            }
            data.table::data.table(
                site_id = rep.int("Guangzhou", 3L),
                source_id = rep.int("EC-Earth3", 3L),
                experiment_id = rep.int("ssp585", 3L),
                variant_label = rep.int("r1i1p1f1", 3L),
                period = as.character(2050:2052),
                status = rep.int("written", 3L),
                export_path = ann_paths
            )
        }
    )
    batch_run <- shift_epw_future(
        sites = site,
        climate = shift_cmip6(
            model = "EC-Earth3",
            scenarios = "ssp585",
            member = "r1i1p1f1",
            grid = "gr",
            frequency = "mon"
        ),
        periods = 2050:2052,
        transform = monthly_transform("epwshiftr"),
        reference = shift_reference(2019:2020),
        dir = file.path(tmp, "run-agg"),
        store = file.path(tmp, "store-run"),
        control = shift_control(strict = FALSE),
        ui = shift_ui(progress = "none"),
        aggregate = epw_aggregate(
            "select_year",
            metric = "mean_dry_bulb",
            quantile = 1
        )
    )
    agg_out <- shift_outputs(batch_run, aggregated = TRUE)
    expect_identical(nrow(agg_out), 1L)
    expect_identical(agg_out$method[[1L]], "select_year")
    expect_identical(unname(agg_out$selected_years[[1L]]), rep.int(2052L, 12L))
    expect_true(file.exists(agg_out$epw[[1L]]))

    # Cross-session reopening via shift_batch_get() preserves persisted aggregated manifest.
    reopened <- shift_batch_get(
        batch_run@ids$batch_id,
        store = file.path(tmp, "store-run")
    )
    expect_true(is.data.frame(reopened@meta$aggregated))
    expect_identical(nrow(reopened@meta$aggregated), 1L)
    expect_identical(reopened@meta$aggregated$epw[[1L]], agg_out$epw[[1L]])
})

test_that("monthly execution, role-scoped year weights, and edge-case guards work end-to-end", {
    base_epw <- epw_file_read(system.file(
        "extdata",
        "examples",
        "SGP_Singapore.486980_IWEC.epw",
        package = "epwshiftr",
        mustWork = TRUE
    ))

    # Build canonical multi-year monthly CMIP6 data where 2054 is a warm outlier.
    build_monthly <- function(years, period_lbl, offsets, tas_base = 299) {
        rows <- lapply(seq_along(years), function(yi) {
            yr <- as.integer(years[[yi]])
            off <- offsets[[yi]]
            times <- as.POSIXct(
                sprintf("%04d-%02d-15 00:00:00", yr, seq_len(12L)),
                tz = "UTC"
            )
            mk <- function(var, val, units) {
                data.table::data.table(
                    activity_drs = "ScenarioMIP",
                    institution_id = "TEST",
                    source_id = "ModelA",
                    experiment_id = "ssp585",
                    member_id = "r1i1p1f1",
                    table_id = "Amon",
                    variable_id = var,
                    time = times,
                    year = rep.int(yr, 12L),
                    month = seq_len(12L),
                    day = rep.int(15L, 12L),
                    period = rep.int(period_lbl, 12L),
                    lon = rep.int(103.98, 12L),
                    lat = rep.int(1.37, 12L),
                    units = rep.int(units, 12L),
                    value = val
                )
            }
            data.table::rbindlist(list(
                mk("tas", rep.int(tas_base + off, 12L), "K"),
                mk("tasmin", rep.int(tas_base - 3 + off, 12L), "K"),
                mk("tasmax", rep.int(tas_base + 3 + off, 12L), "K"),
                mk("hurs", rep.int(75, 12L), "%"),
                mk("psl", rep.int(101000, 12L), "Pa"),
                mk("rsds", rep.int(200, 12L), "W m-2"),
                mk("rlds", rep.int(390, 12L), "W m-2"),
                mk("sfcWind", rep.int(3.0, 12L), "m s-1"),
                mk("clt", rep.int(60, 12L), "%")
            ))
        })
        data.table::rbindlist(rows, use.names = TRUE)
    }

    hist_mon <- build_monthly(
        2015:2017,
        "hist",
        c(0, 0, 0),
        tas_base = 298
    )
    fut_mon <- build_monthly(
        2050:2054,
        "2050s",
        c(0, 0.2, 0.4, 0.6, 12.0),
        tas_base = 300
    )

    run_monthly <- function(agg) {
        tr <- monthly_transform("epwshiftr", climate_aggregate = agg)
        recipe <- transform__recipe(tr)
        ctx <- morph_test__context(
            climate = fut_mon,
            recipe = recipe,
            reference_climate = hist_mon,
            epw = base_epw
        )
        epw_morph_backend(recipe$backend)$run(ctx)
    }

    res_mean <- run_monthly(climate_aggregate("mean"))
    res_med <- run_monthly(climate_aggregate("median"))
    res_q90 <- run_monthly(climate_aggregate("quantile", probs = 0.9))
    # Explicit weights keyed ONLY to future years (2050:2054) must NOT fail on
    # historical reference years (2015:2017); historical role falls back to mean.
    res_wt <- run_monthly(climate_aggregate(
        "weighted_mean",
        weights = c(
            "2050" = 1,
            "2051" = 1,
            "2052" = 1,
            "2053" = 1,
            "2054" = 20
        )
    ))

    tdb_mean <- mean(res_mean$data$dry_bulb_temperature)
    tdb_med <- mean(res_med$data$dry_bulb_temperature)
    tdb_q90 <- mean(res_q90$data$dry_bulb_temperature)
    tdb_wt <- mean(res_wt$data$dry_bulb_temperature)
    expect_true(tdb_mean > tdb_med + 1.0)
    expect_true(tdb_q90 > tdb_mean + 1.0)
    expect_true(tdb_wt > tdb_mean + 3.0)

    # Zero-weight finite subset returns NA_real_ (not NaN) in vector and grouped modes.
    zero_w <- climate_aggregate(
        "weighted_mean",
        weights = c("2050" = 0, "2051" = 1)
    )
    expect_true(is.na(climate_agg__apply_vector(
        c(10, NA_real_),
        c(2050L, 2051L),
        zero_w
    )))
    expect_false(is.nan(climate_agg__apply_vector(
        c(10, NA_real_),
        c(2050L, 2051L),
        zero_w
    )))
    g2 <- collapse::GRP(c("a", "a", "b", "b"), sort = FALSE)
    g_out <- climate_agg__apply_grouped(
        c(10, NA_real_, 10, 20),
        g = g2,
        years = c(2050L, 2051L, 2050L, 2051L),
        spec = zero_w
    )
    expect_true(is.na(g_out[[1L]]) && !is.nan(g_out[[1L]]))
    expect_equal(g_out[[2L]], 20)

    # Missing years in grouped weighted_mean fails with clear error.
    expect_error(
        climate_agg__apply_grouped(
            c(1, 2, 3, 4),
            g = g2,
            years = NULL,
            spec = climate_aggregate("weighted_mean", weights = "linear_trend")
        ),
        "requires calendar year metadata"
    )

    # repair_temp_order guards finite tasmin > tasmax when tas is NA.
    rep_na <- climate_agg__repair_temp_order(NA_real_, 25, 20)
    expect_identical(rep_na$n_repaired, 1L)
    expect_equal(rep_na$tasmin, 22.5)
    expect_equal(rep_na$tasmax, 22.5)

    # "mean" shorthand is accepted by distribution-mapping / sequence methods.
    expect_true(S7::S7_inherits(
        daily_transform("qm_morphing", climate_aggregate = "mean"),
        WeatherTransformSpec
    ))
    expect_true(S7::S7_inherits(
        hourly_transform("kernel_qdm", climate_aggregate = "mean"),
        WeatherTransformSpec
    ))
})

test_that("epw_aggregate custom reuse, intact-year defaults, peak_dry_bulb monotonicity, and hourly validation hold", {
    tmp <- withr::local_tempdir()
    epw_dir <- file.path(tmp, "annual")
    dir.create(epw_dir, recursive = TRUE)
    paths <- c(
        multi_year_test__write_annual_epw(
            file.path(epw_dir, "y2060.epw"),
            2060L,
            tdb_offset = -1
        ),
        multi_year_test__write_annual_epw(
            file.path(epw_dir, "y2061.epw"),
            2061L,
            tdb_offset = 1
        ),
        multi_year_test__write_annual_epw(
            file.path(epw_dir, "y2062.epw"),
            2062L,
            tdb_offset = 4
        )
    )

    # Intact-year methods default to 0h smoothing while month-stitching defaults to 6h.
    expect_identical(epw_aggregate("select_year")@boundary_smoothing_hours, 0L)
    expect_identical(
        epw_aggregate("xmy", scope = "year")@boundary_smoothing_hours,
        0L
    )
    expect_identical(
        epw_aggregate("xmy", scope = "month")@boundary_smoothing_hours,
        6L
    )
    expect_identical(epw_aggregate("tmy")@boundary_smoothing_hours, 6L)

    # select_year with peak_dry_bulb is monotone across quantile = 0 vs 1.
    r_p0 <- shift_epw_aggregate(
        paths,
        method = epw_aggregate(
            "select_year",
            metric = "peak_dry_bulb",
            quantile = 0
        ),
        dir = file.path(tmp, "p0"),
        sites = "CityA"
    )
    r_p1 <- shift_epw_aggregate(
        paths,
        method = epw_aggregate(
            "select_year",
            metric = "peak_dry_bulb",
            quantile = 1
        ),
        dir = file.path(tmp, "p1"),
        sites = "CityA"
    )
    expect_identical(unname(r_p0$selected_years[[1L]]), rep.int(2060L, 12L))
    expect_identical(unname(r_p1$selected_years[[1L]]), rep.int(2062L, 12L))
    # Intact year with default 0h smoothing preserves Dec 31 -> Jan 1 untouched.
    orig_2062 <- epw_file_read(paths[[3L]])$data()
    out_2062 <- epw_file_read(r_p1$epw[[1L]])$data()
    expect_equal(
        out_2062$dry_bulb_temperature[c(1L, 8760L)],
        orig_2062$dry_bulb_temperature[c(1L, 8760L)]
    )

    # Both custom contracts reuse cleanly on second call with resume = TRUE.
    cust_m <- epw_aggregate(
        "custom",
        id = "reuse_months",
        fn = function(years_dt, meta) {
            data.table::data.table(
                month = seq_len(12L),
                year = rep.int(2061L, 12L)
            )
        }
    )
    cm1 <- shift_epw_aggregate(
        paths,
        method = cust_m,
        dir = file.path(tmp, "cm"),
        sites = "CityA"
    )
    cm2 <- shift_epw_aggregate(
        paths,
        method = cust_m,
        dir = file.path(tmp, "cm"),
        sites = "CityA",
        resume = TRUE
    )
    expect_false(cm1$reused[[1L]])
    expect_true(cm2$reused[[1L]])

    cust_h <- epw_aggregate(
        "custom",
        id = "reuse_hourly",
        fn = function(years_dt, meta) {
            sub <- data.table::copy(years_dt[years_dt$source_year == 2061L])
            # Set nighttime hour (ghi == 0) with spurious positive dni to verify zeroing.
            night_i <- which(sub$global_horizontal_radiation == 0)[[1L]]
            data.table::set(
                sub,
                i = night_i,
                j = "direct_normal_radiation",
                value = 150
            )
            sub
        }
    )
    ch1 <- shift_epw_aggregate(
        paths,
        method = cust_h,
        dir = file.path(tmp, "ch"),
        sites = "CityA"
    )
    ch2 <- shift_epw_aggregate(
        paths,
        method = cust_h,
        dir = file.path(tmp, "ch"),
        sites = "CityA",
        resume = TRUE
    )
    expect_false(ch1$reused[[1L]])
    expect_true(ch2$reused[[1L]])
    ch_epw <- epw_file_read(ch1$epw[[1L]])$data()
    zero_ghi <- which(ch_epw$global_horizontal_radiation == 0)
    expect_true(all(ch_epw$direct_normal_radiation[zero_ghi] == 0))
    expect_true(all(ch_epw$diffuse_horizontal_radiation[zero_ghi] == 0))

    # Custom hourly validation rejects misaligned calendar and all-NA core columns.
    bad_cal <- epw_aggregate(
        "custom",
        id = "bad_cal",
        fn = function(years_dt) {
            sub <- data.table::copy(years_dt[years_dt$source_year == 2060L])
            data.table::set(sub, i = 1L, j = "month", value = 12L)
            sub
        }
    )
    expect_error(
        shift_epw_aggregate(
            paths,
            method = bad_cal,
            dir = file.path(tmp, "bad-cal"),
            sites = "CityA"
        ),
        "misaligned"
    )

    bad_na <- epw_aggregate(
        "custom",
        id = "bad_na",
        fn = function(years_dt) {
            sub <- data.table::copy(years_dt[years_dt$source_year == 2060L])
            data.table::set(
                sub,
                j = "dry_bulb_temperature",
                value = rep.int(NA_real_, nrow(sub))
            )
            sub
        }
    )
    expect_error(
        shift_epw_aggregate(
            paths,
            method = bad_na,
            dir = file.path(tmp, "bad-na"),
            sites = "CityA"
        ),
        "all-missing"
    )
})

test_that("daily multi-year output covers all 8 methods, enforces complete years, and validates preflight controls", {
    base_epw <- epw_file_read(system.file(
        "extdata",
        "examples",
        "SGP_Singapore.486980_IWEC.epw",
        package = "epwshiftr",
        mustWork = TRUE
    ))
    obs <- multi_year_test__daily_tas(
        2015:2017,
        base_temp = 18,
        year_trend = 0.2,
        calendar = "365_day"
    )
    hist <- multi_year_test__daily_tas(
        2015:2017,
        base_temp = 17,
        year_trend = 0.2,
        calendar = "365_day"
    )
    fut <- multi_year_test__daily_tas(
        2050:2052,
        base_temp = 20,
        year_trend = 1.2,
        calendar = "365_day"
    )

    for (m in c(
        "delta_change",
        "qm",
        "sdm",
        "cdf_t",
        "edcdfm",
        "isimip3basd"
    )) {
        tr <- daily_transform(m, output = "multi_year")
        recipe <- transform__recipe(tr)
        ctx <- morph_test__context(
            climate = fut,
            recipe = recipe,
            reference_climate = hist,
            observed_reference = obs,
            epw = base_epw
        )
        res <- suppressWarnings(epw_morph_backend(recipe$backend)$run(ctx))
        expect_true(S7::S7_inherits(res, WeatherSequenceResult))
        expect_identical(length(res@members), 3L)
        # Lean scalar provenance (no 365-row table duplicated on member provenance).
        expect_identical(res@members[[1L]]@provenance$n_days, 365L)
        expect_null(res@members[[1L]]@provenance$daily_targets)
    }

    # Partial year in daily multi_year must fail loudly instead of silently interpolating.
    fut_partial <- fut[!(fut$year == 2051L & fut$month > 6L)]
    tr_ls <- daily_transform("linear_scaling", output = "multi_year")
    ctx_partial <- morph_test__context(
        climate = fut_partial,
        recipe = transform__recipe(tr_ls),
        reference_climate = hist,
        observed_reference = obs,
        epw = base_epw
    )
    expect_error(
        epw_morph_backend(transform__recipe(tr_ls)$backend)$run(ctx_partial),
        "incomplete"
    )

    # Preflight rejects aggregate with single multi-year period + representative-year transform,
    # and rejects custom climate_aggregate with background = TRUE.
    tmp <- withr::local_tempdir()
    site <- shift_site(
        "Singapore",
        epw = system.file(
            "extdata",
            "examples",
            "SGP_Singapore.486980_IWEC.epw",
            package = "epwshiftr",
            mustWork = TRUE
        )
    )
    expect_error(
        shift_epw_future(
            sites = site,
            climate = shift_cmip6("EC-Earth3", "ssp585"),
            periods = list(mid = 2050:2054),
            transform = monthly_transform("epwshiftr"),
            dir = file.path(tmp, "agg-err"),
            store = file.path(tmp, "store-agg-err"),
            aggregate = epw_aggregate("tmy")
        ),
        "at least 2 annual EPW outputs"
    )
    expect_error(
        shift_epw_future(
            sites = site,
            climate = shift_cmip6("EC-Earth3", "ssp585"),
            periods = list(mid = 2050:2054),
            transform = monthly_transform(
                "epwshiftr",
                climate_aggregate = climate_aggregate(
                    "custom",
                    id = "bg_test",
                    fn = function(x) mean(x)
                )
            ),
            dir = file.path(tmp, "bg-cust"),
            store = file.path(tmp, "store-bg-cust"),
            control = shift_control(background = TRUE)
        ),
        "background = TRUE"
    )
})

# vim: fdm=marker :
