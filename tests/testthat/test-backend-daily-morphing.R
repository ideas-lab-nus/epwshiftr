# Helper to build synthetic multi-year daily CMIP6 climate tables covering all
# full-variable daily morphing drivers in native CMIP6 units across 360_day,
# 365_day, and proleptic_gregorian calendars.
# daily_morph_test__climate {{{
daily_morph_test__climate <- function(
    years,
    calendar = "proleptic_gregorian",
    tas_c = 27.0,
    tas_dtr = 6.0,
    huss = 0.016,
    hurs = 75.0,
    psl = 101325.0,
    rlds = 380.0,
    rsds = 220.0,
    wind = 3.0,
    clt = 50.0,
    pr_mm_day = 4.0,
    year_offsets = rep.int(0, length(years)),
    include_ps = FALSE,
    include_psl = TRUE,
    include_huss = TRUE,
    include_hurs = TRUE,
    include_pr = TRUE,
    include_extrema = TRUE
) {
    rows <- lapply(seq_along(years), function(yi) {
        yr <- as.integer(years[[yi]])
        off <- as.numeric(year_offsets[[yi]])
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
            dates <- seq(
                as.Date(sprintf("%04d-01-01", yr)),
                as.Date(sprintf("%04d-12-31", yr)),
                by = "1 day"
            )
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

        mk <- function(var, val, units) {
            data.table::data.table(
                variable_id = rep.int(var, n_days),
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
                units = rep.int(units, n_days),
                frequency = rep.int("day", n_days),
                value = as.numeric(rep_len(val, n_days))
            )
        }

        parts <- list(
            mk("tas", (tas_c + off) + 273.15, "K")
        )
        if (isTRUE(include_extrema)) {
            parts <- c(
                parts,
                list(
                    mk("tasmin", (tas_c - tas_dtr / 2 + off) + 273.15, "K"),
                    mk("tasmax", (tas_c + tas_dtr / 2 + off) + 273.15, "K")
                )
            )
        }
        if (isTRUE(include_huss)) {
            parts <- c(parts, list(mk("huss", huss + off * 0.0002, "kg kg-1")))
        }
        if (isTRUE(include_hurs)) {
            parts <- c(
                parts,
                list(mk("hurs", pmin(100, pmax(0, hurs + off)), "%"))
            )
        }
        if (isTRUE(include_psl)) {
            parts <- c(parts, list(mk("psl", psl + off * 50, "Pa")))
        }
        if (isTRUE(include_ps)) {
            parts <- c(parts, list(mk("ps", psl + off * 50, "Pa")))
        }
        parts <- c(
            parts,
            list(
                mk("rlds", rlds + off * 4, "W m-2"),
                mk("rsds", pmax(0, rsds + off * 10), "W m-2"),
                mk("sfcWind", pmax(0, wind + off * 0.2), "m s-1"),
                mk("clt", pmin(100, pmax(0, clt + off * 2)), "%")
            )
        )
        if (isTRUE(include_pr)) {
            parts <- c(
                parts,
                list(mk(
                    "pr",
                    pmax(0, pr_mm_day + off * 0.5) / 86400,
                    "kg m-2 s-1"
                ))
            )
        }
        data.table::rbindlist(parts, use.names = TRUE)
    })
    data.table::rbindlist(rows, use.names = TRUE)
}
# }}}

test_that("daily_transform('epwshiftr') defaults to full-variable morphing and enforces dynamic contracts", {
    tr_all <- daily_transform("epwshiftr")
    expect_identical(tr_all@options$variables, "all")
    expect_identical(tr_all@options$humidity_source, "auto")
    expect_identical(tr_all@options$diffuse_model, "rbl_2010")
    expect_identical(tr_all@options$illuminance_model, "perez_1990")
    expect_identical(tr_all@options$precipitation, "required")
    expect_identical(tr_all@options$window_days, 31L)

    # All 4 variable alternatives (huss/hurs x psl/ps) are exposed for discovery.
    vsets <- tr_all@required_inputs$model_future@variable_sets
    expect_identical(length(vsets), 4L)
    expect_true(any(vapply(
        vsets,
        function(v) {
            all(
                c(
                    "tas",
                    "huss",
                    "psl",
                    "rlds",
                    "rsds",
                    "sfcWind",
                    "clt",
                    "pr"
                ) %in%
                    v
            )
        },
        logical(1L)
    )))
    expect_true(any(vapply(
        vsets,
        function(v) {
            all(
                c(
                    "tas",
                    "hurs",
                    "ps",
                    "rlds",
                    "rsds",
                    "sfcWind",
                    "clt",
                    "pr"
                ) %in%
                    v
            )
        },
        logical(1L)
    )))

    # Pinning humidity_source and disabling precipitation narrows the variable sets
    # and strips the opposing humidity variable from optional_variables.
    tr_huss_nopr <- daily_transform(
        "epwshiftr",
        humidity_source = "huss",
        precipitation = "off"
    )
    vsets_hn <- tr_huss_nopr@required_inputs$model_future@variable_sets
    expect_identical(length(vsets_hn), 2L)
    expect_true(all(vapply(
        vsets_hn,
        function(v) "huss" %in% v && !"pr" %in% v,
        logical(1L)
    )))
    expect_false("hurs" %in% unlist(tr_huss_nopr@optional_variables))
    rules_hn <- transform__recipe(tr_huss_nopr)$rules
    expect_identical(
        rules_hn$variable_id[rules_hn$step == "rh"],
        "huss"
    )

    tr_hurs_only <- daily_transform(
        "epwshiftr",
        humidity_source = "hurs"
    )
    expect_false("huss" %in% unlist(tr_hurs_only@optional_variables))
    rules_ho <- transform__recipe(tr_hurs_only)$rules
    expect_identical(
        rules_ho$variable_id[rules_ho$step == "rh"],
        "hurs"
    )

    # BTWS defaults to variables = "all" and requires tas, tasmin, tasmax + full drivers.
    tr_btws <- daily_transform("epwshiftr", reconstruction = "btws")
    expect_identical(tr_btws@options$variables, "all")
    expect_true(all(vapply(
        tr_btws@required_inputs$model_future@variable_sets,
        function(v) {
            all(
                c(
                    "tas",
                    "tasmin",
                    "tasmax",
                    "rsds",
                    "rlds",
                    "sfcWind",
                    "clt",
                    "pr"
                ) %in%
                    v
            )
        },
        logical(1L)
    )))

    # Temperature-only mode exposes only tas (+ optional tasmin/tasmax) and rejects
    # full-variable-only options explicitly.
    tr_temp <- daily_transform("epwshiftr", variables = "temperature")
    expect_identical(tr_temp@options$variables, "temperature")
    expect_identical(
        tr_temp@required_inputs$model_future@variable_sets,
        list("tas")
    )
    expect_error(
        daily_transform(
            "epwshiftr",
            variables = "temperature",
            precipitation = "off"
        ),
        'variables = "all"'
    )
    expect_error(
        daily_transform(
            "epwshiftr",
            variables = "temperature",
            diffuse_model = "preserve_fraction"
        ),
        'variables = "all"'
    )

    # JSON persistence round-trip preserves all options for both modes.
    for (tr in list(tr_all, tr_huss_nopr, tr_btws, tr_temp)) {
        restored <- transform__from_spec(
            jsonlite::fromJSON(
                jsonlite::toJSON(
                    transform__spec_value(tr),
                    auto_unbox = TRUE,
                    null = "null"
                ),
                simplifyVector = FALSE
            )
        )
        expect_identical(restored@options, tr@options)
        expect_identical(
            restored@required_inputs$model_future@variable_sets,
            tr@required_inputs$model_future@variable_sets
        )
    }

    # weather_transforms() reflects full-variable daily morphing cleanly.
    catalog <- weather_transforms()
    row_power <- catalog[
        catalog$scale == "daily" &
            catalog$method == "epwshiftr" &
            catalog$reconstruction == "power"
    ]
    expect_identical(nrow(row_power), 1L)
    expect_identical(row_power$min_period_years[[1L]], 1L)
})

test_that("full-variable daily morphing transforms all EPW variables with exact ASHRAE and radiative closure", {
    base_epw <- epw_file_read(system.file(
        "extdata",
        "examples",
        "SGP_Singapore.486980_IWEC.epw",
        package = "epwshiftr",
        mustWork = TRUE
    ))
    base_dt <- epw_file__calculation_weather(base_epw$data())

    hist_daily <- daily_morph_test__climate(
        2015:2017,
        tas_c = 26.0,
        tas_dtr = 6.0,
        huss = 0.015,
        hurs = 75.0,
        psl = 101000.0,
        rlds = 350.0,
        rsds = 200.0,
        wind = 2.0,
        clt = 50.0,
        pr_mm_day = 4.0
    )
    fut_daily <- daily_morph_test__climate(
        2050:2052,
        tas_c = 28.0,
        tas_dtr = 8.0,
        huss = 0.016,
        hurs = 80.0,
        psl = 101200.0,
        rlds = 385.0,
        rsds = 220.0,
        wind = 2.5,
        clt = 70.0,
        pr_mm_day = 6.0
    )

    # 1. POWER reconstruction with default huss + psl + rbl_2010 + perez_1990 + pr
    tr_power <- daily_transform("epwshiftr", window_days = 15L)
    ctx_power <- morph_test__context(
        climate = fut_daily,
        recipe = transform__recipe(tr_power),
        reference_climate = hist_daily,
        epw = base_epw
    )
    res_power <- suppressWarnings(morpher__run_context(ctx_power))
    w <- res_power$data
    expect_identical(nrow(w), 8760L)
    expect_identical(nrow(res_power$factors), 365L)

    # Temperature closure: +2 C mean, +2 C DTR -> min +1 C, max +3 C
    expect_lt(max(abs(res_power$factors$mean_closure_error)), 1e-8)
    expect_lt(max(abs(res_power$factors$minimum_closure_error)), 1e-8)
    expect_lt(max(abs(res_power$factors$maximum_closure_error)), 1e-8)
    expect_equal(
        mean(w$dry_bulb_temperature) - mean(base_dt$dry_bulb_temperature),
        2.0,
        tolerance = 1e-6
    )

    # Pressure: exact +200 Pa shift
    expect_equal(
        w$atmospheric_pressure,
        base_dt$atmospheric_pressure + 200,
        tolerance = 1e-6
    )

    # Humidity (auto selected huss): 0 <= RH <= 100 and Tdp <= Tdb everywhere
    expect_true(all(w$daily_morph_humidity_source == "huss"))
    expect_true(all(w$relative_humidity >= 0 & w$relative_humidity <= 100))
    expect_true(all(w$dew_point_temperature <= w$dry_bulb_temperature + 1e-6))

    # Sky IR: exact 385/350 = 1.1x scaling
    expect_equal(
        w$horizontal_infrared_radiation_intensity_from_sky,
        round(
            base_dt$horizontal_infrared_radiation_intensity_from_sky *
                (385 / 350)
        ),
        tolerance = 1
    )

    # Solar shortwave & radiative closure: 220/200 = 1.1x GHI (capped by ETR),
    # 0 <= DHI <= GHI, nighttime zeroing, Perez illuminance populated
    expect_true(all(w$global_horizontal_radiation >= 0))
    expect_true(all(w$diffuse_horizontal_radiation >= 0))
    expect_true(all(w$direct_normal_radiation >= 0))
    expect_true(all(
        w$diffuse_horizontal_radiation <= w$global_horizontal_radiation + 1e-6
    ))
    night_idx <- which(w$global_horizontal_radiation == 0)
    expect_true(all(w$diffuse_horizontal_radiation[night_idx] == 0))
    expect_true(all(w$direct_normal_radiation[night_idx] == 0))
    expect_true(
        mean(w$global_horizontal_radiation) >
            mean(base_dt$global_horizontal_radiation)
    )

    # Wind speed: exact 2.5/2.0 = 1.25x scaling
    expect_equal(w$wind_speed, base_dt$wind_speed * 1.25, tolerance = 1e-1)

    # Sky cover: +20% -> +2 tenths (5 -> 7), opaque <= total <= 10
    expect_identical(unique(as.integer(w$total_sky_cover)), 7L)
    expect_true(all(w$opaque_sky_cover <= w$total_sky_cover))

    # Precipitation: 6/4 = 1.5x scaling on wet hours, 0 on dry hours
    expect_equal(
        w$liquid_precip_depth,
        base_dt$liquid_precip_depth * 1.5,
        tolerance = 1e-1
    )

    # 2. hurs + ps-only + precipitation = "off" + preserve_fraction + preserve illuminance
    hist_hurs_ps <- daily_morph_test__climate(
        2015:2017,
        hurs = 75.0,
        psl = 101000.0,
        include_huss = FALSE,
        include_psl = FALSE,
        include_ps = TRUE,
        include_pr = FALSE
    )
    fut_hurs_ps <- daily_morph_test__climate(
        2050:2052,
        tas_c = 28.0,
        hurs = 80.0,
        psl = 101300.0,
        include_huss = FALSE,
        include_psl = FALSE,
        include_ps = TRUE,
        include_pr = FALSE
    )
    tr_hurs <- daily_transform(
        "epwshiftr",
        humidity_source = "hurs",
        diffuse_model = "preserve_fraction",
        illuminance_model = "preserve",
        precipitation = "off"
    )
    res_hurs <- suppressWarnings(morpher__run_context(morph_test__context(
        climate = fut_hurs_ps,
        recipe = transform__recipe(tr_hurs),
        reference_climate = hist_hurs_ps,
        epw = base_epw
    )))
    wh <- res_hurs$data
    expect_true(all(wh$daily_morph_humidity_source == "hurs"))
    expect_equal(
        wh$relative_humidity,
        pmin(100, base_dt$relative_humidity + 5),
        tolerance = 1e-6
    )
    expect_equal(
        wh$atmospheric_pressure,
        base_dt$atmospheric_pressure + 300,
        tolerance = 1e-6
    )
    expect_equal(
        wh$liquid_precip_depth,
        base_dt$liquid_precip_depth,
        tolerance = 1e-6
    )
    expect_true(all(wh$dew_point_temperature <= wh$dry_bulb_temperature + 1e-6))

    # 3. BTWS reconstruction full-variable execution
    tr_btws <- daily_transform("epwshiftr", reconstruction = "btws")
    res_btws <- suppressWarnings(morpher__run_context(morph_test__context(
        climate = fut_daily,
        recipe = transform__recipe(tr_btws),
        reference_climate = hist_daily,
        epw = base_epw
    )))
    expect_lt(max(abs(res_btws$factors$mean_closure_error)), 1e-8)
    expect_equal(
        res_btws$data$atmospheric_pressure,
        base_dt$atmospheric_pressure + 200,
        tolerance = 1e-6
    )
    expect_equal(
        res_btws$data$wind_speed,
        base_dt$wind_speed * 1.25,
        tolerance = 1e-1
    )
    expect_identical(unique(as.integer(res_btws$data$total_sky_cover)), 7L)
})

test_that("full-variable daily morphing matches monthly_transform('epwshiftr') under constant climate change signals", {
    base_epw <- epw_file_read(system.file(
        "extdata",
        "examples",
        "SGP_Singapore.486980_IWEC.epw",
        package = "epwshiftr",
        mustWork = TRUE
    ))

    # Constant signals across all days and months: +2 K tas (no DTR change),
    # +0.001 kg/kg huss, +200 Pa psl, x1.10 rlds, x1.10 rsds, x1.20 wind,
    # +10% clt, x1.25 pr.
    hist_d <- daily_morph_test__climate(
        2015:2017,
        tas_c = 26.0,
        tas_dtr = 6.0,
        huss = 0.015,
        psl = 101000.0,
        rlds = 350.0,
        rsds = 200.0,
        wind = 2.0,
        clt = 50.0,
        pr_mm_day = 4.0,
        include_hurs = FALSE
    )
    fut_d <- daily_morph_test__climate(
        2050:2052,
        tas_c = 28.0,
        tas_dtr = 6.0,
        huss = 0.016,
        psl = 101200.0,
        rlds = 385.0,
        rsds = 220.0,
        wind = 2.4,
        clt = 60.0,
        pr_mm_day = 5.0,
        include_hurs = FALSE
    )

    res_daily <- suppressWarnings(morpher__run_context(morph_test__context(
        climate = fut_d,
        recipe = transform__recipe(daily_transform(
            "epwshiftr",
            humidity_source = "huss"
        )),
        reference_climate = hist_d,
        epw = base_epw
    )))

    # Construct matching constant monthly climate data for monthly_transform("epwshiftr")
    build_mon <- function(
        years,
        period_lbl,
        tas_c,
        huss,
        psl,
        rlds,
        rsds,
        wind,
        clt,
        pr_mm_day
    ) {
        rows <- lapply(years, function(yr) {
            times <- as.POSIXct(
                sprintf("%04d-%02d-15 00:00:00", yr, 1:12),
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
                    frequency = "mon",
                    variable_id = var,
                    time = times,
                    year = rep.int(as.integer(yr), 12L),
                    month = 1:12,
                    day = rep.int(15L, 12L),
                    period = rep.int(period_lbl, 12L),
                    lon = rep.int(103.98, 12L),
                    lat = rep.int(1.37, 12L),
                    units = rep.int(units, 12L),
                    value = rep.int(as.numeric(val), 12L)
                )
            }
            data.table::rbindlist(list(
                mk("tas", tas_c + 273.15, "K"),
                mk("tasmin", tas_c - 3 + 273.15, "K"),
                mk("tasmax", tas_c + 3 + 273.15, "K"),
                mk("huss", huss, "kg kg-1"),
                mk("ps", psl, "Pa"),
                mk("psl", psl, "Pa"),
                mk("rlds", rlds, "W m-2"),
                mk("rsds", rsds, "W m-2"),
                mk("sfcWind", wind, "m s-1"),
                mk("clt", clt, "%"),
                mk("pr", pr_mm_day / 86400, "kg m-2 s-1")
            ))
        })
        data.table::rbindlist(rows, use.names = TRUE)
    }
    hist_m <- build_mon(
        2015:2017,
        "hist",
        26.0,
        0.015,
        101000.0,
        350.0,
        200.0,
        2.0,
        50.0,
        4.0
    )
    fut_m <- build_mon(
        2050:2052,
        "2050s",
        28.0,
        0.016,
        101200.0,
        385.0,
        220.0,
        2.4,
        60.0,
        5.0
    )

    res_monthly <- suppressWarnings(morpher__run_context(morph_test__context(
        climate = fut_m,
        recipe = transform__recipe(monthly_transform(
            "epwshiftr",
            humidity_source = "huss",
            transition_hours = 0L
        )),
        reference_climate = hist_m,
        epw = base_epw
    )))

    wd <- res_daily$data
    wm <- res_monthly$data
    expect_equal(
        wd$dry_bulb_temperature,
        wm$dry_bulb_temperature,
        tolerance = 1e-1
    )
    expect_equal(
        wd$atmospheric_pressure,
        wm$atmospheric_pressure,
        tolerance = 1e-1
    )
    expect_equal(wd$relative_humidity, wm$relative_humidity, tolerance = 1.0)
    expect_equal(
        wd$dew_point_temperature,
        wm$dew_point_temperature,
        tolerance = 0.2
    )
    expect_equal(
        wd$horizontal_infrared_radiation_intensity_from_sky,
        wm$horizontal_infrared_radiation_intensity_from_sky,
        tolerance = 1
    )
    expect_equal(
        wd$global_horizontal_radiation,
        wm$global_horizontal_radiation,
        tolerance = 1
    )
    expect_equal(
        wd$diffuse_horizontal_radiation,
        wm$diffuse_horizontal_radiation,
        tolerance = 1
    )
    expect_equal(
        wd$direct_normal_radiation,
        wm$direct_normal_radiation,
        tolerance = 1
    )
    expect_equal(wd$wind_speed, wm$wind_speed, tolerance = 0.1)
    expect_identical(
        as.integer(wd$total_sky_cover),
        as.integer(wm$total_sky_cover)
    )
    expect_equal(
        wd$liquid_precip_depth,
        wm$liquid_precip_depth,
        tolerance = 0.1
    )
})

test_that("full-variable daily morphing handles 360_day/365_day/leap calendars, climate_aggregate(), and physical edge cases", {
    base_epw <- epw_file_read(system.file(
        "extdata",
        "examples",
        "SGP_Singapore.486980_IWEC.epw",
        package = "epwshiftr",
        mustWork = TRUE
    ))

    # 1. All 3 CF calendars + single-year period (2052 leap year)
    for (cal in c("360_day", "365_day", "proleptic_gregorian")) {
        h_cal <- daily_morph_test__climate(2015:2016, calendar = cal)
        f_cal <- daily_morph_test__climate(2052L, calendar = cal, tas_c = 29.0)
        res_cal <- suppressWarnings(morpher__run_context(morph_test__context(
            climate = f_cal,
            recipe = transform__recipe(daily_transform("epwshiftr")),
            reference_climate = h_cal,
            epw = base_epw
        )))
        expect_identical(nrow(res_cal$data), 8760L)
        expect_true(all(
            res_cal$data$dew_point_temperature <=
                res_cal$data$dry_bulb_temperature + 1e-6
        ))
    }

    # 2. climate_aggregate() affects both temperature and non-temperature variables,
    #    with role-scoped historical fallback for future-year explicit weights.
    h_agg <- daily_morph_test__climate(2015:2017)
    f_agg <- daily_morph_test__climate(
        2050:2054,
        year_offsets = c(0, 0.2, 0.4, 0.6, 8.0)
    )
    run_agg <- function(agg) {
        suppressWarnings(morpher__run_context(morph_test__context(
            climate = f_agg,
            recipe = transform__recipe(daily_transform(
                "epwshiftr",
                climate_aggregate = agg
            )),
            reference_climate = h_agg,
            epw = base_epw
        )))
    }
    r_mean <- run_agg(climate_aggregate("mean"))
    r_med <- run_agg(climate_aggregate("median"))
    r_wt <- run_agg(climate_aggregate(
        "weighted_mean",
        weights = c("2050" = 1, "2051" = 1, "2052" = 1, "2053" = 1, "2054" = 20)
    ))
    expect_true(
        mean(r_mean$data$dry_bulb_temperature) >
            mean(r_med$data$dry_bulb_temperature) + 0.5
    )
    expect_true(
        mean(r_wt$data$dry_bulb_temperature) >
            mean(r_mean$data$dry_bulb_temperature) + 2.0
    )
    expect_true(
        mean(r_wt$data$global_horizontal_radiation) >
            mean(r_mean$data$global_horizontal_radiation)
    )
    expect_true(mean(r_wt$data$wind_speed) > mean(r_mean$data$wind_speed))

    # 3. Edge cases: extreme cooling saturation, zero historical rsds/pr,
    #    missing baseline EPW precipitation (999) and sky cover clamping.
    #    strict = TRUE aborts on all-missing baseline pr and zero-ref pr;
    #    strict = FALSE preserves baseline sentinels and emits structured diagnostics.
    epw_miss_pr <- base_epw$clone()
    dt_miss <- data.table::copy(epw_miss_pr$data())
    data.table::set(
        dt_miss,
        j = "liquid_precip_depth",
        value = rep.int(999, nrow(dt_miss))
    )
    epw_miss_pr$set(dt_miss)

    h_zero <- daily_morph_test__climate(
        2015:2016,
        tas_c = 27.0,
        huss = 0.015,
        rsds = 0.0,
        clt = 50.0,
        pr_mm_day = 0.0
    )
    f_ext <- daily_morph_test__climate(
        2050:2051,
        tas_c = 7.0,
        huss = 0.025,
        rsds = 50.0,
        clt = 100.0,
        pr_mm_day = 5.0
    )
    expect_error(
        suppressWarnings(morpher__run_context(morpher__context(
            climate = f_ext,
            recipe = transform__recipe(daily_transform("epwshiftr")),
            reference_climate = h_zero,
            epw = epw_miss_pr,
            strict = TRUE
        ))),
        "liquid precipitation depth is missing for every hour"
    )
    expect_error(
        suppressWarnings(morpher__run_context(morpher__context(
            climate = f_ext,
            recipe = transform__recipe(daily_transform("epwshiftr")),
            reference_climate = h_zero,
            epw = base_epw,
            strict = TRUE
        ))),
        "Historical daily precipitation climatology is zero"
    )
    res_ext <- suppressWarnings(morpher__run_context(morpher__context(
        climate = f_ext,
        recipe = transform__recipe(daily_transform("epwshiftr")),
        reference_climate = h_zero,
        epw = epw_miss_pr,
        strict = FALSE
    )))
    w_ext <- res_ext$data
    expect_true(all(
        w_ext$relative_humidity >= 0 & w_ext$relative_humidity <= 100
    ))
    expect_true(all(
        w_ext$dew_point_temperature <= w_ext$dry_bulb_temperature + 1e-6
    ))
    expect_true(all(w_ext$total_sky_cover >= 0L & w_ext$total_sky_cover <= 10L))
    expect_true(all(w_ext$liquid_precip_depth == 999))
    expect_true(all(
        c(
            "daily_temperature_moisture_saturation_clipped",
            "daily_morph_rsds_zero_reference",
            "daily_morph_precip_zero_reference",
            "daily_morph_precip_baseline_missing"
        ) %in%
            res_ext$diagnostics$code
    ))

    # 4. Partial missing baseline wind_speed (999), sky IR (9999), sky cover (99),
    #    and pressure (999999) stay missing and never clamp into field maxima;
    #    extreme hurs shifts clamp to [0, 100].
    epw_part <- base_epw$clone()
    dt_part <- data.table::copy(epw_part$data())
    data.table::set(
        dt_part,
        i = 1:5,
        j = "wind_speed",
        value = rep.int(999, 5L)
    )
    data.table::set(
        dt_part,
        i = 6:10,
        j = "horizontal_infrared_radiation_intensity_from_sky",
        value = rep.int(9999, 5L)
    )
    data.table::set(
        dt_part,
        i = 11:15,
        j = "total_sky_cover",
        value = rep.int(99L, 5L)
    )
    data.table::set(
        dt_part,
        i = 11:15,
        j = "opaque_sky_cover",
        value = rep.int(99L, 5L)
    )
    data.table::set(
        dt_part,
        i = 16:20,
        j = "atmospheric_pressure",
        value = rep.int(999999, 5L)
    )
    epw_part$set(dt_part)
    h_part <- daily_morph_test__climate(
        2015:2016,
        hurs = 50.0,
        include_huss = FALSE
    )
    f_part <- daily_morph_test__climate(
        2050:2051,
        hurs = 95.0,
        include_huss = FALSE
    )
    res_part <- suppressWarnings(morpher__run_context(morph_test__context(
        climate = f_part,
        recipe = transform__recipe(daily_transform(
            "epwshiftr",
            humidity_source = "hurs"
        )),
        reference_climate = h_part,
        epw = epw_part
    )))
    expect_true(all(res_part$data$wind_speed[1:5] == 999))
    expect_true(all(
        res_part$data$horizontal_infrared_radiation_intensity_from_sky[6:10] ==
            9999
    ))
    expect_true(all(res_part$data$total_sky_cover[11:15] == 99L))
    expect_true(all(res_part$data$opaque_sky_cover[11:15] == 99L))
    expect_true(all(res_part$data$atmospheric_pressure[16:20] == 999999))
    expect_true(all(
        res_part$data$relative_humidity >= 0 &
            res_part$data$relative_humidity <= 100
    ))
    expect_true("daily_morph_rh_clipped" %in% res_part$diagnostics$code)
})

test_that("full-variable daily morphing enforces dew-point floor, radiative bounds, and input guards", {
    base_epw <- epw_file_read(system.file(
        "extdata",
        "examples",
        "SGP_Singapore.486980_IWEC.epw",
        package = "epwshiftr",
        mustWork = TRUE
    ))

    # 1. Extreme drying under huss: specific humidity driven negative clips at 0
    #    and dew point is bounded to [-70, 70] (never turning into missing 99.9).
    h_dry <- daily_morph_test__climate(2015:2016, huss = 0.030, hurs = 95.0)
    f_dry <- daily_morph_test__climate(2050:2051, huss = 0.0001, hurs = 0.0)
    res_dry_huss <- suppressWarnings(morpher__run_context(morph_test__context(
        climate = f_dry,
        recipe = transform__recipe(daily_transform(
            "epwshiftr",
            humidity_source = "huss"
        )),
        reference_climate = h_dry,
        epw = base_epw
    )))
    wd_huss <- res_dry_huss$data
    expect_true(all(
        wd_huss$dew_point_temperature >= -70 &
            wd_huss$dew_point_temperature <= 70
    ))
    expect_true(all(
        wd_huss$dew_point_temperature <= wd_huss$dry_bulb_temperature + 1e-6
    ))
    expect_false(any(wd_huss$dew_point_temperature == 99.9))
    expect_true(all(
        c(
            "daily_morph_moisture_zero_clipped",
            "daily_morph_dew_point_clipped"
        ) %in%
            res_dry_huss$diagnostics$code
    ))

    # 2. Extreme drying under hurs: RH clamped to 0% still yields valid bounded Tdp.
    res_dry_hurs <- suppressWarnings(morpher__run_context(morph_test__context(
        climate = f_dry,
        recipe = transform__recipe(daily_transform(
            "epwshiftr",
            humidity_source = "hurs"
        )),
        reference_climate = h_dry,
        epw = base_epw
    )))
    wd_hurs <- res_dry_hurs$data
    expect_true(all(
        wd_hurs$relative_humidity >= 0 & wd_hurs$relative_humidity <= 100
    ))
    expect_true(all(
        wd_hurs$dew_point_temperature >= -70 &
            wd_hurs$dew_point_temperature <= 70
    ))
    expect_true(all(
        wd_hurs$dew_point_temperature <= wd_hurs$dry_bulb_temperature + 1e-6
    ))
    expect_false(any(wd_hurs$dew_point_temperature == 99.9))
    expect_true(all(
        c(
            "daily_morph_rh_clipped",
            "daily_morph_dew_point_clipped"
        ) %in%
            res_dry_hurs$diagnostics$code
    ))

    # 3. Radiative closure edge cases:
    #    - Non-zero nighttime baseline GHI is zeroed (zero_night = TRUE)
    #    - Huge rsds scale is capped by epwshiftr.morph.threshold_alpha (daily_morph_scale_capped)
    #      and output GHI never exceeds extraterrestrial_horizontal_radiation (cap_etr = TRUE)
    #    - Partial missing baseline GHI (9999) stays 9999 across GHI/DHI/DNI
    epw_rad <- base_epw$clone()
    dt_rad <- data.table::copy(epw_rad$data())
    # Hour 1 (01:00 local) is nighttime in Singapore; inject spurious GHI.
    data.table::set(
        dt_rad,
        i = 1L,
        j = "global_horizontal_radiation",
        value = 50
    )
    # Hour 12 (noon local) is daytime; inject missing sentinel 9999.
    data.table::set(
        dt_rad,
        i = 12L,
        j = "global_horizontal_radiation",
        value = 9999
    )
    epw_rad$set(dt_rad)

    h_rad <- daily_morph_test__climate(2015:2016, rsds = 100.0)
    f_rad <- daily_morph_test__climate(2050:2051, rsds = 600.0)
    res_rad <- suppressWarnings(morpher__run_context(morph_test__context(
        climate = f_rad,
        recipe = transform__recipe(daily_transform("epwshiftr")),
        reference_climate = h_rad,
        epw = epw_rad
    )))
    w_rad <- res_rad$data
    expect_identical(w_rad$global_horizontal_radiation[[1L]], 0)
    expect_identical(w_rad$diffuse_horizontal_radiation[[1L]], 0)
    expect_identical(w_rad$direct_normal_radiation[[1L]], 0)
    expect_identical(w_rad$global_horizontal_radiation[[12L]], 9999)
    expect_identical(w_rad$diffuse_horizontal_radiation[[12L]], 9999)
    expect_identical(w_rad$direct_normal_radiation[[12L]], 9999)
    valid_rad <- w_rad$global_horizontal_radiation != 9999
    expect_true(all(
        w_rad$global_horizontal_radiation[valid_rad] <=
            w_rad$extraterrestrial_horizontal_radiation[valid_rad] + 1
    ))
    expect_true("daily_morph_scale_capped" %in% res_rad$diagnostics$code)

    # 4. Non-finite climatology is rejected explicitly.
    f_nan <- daily_morph_test__climate(2050:2051)
    idx_rsds <- which(f_nan$variable_id == "rsds")
    data.table::set(f_nan, i = idx_rsds, j = "value", value = NA_real_)
    expect_error(
        suppressWarnings(morpher__run_context(morph_test__context(
            climate = f_nan,
            recipe = transform__recipe(daily_transform("epwshiftr")),
            reference_climate = h_rad,
            epw = base_epw
        ))),
        "missing or non-finite|missing required"
    )

    # 5. BTWS rejects datasets missing tasmin/tasmax.
    h_no_ext <- daily_morph_test__climate(2015:2016, include_extrema = FALSE)
    f_no_ext <- daily_morph_test__climate(2050:2051, include_extrema = FALSE)
    expect_error(
        suppressWarnings(morpher__run_context(morph_test__context(
            climate = f_no_ext,
            recipe = transform__recipe(daily_transform(
                "epwshiftr",
                reconstruction = "btws"
            )),
            reference_climate = h_no_ext,
            epw = base_epw
        ))),
        "tasmin|tasmax|missing"
    )
})

test_that("full-variable daily morphing runs end-to-end through EpwMorpher$workflow() with huss+ps and hurs+psl under strict = TRUE", {
    skip_on_cran()

    build_store_plan <- function(vars, label) {
        tmp_dir <- tempfile(paste0("daily-morph-e2e-", label, "-"))
        dir.create(tmp_dir, recursive = TRUE)
        ncs <- vapply(
            vars,
            function(v) {
                p <- file.path(
                    tmp_dir,
                    local_cmip6_nc_file(2061L, variable_id = v)
                )
                write_local_cmip6_netcdf_fixture(p, 2061L, variable_id = v)
                p
            },
            character(1L)
        )
        store <- EsgStore$new(file.path(tmp_dir, "store"))
        docs <- data.table::rbindlist(
            lapply(seq_along(vars), function(i) {
                esgf_test__file_docs(
                    basename(ncs[[i]]),
                    opendap_url = ncs[[i]],
                    download_url = ncs[[i]],
                    variable_id = vars[[i]],
                    datetime_start = "2061-01-01T00:00:00Z",
                    datetime_end = "2061-12-31T23:59:59Z"
                )
            }),
            use.names = TRUE,
            fill = TRUE
        )
        query_id <- store$add_files(esgf_test__file_result(docs))
        extraction <- store$plan_region(
            query_id = query_id,
            lon = 103.98,
            lat = 1.37,
            time = c("2061-01-01T00:00:00Z", "2061-12-31T23:59:59Z"),
            site_id = "SIN",
            variable_id = vars
        )
        expect_true(all(
            store$extract(plan_id = extraction$plan_id)$status == "done"
        ))
        list(store = store, plan_id = extraction$plan_id, tmp_dir = tmp_dir)
    }

    # Case A: huss + ps (WITHOUT hurs or psl) must pass strict = TRUE preflight
    # and complete workflow + EPW write + resume + distinct morph_id across options.
    vars_huss_ps <- c(
        "tas",
        "huss",
        "ps",
        "rlds",
        "rsds",
        "sfcWind",
        "clt",
        "pr"
    )
    env_a <- build_store_plan(vars_huss_ps, "huss-ps")
    on.exit(
        {
            env_a$store$close()
            unlink(env_a$tmp_dir, recursive = TRUE)
        },
        add = TRUE
    )

    morpher_a <- epw_morpher(
        env_a$store,
        epw = get_cache_epw(),
        site_id = "SIN",
        transform = daily_transform("epwshiftr")
    )
    periods <- epw_morph_periods(`2060s` = 2061L)
    wf_a <- suppressWarnings(morpher_a$workflow(
        plan_id = env_a$plan_id,
        periods = periods,
        reference_plan_id = env_a$plan_id,
        reference_periods = periods,
        strict = TRUE,
        dir = "outputs/daily-full-a",
        separate = FALSE,
        overwrite = TRUE
    ))
    epw_out_a <- store_abs_path(wf_a$outputs$path, root = env_a$store$path)
    expect_true(file.exists(epw_out_a))
    resumed_a <- morpher_a$run(
        wf_a$plan$morph_id,
        overwrite = FALSE,
        resume = TRUE
    )
    expect_identical(resumed_a$result_id, wf_a$results$result_id)

    # Distinct option (precipitation = "off") must produce a distinct morph_id.
    morpher_a2 <- epw_morpher(
        env_a$store,
        epw = get_cache_epw(),
        site_id = "SIN",
        transform = daily_transform("epwshiftr", precipitation = "off")
    )
    wf_a2 <- suppressWarnings(morpher_a2$workflow(
        plan_id = env_a$plan_id,
        periods = periods,
        reference_plan_id = env_a$plan_id,
        reference_periods = periods,
        strict = TRUE,
        dir = NULL,
        overwrite = TRUE
    ))
    expect_false(identical(wf_a2$plan$morph_id, wf_a$plan$morph_id))

    # Case B: hurs + psl (WITHOUT huss or ps) must also pass strict = TRUE.
    vars_hurs_psl <- c(
        "tas",
        "hurs",
        "psl",
        "rlds",
        "rsds",
        "sfcWind",
        "clt",
        "pr"
    )
    env_b <- build_store_plan(vars_hurs_psl, "hurs-psl")
    on.exit(
        {
            env_b$store$close()
            unlink(env_b$tmp_dir, recursive = TRUE)
        },
        add = TRUE
    )
    morpher_b <- epw_morpher(
        env_b$store,
        epw = get_cache_epw(),
        site_id = "SIN",
        transform = daily_transform("epwshiftr")
    )
    wf_b <- suppressWarnings(morpher_b$workflow(
        plan_id = env_b$plan_id,
        periods = periods,
        reference_plan_id = env_b$plan_id,
        reference_periods = periods,
        strict = TRUE,
        dir = "outputs/daily-full-b",
        separate = FALSE,
        overwrite = TRUE
    ))
    weather_b <- read_test_parquet(
        store_abs_path(wf_b$results$output_path, root = env_b$store$path)
    )
    expect_identical(nrow(weather_b), 8760L)
    expect_true(all(weather_b$daily_morph_humidity_source == "hurs"))
    expect_true(file.exists(store_abs_path(
        wf_b$outputs$path,
        root = env_b$store$path
    )))
})

# vim: fdm=marker :
