# Synthetic multi-year EPW fixture builder for TMY/TMY3 aggregation tests.
# epw_agg_test__write_year_epw {{{
epw_agg_test__write_year_epw <- function(
    path,
    year,
    city = "TestCity",
    latitude = 35.0,
    longitude = 120.0,
    timezone = 8.0,
    elevation = 50.0,
    leap = FALSE,
    temp_month_offset = rep(0, 12L),
    rh_month_offset = rep(0, 12L),
    ghi_month_scale = rep(1, 12L),
    wind_month_offset = rep(0, 12L),
    pressure_month_offset = rep(0, 12L),
    missing_dni = FALSE,
    daily_temp_pattern = NULL,
    boundary_na_rows = integer()
) {
    month_days <- c(
        31L,
        if (isTRUE(leap)) 29L else 28L,
        31L,
        30L,
        31L,
        30L,
        31L,
        31L,
        30L,
        31L,
        30L,
        31L
    )
    n_days <- sum(month_days)
    n_hours <- n_days * 24L

    month_vec <- rep.int(seq_len(12L), times = month_days * 24L)
    day_list <- vector("list", 12L)
    for (m in seq_len(12L)) {
        day_list[[m]] <- rep(seq_len(month_days[[m]]), each = 24L)
    }
    day_vec <- unlist(day_list, use.names = FALSE)
    hour_vec <- rep.int(seq_len(24L), times = n_days)
    doy_vec <- rep(seq_len(n_days), each = 24L)

    # Seasonal + diurnal baseline patterns
    seasonal <- 15 - 10 * cos(2 * pi * (doy_vec - 15) / n_days)
    diurnal <- -4 * cos(2 * pi * (hour_vec - 3) / 24)
    day_wave <- 2 * sin(2 * pi * day_vec / 7)

    tdb <- seasonal + diurnal + day_wave + temp_month_offset[month_vec]
    if (!is.null(daily_temp_pattern)) {
        for (m_str in names(daily_temp_pattern)) {
            m_int <- as.integer(m_str)
            pat <- daily_temp_pattern[[m_str]]
            idx <- which(month_vec == m_int)
            d_in_m <- day_vec[idx]
            tdb[idx] <- seasonal[idx] +
                diurnal[idx] +
                pat[d_in_m] +
                temp_month_offset[[m_int]]
        }
    }

    rh <- pmin(
        95,
        pmax(
            15,
            60 +
                10 * cos(2 * pi * (hour_vec - 3) / 24) +
                rh_month_offset[month_vec]
        )
    )
    tdp <- epwphys__dew_point_from_rh(tdb, rh / 100)
    tdp <- pmin(tdp, tdb)
    rh <- 100 * exp(epwphys__psychro_ln_pws(tdp) - epwphys__psychro_ln_pws(tdb))
    rh <- pmin(100, pmax(0, rh))

    pres <- 101325 +
        200 * sin(2 * pi * doy_vec / n_days) +
        pressure_month_offset[month_vec]

    # Solar radiation strictly 0 at night (hours 1..6 and 19..24).
    solar_angle <- data.table::fifelse(
        hour_vec >= 7L & hour_vec <= 18L,
        sin(pi * (hour_vec - 6) / 12),
        0
    )
    ghi_base <- (450 + 250 * sin(pi * doy_vec / n_days)) *
        (0.85 + 0.15 * cos(2 * pi * day_vec / 5))
    ghi <- pmax(
        0,
        round(ghi_base * solar_angle * ghi_month_scale[month_vec], 1)
    )
    dhi <- round(ghi * 0.3, 1)
    dni <- if (isTRUE(missing_dni)) {
        rep.int(9999, n_hours)
    } else {
        data.table::fifelse(
            solar_angle > 0,
            round((ghi - dhi) / pmax(solar_angle, 0.2), 1),
            0
        )
    }

    wind <- pmax(
        0.5,
        3.5 +
            1.0 * sin(2 * pi * day_vec / 6) +
            0.5 * cos(2 * pi * hour_vec / 24) +
            wind_month_offset[month_vec]
    )

    if (length(boundary_na_rows)) {
        tdb[boundary_na_rows] <- 99.9
        tdp[boundary_na_rows] <- 99.9
        rh[boundary_na_rows] <- 999
    }

    weather <- data.table::data.table(
        year = rep.int(as.integer(year), n_hours),
        month = as.integer(month_vec),
        day = as.integer(day_vec),
        hour = as.integer(hour_vec),
        minute = rep.int(60L, n_hours),
        data_source = rep.int("?9", n_hours),
        dry_bulb_temperature = round(tdb, 2),
        dew_point_temperature = round(tdp, 2),
        relative_humidity = round(rh, 2),
        atmospheric_pressure = round(pres, 1),
        extraterrestrial_horizontal_radiation = rep.int(9999, n_hours),
        extraterrestrial_direct_normal_radiation = rep.int(9999, n_hours),
        horizontal_infrared_radiation_intensity_from_sky = rep.int(
            300,
            n_hours
        ),
        global_horizontal_radiation = ghi,
        direct_normal_radiation = dni,
        diffuse_horizontal_radiation = dhi,
        global_horizontal_illuminance = rep.int(999999, n_hours),
        direct_normal_illuminance = rep.int(999999, n_hours),
        diffuse_horizontal_illuminance = rep.int(999999, n_hours),
        zenith_luminance = rep.int(9999, n_hours),
        wind_direction = rep.int(180, n_hours),
        wind_speed = round(wind, 2),
        total_sky_cover = rep.int(5L, n_hours),
        opaque_sky_cover = rep.int(3L, n_hours),
        visibility = rep.int(9999, n_hours),
        ceiling_height = rep.int(99999, n_hours),
        present_weather_observation = rep.int(9L, n_hours),
        present_weather_codes = rep.int("999999999", n_hours),
        precipitable_water = rep.int(999, n_hours),
        aerosol_optical_depth = rep.int(0.999, n_hours),
        snow_depth = rep.int(999, n_hours),
        days_since_last_snow = rep.int(99L, n_hours),
        albedo = rep.int(999, n_hours),
        liquid_precip_depth = rep.int(999, n_hours),
        liquid_precip_rate = rep.int(99, n_hours)
    )

    headers <- c(
        sprintf(
            "LOCATION,%s,State,Country,SYNTH,0,%.2f,%.2f,%.1f,%.1f",
            city,
            latitude,
            longitude,
            timezone,
            elevation
        ),
        "DESIGN CONDITIONS,0",
        "TYPICAL/EXTREME PERIODS,0",
        "GROUND TEMPERATURES,0",
        sprintf(
            "HOLIDAYS/DAYLIGHT SAVINGS,%s,0,0,0",
            if (isTRUE(leap)) "Yes" else "No"
        ),
        "COMMENTS 1,Synthetic annual EPW fixture",
        "COMMENTS 2,Baseline fixture",
        "DATA PERIODS,1,1,Data,Sunday,1/1,12/31"
    )

    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    writeLines(headers, path, useBytes = TRUE)
    data.table::fwrite(
        weather,
        path,
        append = TRUE,
        col.names = FALSE,
        quote = FALSE,
        na = ""
    )
    normalizePath(path, winslash = "/", mustWork = TRUE)
}
# }}}

test_that("epw_aggregate validates specs, normalizes weights, and prints cleanly", {
    spec_tmy <- epw_aggregate("tmy")
    expect_true(S7::S7_inherits(spec_tmy, EpwAggregateSpec))
    expect_identical(spec_tmy@method, "tmy")
    expect_identical(spec_tmy@boundary_smoothing_hours, 6L)
    expect_equal(
        spec_tmy@weights,
        c(
            dry_bulb_temperature = 1 / 3,
            relative_humidity = 1 / 3,
            global_horizontal_radiation = 1 / 3
        )
    )
    expect_equal(sum(spec_tmy@weights), 1)

    spec_tmy3 <- epw_aggregate("tmy3", boundary_smoothing_hours = 0L)
    expect_identical(spec_tmy3@method, "tmy3")
    expect_identical(spec_tmy3@boundary_smoothing_hours, 0L)
    expect_length(spec_tmy3@weights, 10L)
    expect_equal(sum(spec_tmy3@weights), 1)
    expect_equal(
        spec_tmy3@weights[["global_horizontal_radiation"]],
        5 / 20
    )
    expect_equal(spec_tmy3@weights[["direct_normal_radiation"]], 5 / 20)

    # Custom unnormalized weights are normalized to sum to 1.
    spec_custom <- epw_aggregate(
        "tmy",
        weights = c(dry_bulb_temperature = 3, global_horizontal_radiation = 1),
        boundary_smoothing_hours = 12L,
        custom_tag = "phase3"
    )
    expect_equal(
        spec_custom@weights,
        c(dry_bulb_temperature = 0.75, global_horizontal_radiation = 0.25)
    )
    expect_identical(spec_custom@boundary_smoothing_hours, 12L)
    expect_identical(spec_custom@options$custom_tag, "phase3")

    # print() renders cleanly and returns spec invisibly.
    out_lines <- capture.output(ret <- print(spec_tmy), type = "message")
    expect_identical(ret, spec_tmy)
    expect_true(any(grepl("EPW Aggregation Spec", out_lines, fixed = TRUE)))
    expect_true(any(grepl("ISO 15927-4", out_lines, fixed = TRUE)))

    out_lines3 <- capture.output(print(spec_tmy3), type = "message")
    expect_true(any(grepl("disabled", out_lines3, fixed = TRUE)))

    # Validation errors
    expect_error(epw_aggregate("unknown"))
    expect_error(epw_aggregate("tmy", boundary_smoothing_hours = -1L))
    expect_error(epw_aggregate("tmy", boundary_smoothing_hours = 25L))
    expect_error(epw_aggregate("tmy", boundary_smoothing_hours = 2.5))
    expect_error(epw_aggregate("tmy", weights = c(0.5, 0.5)))
    expect_error(epw_aggregate("tmy", weights = c(dry_bulb_temperature = -1)))
    expect_error(epw_aggregate("tmy", weights = c(dry_bulb_temperature = 0)))
    expect_error(epw_aggregate("tmy", weights = c(bogus_field = 1)))
    expect_error(epw_aggregate("tmy", 123))
})

test_that("epw_agg__fs_stat matches analytical Finkelstein-Schafer values", {
    # Identical columns -> FS == 0 everywhere.
    m_same <- matrix(rep(1:10, 3L), nrow = 10L, ncol = 3L)
    expect_equal(epw_agg__fs_stat(m_same), c(0, 0, 0))

    # 3 distinct shifted years: middle year matches long-term median best.
    m_shift <- cbind(1:10 - 10, 1:10, 1:10 + 10)
    fs <- epw_agg__fs_stat(m_shift)
    expect_lt(fs[[2L]], fs[[1L]])
    expect_lt(fs[[2L]], fs[[3L]])

    # Exact verification against symmetric mid-CDF on a non-trivial matrix,
    # including negation symmetry on constant/tied columns.
    m_const <- rbind(
        c(10, 20, 30, 40, 50),
        c(10, 20, 30, 40, 50),
        c(10, 20, 30, 40, 50)
    )
    fs_const <- epw_agg__fs_stat(m_const)
    expect_equal(fs_const[[1L]], fs_const[[5L]], tolerance = 1e-12)
    expect_equal(fs_const[[2L]], fs_const[[4L]], tolerance = 1e-12)
    expect_equal(fs_const[[3L]], 0, tolerance = 1e-12)

    m_test <- cbind(
        c(1, 3, 5, 7, 9),
        c(2, 4, 6, 8, 10),
        c(2, 5, 6, 7, 9)
    )
    long_all <- as.numeric(m_test)
    mid_cdf <- function(x, ref) {
        vapply(
            x,
            function(v) 0.5 * (mean(ref < v) + mean(ref <= v)),
            numeric(1L)
        )
    }
    expected <- vapply(
        seq_len(3L),
        function(j) {
            col <- m_test[, j]
            mean(abs(mid_cdf(col, col) - mid_cdf(col, long_all)))
        },
        numeric(1L)
    )
    expect_equal(epw_agg__fs_stat(m_test), expected, tolerance = 1e-12)
    expect_equal(
        epw_agg__fs_stat(-m_test),
        epw_agg__fs_stat(m_test),
        tolerance = 1e-12
    )
})

test_that("ISO 15927-4 tmy selects analytically expected years and applies wind tie-breaker", {
    tmp <- withr::local_tempdir("epw-agg-tmy-")
    years <- 2011:2020
    # Symmetric primary offsets around 0: 2015 (-0.1), 2016 (0.0), 2017 (+0.1)
    # are strictly the top-3 by FS in every month (10-year symmetric spread).
    t_offsets <- c(-6, -4.5, -3, -1.5, -0.1, 0.0, 0.1, 1.5, 3, 6)
    rh_offsets <- c(-18, -14, -10, -5, -0.2, 0.0, 0.2, 5, 10, 18)
    ghi_scales <- c(0.60, 0.70, 0.80, 0.90, 0.99, 1.00, 1.01, 1.10, 1.20, 1.40)

    # Engineer wind-speed tie-breaker among top-3 (2015, 2016, 2017):
    # - In Month 1: 2016 has extreme wind (+8 m/s), 2015 has (+4 m/s),
    #   while 2017 (+1.2 m/s) sits closest to the ensemble mean (+1.32 m/s) -> MUST pick 2017!
    # - In Month 7: 2015 (+5 m/s), 2017 (-2 m/s), and 2011 (-3 m/s) sum to 0,
    #   so ensemble mean wind offset is 0.0 m/s, matching 2016 (0.0 m/s) -> MUST pick 2016!
    paths <- character(length(years))
    for (i in seq_along(years)) {
        w_off <- rep(0, 12L)
        if (years[[i]] == 2015L) {
            w_off[[1L]] <- 4.0
            w_off[[7L]] <- 5.0
        } else if (years[[i]] == 2016L) {
            w_off[[1L]] <- 8.0
            w_off[[7L]] <- 0.0
        } else if (years[[i]] == 2017L) {
            w_off[[1L]] <- 1.2
            w_off[[7L]] <- -2.0
        } else if (years[[i]] == 2011L) {
            w_off[[7L]] <- -3.0
        }
        paths[[i]] <- epw_agg_test__write_year_epw(
            path = file.path(tmp, "in", sprintf("site_%d.epw", years[[i]])),
            year = years[[i]],
            city = "AlphaCity",
            temp_month_offset = rep(t_offsets[[i]], 12L),
            rh_month_offset = rep(rh_offsets[[i]], 12L),
            ghi_month_scale = rep(ghi_scales[[i]], 12L),
            wind_month_offset = w_off
        )
    }

    out_dir <- file.path(tmp, "out")
    expect_no_warning(
        res <- shift_epw_aggregate(
            paths,
            method = epw_aggregate("tmy"),
            dir = out_dir
        )
    )

    expect_s3_class(res, "data.table")
    expect_equal(nrow(res), 1L)
    expect_identical(res$site[[1L]], "AlphaCity")
    expect_identical(res$method[[1L]], "tmy")
    expect_identical(res$n_years[[1L]], 10L)
    expect_identical(res$status[[1L]], "complete")
    expect_false(res$reused[[1L]])
    expect_true(file.exists(res$epw[[1L]]))
    expect_true(file.exists(res$receipt[[1L]]))
    expect_false(grepl("\\\\", res$epw[[1L]]))
    expect_false(grepl("\\\\", res$receipt[[1L]]))

    sel_years <- res$selected_years[[1L]]
    expect_identical(unname(sel_years[["Jan"]]), 2017L)
    expect_identical(unname(sel_years[["Jul"]]), 2016L)

    sel_tbl <- res$selected_months[[1L]]
    expect_equal(nrow(sel_tbl), 12L)
    expect_true(all(
        c("month", "source_year", "ws_score", "tie_break_metric") %in%
            names(sel_tbl)
    ))

    # Receipt verification
    receipt <- jsonlite::read_json(res$receipt[[1L]], simplifyVector = TRUE)
    expect_true(is.list(receipt$site))
    expect_null(receipt$site_location)
    expect_identical(receipt$site$id, "AlphaCity")
    expect_identical(receipt$site$city, "AlphaCity")
    expect_equal(receipt$site$latitude, 35.0)
    expect_equal(receipt$site$longitude, 120.0)
    expect_equal(receipt$site$time_zone, 8.0)
    expect_equal(receipt$site$elevation, 50.0)
    expect_identical(receipt$method, "tmy")
    expect_identical(receipt$boundary_smoothing_hours, 6L)
    expect_identical(as.integer(receipt$input_years), years)
    expect_equal(nrow(receipt$input_files), 10L)
    expect_equal(nrow(receipt$selected_months), 12L)
    expect_identical(
        receipt$output_sha256,
        state__checksum_file(res$epw[[1L]], "sha256")
    )

    # Readback & updated EPW headers verification
    out_epw <- EpwFile$new(res$epw[[1L]])
    out_data <- out_epw$data()
    expect_equal(nrow(out_data), 8760L)
    expect_true(as.integer(out_epw$header("GROUND TEMPERATURES")[[1L]]) >= 1L)
    expect_identical(out_epw$header("TYPICAL/EXTREME PERIODS")[[1L]], "6")
    c2 <- paste(out_epw$header("COMMENTS 2"), collapse = ",")
    expect_true(grepl("method='tmy'", c2, fixed = TRUE))
    expect_true(grepl("2011-2020", c2, fixed = TRUE))
})

test_that("Sandia tmy3 screens out extreme persistence runs and handles missing DNI", {
    tmp <- withr::local_tempdir("epw-agg-tmy3-")
    years <- 2011:2020

    # Construct 31-day January anomaly multiset with identical daily distribution
    # (so 2015 and 2016 have nearly identical FS scores), while GHI scales are
    # identical among top-5 candidates so persistence screening acts purely on
    # dry-bulb persistence:
    # - 2015 sorts the values into long consecutive warm/cold runs -> rejected!
    # - 2016 uses well-mixed short 2-day runs -> selected!
    # - 2017 uses high-frequency alternating 1-day runs (most runs) -> rejected!
    base_vals <- seq(-5, 5, length.out = 31L)
    sorted_extreme <- base_vals
    typical_runs <- base_vals[c(
        16,
        25,
        26,
        15,
        6,
        5,
        17,
        27,
        28,
        14,
        4,
        3,
        18,
        29,
        30,
        13,
        2,
        1,
        19,
        31,
        24,
        12,
        7,
        8,
        20,
        23,
        22,
        11,
        9,
        10,
        21
    )]
    choppy_runs <- base_vals[c(
        31,
        1,
        30,
        2,
        29,
        3,
        28,
        4,
        27,
        5,
        26,
        6,
        25,
        7,
        24,
        8,
        23,
        9,
        22,
        10,
        21,
        11,
        20,
        12,
        19,
        13,
        18,
        14,
        17,
        15,
        16
    )]

    t_offsets <- c(-8, -5, -3, -0.6, 0.0, 0.05, 0.6, 3.0, 5.0, 8.0)
    ghi_scales <- c(0.6, 0.7, 0.8, 1.00, 1.00, 1.00, 1.00, 1.00, 1.3, 1.4)

    paths <- character(length(years))
    for (i in seq_along(years)) {
        pat <- if (years[[i]] == 2015L) {
            list("1" = sorted_extreme)
        } else if (years[[i]] == 2017L) {
            list("1" = choppy_runs)
        } else {
            list("1" = typical_runs)
        }
        paths[[i]] <- epw_agg_test__write_year_epw(
            path = file.path(tmp, "in", sprintf("tmy3_%d.epw", years[[i]])),
            year = years[[i]],
            city = "SandiaCity",
            temp_month_offset = rep(t_offsets[[i]], 12L),
            ghi_month_scale = rep(ghi_scales[[i]], 12L),
            daily_temp_pattern = pat,
            missing_dni = TRUE
        )
    }

    out_dir <- file.path(tmp, "out")
    res <- shift_epw_aggregate(
        paths,
        method = epw_aggregate("tmy3"),
        dir = out_dir
    )

    sel_years <- res$selected_years[[1L]]
    # 2015 had lower WS than 2016, but its 14-day consecutive run must be
    # rejected by Wilcox & Marion persistence screening in favor of 2016.
    expect_false(identical(unname(sel_years[["Jan"]]), 2015L))
    expect_identical(unname(sel_years[["Jan"]]), 2016L)

    # Missing DNI must renormalize remaining weights cleanly and record diagnostic.
    receipt <- jsonlite::read_json(res$receipt[[1L]], simplifyVector = TRUE)
    expect_false("direct_normal_radiation" %in% names(receipt$weights))
    expect_equal(sum(unlist(receipt$weights)), 1, tolerance = 1e-8)
    expect_equal(
        receipt$weights$global_horizontal_radiation,
        1 / 3,
        tolerance = 1e-8
    )
    diag_codes <- if (is.data.frame(receipt$diagnostics)) {
        receipt$diagnostics$code
    } else {
        vapply(receipt$diagnostics, `[[`, character(1L), "code")
    }
    expect_true("missing_index_reweighted" %in% diag_codes)
})

test_that("month-boundary smoothing removes jumps, preserves night solar=0, and enforces physics", {
    tmp <- withr::local_tempdir("epw-agg-smooth-")
    # 3 years engineered so:
    # - Month 1 picks 2012 (cold: -10 C offset)
    # - Month 2 picks 2013 (warm: +12 C offset)
    # - Month 12 picks 2013 (warm: +12 C offset)
    # Creating sharp ~22 C discontinuities at BOTH Jan 31 -> Feb 1 (744 -> 745)
    # and Dec 31 -> Jan 1 wrap (8760 -> 1).
    # Year 2012 has a missing sentinel at hour 1416 (Feb 28 end) to test
    # missing-sentinel preservation at boundaries.
    m_off_2011 <- c(-30, -30, rep(-20, 9L), -30)
    m_off_2012 <- c(-10, +35, rep(0, 9L), +35)
    m_off_2013 <- c(+25, +12, rep(+20, 9L), +12)

    p1 <- epw_agg_test__write_year_epw(
        file.path(tmp, "in", "y2011.epw"),
        2011L,
        city = "SmoothCity",
        temp_month_offset = m_off_2011,
        pressure_month_offset = rep(-1500, 12L),
        wind_month_offset = rep(0, 12L)
    )
    p2 <- epw_agg_test__write_year_epw(
        file.path(tmp, "in", "y2012.epw"),
        2012L,
        city = "SmoothCity",
        temp_month_offset = m_off_2012,
        pressure_month_offset = rep(-500, 12L),
        wind_month_offset = rep(0, 12L),
        boundary_na_rows = 2160L # Mar 31 hour 24 missing
    )
    p3 <- epw_agg_test__write_year_epw(
        file.path(tmp, "in", "y2013.epw"),
        2013L,
        city = "SmoothCity",
        temp_month_offset = m_off_2013,
        pressure_month_offset = rep(+1500, 12L),
        wind_month_offset = rep(0, 12L)
    )
    paths <- c(p1, p2, p3)

    res_raw <- suppressWarnings(shift_epw_aggregate(
        paths,
        method = epw_aggregate("tmy", boundary_smoothing_hours = 0L),
        dir = file.path(tmp, "out_raw")
    ))
    res_smooth <- suppressWarnings(shift_epw_aggregate(
        paths,
        method = epw_aggregate("tmy", boundary_smoothing_hours = 6L),
        dir = file.path(tmp, "out_smooth")
    ))

    # Confirm different years were indeed selected for Jan vs Feb and Dec vs Jan.
    sy <- res_raw$selected_years[[1L]]
    expect_identical(unname(sy[["Jan"]]), 2012L)
    expect_identical(unname(sy[["Feb"]]), 2013L)
    expect_identical(unname(sy[["Dec"]]), 2013L)

    d_raw <- EpwFile$new(res_raw$epw[[1L]])$data()
    d_sm <- EpwFile$new(res_smooth$epw[[1L]])$data()

    # Jump across Jan 31 -> Feb 1 (744 -> 745) drastically reduced by smoothing.
    jump_raw_jan_feb <- abs(
        d_raw$dry_bulb_temperature[[745L]] - d_raw$dry_bulb_temperature[[744L]]
    )
    jump_sm_jan_feb <- abs(
        d_sm$dry_bulb_temperature[[745L]] - d_sm$dry_bulb_temperature[[744L]]
    )
    expect_gt(jump_raw_jan_feb, 15)
    expect_lt(jump_sm_jan_feb, jump_raw_jan_feb * 0.25)

    # Jump across Dec 31 -> Jan 1 wrap (8760 -> 1) drastically reduced too.
    jump_raw_dec_jan <- abs(
        d_raw$dry_bulb_temperature[[1L]] - d_raw$dry_bulb_temperature[[8760L]]
    )
    jump_sm_dec_jan <- abs(
        d_sm$dry_bulb_temperature[[1L]] - d_sm$dry_bulb_temperature[[8760L]]
    )
    expect_gt(jump_raw_dec_jan, 15)
    expect_lt(jump_sm_dec_jan, jump_raw_dec_jan * 0.25)

    # Nighttime radiation strictly stays 0 (hours 1..6 and 19..24).
    night_rows <- d_sm$hour <= 6L | d_sm$hour >= 19L
    expect_true(all(d_sm$global_horizontal_radiation[night_rows] == 0))
    expect_true(all(d_sm$diffuse_horizontal_radiation[night_rows] == 0))
    expect_true(all(d_sm$direct_normal_radiation[night_rows] == 0))

    # Physical closure across all finite hours: Tdp <= Tdb, 0 <= RH <= 100.
    calc_sm <- epw_file__calculation_weather(d_sm)
    finite_both <- is.finite(calc_sm$dry_bulb_temperature) &
        is.finite(calc_sm$dew_point_temperature)
    expect_true(all(
        calc_sm$dew_point_temperature[finite_both] <=
            calc_sm$dry_bulb_temperature[finite_both] + 1e-9
    ))
    finite_rh <- is.finite(calc_sm$relative_humidity)
    expect_true(all(
        calc_sm$relative_humidity[finite_rh] >= 0 &
            calc_sm$relative_humidity[finite_rh] <= 100
    ))

    # On smoothed boundary hours, RH matches ASHRAE saturation formula.
    sm_idx <- c(739:750, 8755:8760, 1:6)
    expected_rh <- 100 *
        exp(
            epwphys__psychro_ln_pws(calc_sm$dew_point_temperature[sm_idx]) -
                epwphys__psychro_ln_pws(calc_sm$dry_bulb_temperature[sm_idx])
        )
    expect_equal(
        calc_sm$relative_humidity[sm_idx],
        pmin(100, pmax(0, expected_rh)),
        tolerance = 1e-4
    )

    # Missing sentinel at row 2160 was NOT interpolated across and stays 99.9.
    expect_identical(d_sm$dry_bulb_temperature[[2160L]], 99.9)
    expect_identical(d_sm$dew_point_temperature[[2160L]], 99.9)
    expect_identical(d_sm$relative_humidity[[2160L]], 999)
})

test_that("multi-city inputs, leap normalization, ShiftOutputs, caching, and errors work", {
    tmp <- withr::local_tempdir("epw-agg-multi-")

    # City A includes a leap-year 8784-row EPW (2016).
    city_a <- c(
        epw_agg_test__write_year_epw(
            file.path(tmp, "a", "a_2015.epw"),
            2015L,
            city = "CityA",
            temp_month_offset = rep(-2, 12L)
        ),
        epw_agg_test__write_year_epw(
            file.path(tmp, "a", "a_2016.epw"),
            2016L,
            city = "CityA",
            leap = TRUE,
            temp_month_offset = rep(0, 12L)
        ),
        epw_agg_test__write_year_epw(
            file.path(tmp, "a", "a_2017.epw"),
            2017L,
            city = "CityA",
            temp_month_offset = rep(2, 12L)
        )
    )
    city_b <- c(
        epw_agg_test__write_year_epw(
            file.path(tmp, "b", "b_2015.epw"),
            2015L,
            city = "CityB",
            temp_month_offset = rep(-1, 12L)
        ),
        epw_agg_test__write_year_epw(
            file.path(tmp, "b", "b_2016.epw"),
            2016L,
            city = "CityB",
            temp_month_offset = rep(0, 12L)
        ),
        epw_agg_test__write_year_epw(
            file.path(tmp, "b", "b_2017.epw"),
            2017L,
            city = "CityB",
            temp_month_offset = rep(1, 12L)
        )
    )

    # 1) < 2 years aborts clearly.
    expect_error(
        shift_epw_aggregate(city_a[[1L]], dir = file.path(tmp, "err_one")),
        "at least 2 unique years"
    )

    # 2) Duplicate calendar years aborts clearly.
    dup_path <- file.path(tmp, "a", "a_2015_copy.epw")
    file.copy(city_a[[1L]], dup_path)
    expect_error(
        shift_epw_aggregate(
            c(city_a[[1L]], dup_path),
            dir = file.path(tmp, "err_dup")
        ),
        "Duplicate calendar year"
    )

    # 3) Single-site < 10 years emits warning; named list multi-city input with leap normalization.
    expect_warning(
        shift_epw_aggregate(
            city_a,
            method = epw_aggregate("tmy"),
            dir = file.path(tmp, "out_warn"),
            sites = "alpha_only"
        ),
        "at least 10 years are recommended"
    )

    out_list_dir <- file.path(tmp, "out_list")
    res_list <- suppressWarnings(shift_epw_aggregate(
        list(alpha = city_a, beta = city_b),
        method = epw_aggregate("tmy"),
        dir = out_list_dir
    ))
    expect_equal(nrow(res_list), 2L)
    expect_identical(res_list$site, c("alpha", "beta"))
    expect_identical(res_list$reused, c(FALSE, FALSE))

    # Leap-year input was normalized to 8760 hours and marked non-leap in header.
    epw_a <- EpwFile$new(res_list$epw[[1L]])
    expect_equal(nrow(epw_a$data()), 8760L)
    expect_identical(epw_a$header("HOLIDAYS/DAYLIGHT SAVINGS")[[1L]], "No")
    rec_a <- jsonlite::read_json(res_list$receipt[[1L]], simplifyVector = TRUE)
    diag_codes_a <- if (is.data.frame(rec_a$diagnostics)) {
        rec_a$diagnostics$code
    } else {
        vapply(rec_a$diagnostics, `[[`, character(1L), "code")
    }
    expect_true("few_input_years" %in% diag_codes_a)
    expect_true("leap_days_dropped" %in% diag_codes_a)

    # 4) resume = TRUE reuses cached outputs without rewriting.
    mtime_before <- file.info(res_list$epw[[1L]])$mtime
    res_reused <- shift_epw_aggregate(
        list(alpha = city_a, beta = city_b),
        method = epw_aggregate("tmy"),
        dir = out_list_dir,
        resume = TRUE,
        overwrite = FALSE
    )
    expect_identical(res_reused$reused, c(TRUE, TRUE))
    expect_identical(res_reused$selected_years, res_list$selected_years)
    expect_identical(file.info(res_reused$epw[[1L]])$mtime, mtime_before)

    # 5) resume = FALSE, overwrite = FALSE aborts when output exists.
    expect_error(
        shift_epw_aggregate(
            list(alpha = city_a),
            method = epw_aggregate("tmy"),
            dir = out_list_dir,
            resume = FALSE,
            overwrite = FALSE
        ),
        "already exists"
    )

    # 6) Spec change with resume = TRUE, overwrite = FALSE aborts cleanly.
    expect_error(
        shift_epw_aggregate(
            list(alpha = city_a),
            method = epw_aggregate("tmy", boundary_smoothing_hours = 0L),
            dir = out_list_dir,
            resume = TRUE,
            overwrite = FALSE
        ),
        "overwrite = TRUE"
    )

    # 7) overwrite = TRUE recomputes and updates output.
    res_over <- suppressWarnings(shift_epw_aggregate(
        list(alpha = city_a),
        method = epw_aggregate("tmy", boundary_smoothing_hours = 0L),
        dir = out_list_dir,
        overwrite = TRUE
    ))
    expect_false(res_over$reused[[1L]])
    rec_over <- jsonlite::read_json(
        res_over$receipt[[1L]],
        simplifyVector = TRUE
    )
    expect_identical(rec_over$boundary_smoothing_hours, 0L)

    # 8) shift_epw_reanalysis()-style data.table input (including failed row + sites filter).
    reanalysis_tbl <- data.table::data.table(
        site = c(rep("alpha", 4L), rep("beta", 3L)),
        year = c(2015L, 2016L, 2017L, 2018L, 2015L, 2016L, 2017L),
        status = c(
            "complete",
            "complete",
            "complete",
            "failed",
            "complete",
            "complete",
            "complete"
        ),
        epw = c(city_a, NA_character_, city_b)
    )
    res_dt <- suppressWarnings(shift_epw_aggregate(
        reanalysis_tbl,
        method = "tmy",
        dir = file.path(tmp, "out_dt"),
        sites = "beta"
    ))
    expect_equal(nrow(res_dt), 1L)
    expect_identical(res_dt$site[[1L]], "beta")
    expect_identical(res_dt$n_years[[1L]], 3L)

    # ShiftSites container works as a sites filter in shift_epw_aggregate().
    sites_filter <- shift_sites(
        shift_site("beta", lon = 103.8, lat = 1.35)
    )
    res_sites_filter <- suppressWarnings(shift_epw_aggregate(
        reanalysis_tbl,
        method = "tmy",
        dir = file.path(tmp, "out_dt_sites"),
        sites = sites_filter
    ))
    expect_equal(nrow(res_sites_filter), 1L)
    expect_identical(res_sites_filter$site[[1L]], "beta")

    # 9) ShiftOutputs stage input grouped by (site, source_id, experiment_id, variant_label).
    stage_outputs <- shift_stage__new(
        ShiftOutputs,
        stage = "outputs",
        meta = list(
            site_id = "alpha",
            outputs = data.table::data.table(
                site = rep("alpha", 3L),
                source_id = rep("EC-Earth3", 3L),
                experiment_id = rep("ssp245", 3L),
                variant_label = rep("r1i1p1f1", 3L),
                year = c(2015L, 2016L, 2017L),
                export_path = city_a
            )
        )
    )
    res_stage <- suppressWarnings(shift_epw_aggregate(
        stage_outputs,
        method = epw_aggregate("tmy"),
        dir = file.path(tmp, "out_stage")
    ))
    expect_equal(nrow(res_stage), 1L)
    expect_identical(res_stage$site[[1L]], "alpha")
    expect_identical(res_stage$source_id[[1L]], "EC-Earth3")
    expect_identical(res_stage$experiment_id[[1L]], "ssp245")
    expect_identical(res_stage$variant_label[[1L]], "r1i1p1f1")
    expect_true(grepl(
        "alpha-EC-Earth3-ssp245-r1i1p1f1-tmy\\.epw$",
        res_stage$epw[[1L]]
    ))
})

test_that("shift_epw_aggregate() disambiguates colliding stems, resolves ShiftBatch relative paths, and preserves transform_method/period groups", {
    tmp <- tempfile("epw-agg-polish-")
    on.exit(unlink(tmp, recursive = TRUE, force = TRUE), add = TRUE)

    city_a <- vapply(
        2015:2017,
        function(yr) {
            epw_agg_test__write_year_epw(
                file.path(tmp, "inputs", sprintf("a_%d.epw", yr)),
                year = yr,
                city = "CityA",
                temp_month_offset = rep((yr - 2016) * 0.5, 12L)
            )
        },
        character(1L)
    )
    city_b <- vapply(
        2015:2017,
        function(yr) {
            epw_agg_test__write_year_epw(
                file.path(tmp, "inputs", sprintf("b_%d.epw", yr)),
                year = yr,
                city = "CityB",
                temp_month_offset = rep((yr - 2016) * 1.0, 12L)
            )
        },
        character(1L)
    )

    # 1) Stem collision: "city/a", "city-a", and "city:a" all sanitize to
    #    "city-a" under morpher__safe_path() and must never collide on disk.
    res_slug <- suppressWarnings(shift_epw_aggregate(
        list("city/a" = city_a, "city-a" = city_b, "city:a" = city_a),
        method = epw_aggregate("tmy"),
        dir = file.path(tmp, "out_slug")
    ))
    expect_identical(nrow(res_slug), 3L)
    expect_identical(length(unique(res_slug$epw)), 3L)
    expect_identical(length(unique(res_slug$receipt)), 3L)
    expect_true(all(file.exists(res_slug$epw)))
    expect_true(grepl("city-a-tmy\\.epw$", res_slug[site == "city-a", epw]))
    expect_true(grepl(
        "city-a-[0-9a-f]{8}-tmy\\.epw$",
        res_slug[site == "city/a", epw]
    ))
    expect_true(grepl(
        "city-a-[0-9a-f]{8}-tmy\\.epw$",
        res_slug[site == "city:a", epw]
    ))

    # 2) Multi-method / multi-period grouping preserves aggregation method and
    #    renames transform `method` to `transform_method`.
    multi_tbl <- data.table::rbindlist(list(
        data.table::data.table(
            site = "alpha",
            source_id = "EC-Earth3",
            experiment_id = "ssp245",
            variant_label = "r1i1p1f1",
            grid_label = "gr",
            period = "2050s",
            method = "epwshiftr",
            scale = "monthly",
            reconstruction = "additive",
            year = 2015:2017,
            epw = city_a
        ),
        data.table::data.table(
            site = "alpha",
            source_id = "EC-Earth3",
            experiment_id = "ssp245",
            variant_label = "r1i1p1f1",
            grid_label = "gr",
            period = "2080s",
            method = "quantile_mapping",
            scale = "daily",
            reconstruction = "empirical",
            year = 2015:2017,
            epw = city_b
        )
    ))
    res_multi <- suppressWarnings(shift_epw_aggregate(
        multi_tbl,
        method = epw_aggregate("tmy"),
        dir = file.path(tmp, "out_multi")
    ))
    expect_identical(nrow(res_multi), 2L)
    expect_identical(unique(res_multi$method), "tmy")
    expect_setequal(
        res_multi$transform_method,
        c("epwshiftr", "quantile_mapping")
    )
    expect_setequal(res_multi$period, c("2050s", "2080s"))
    expect_setequal(res_multi$scale, c("monthly", "daily"))
    expect_setequal(res_multi$grid_label, "gr")
    expect_identical(length(unique(res_multi$epw)), 2L)

    # 3) ShiftBatch relative `path` resolution against each child's own store_path
    batch_root <- file.path(tmp, "batch_root")
    child1_store <- file.path(batch_root, "siteA", "child1")
    child2_store <- file.path(batch_root, "siteB", "child2")
    dir.create(file.path(child1_store, "outputs"), recursive = TRUE)
    dir.create(file.path(child2_store, "outputs"), recursive = TRUE)
    c1_rel <- sprintf("outputs/a_%d.epw", 2015:2017)
    c2_rel <- sprintf("outputs/b_%d.epw", 2015:2017)
    file.copy(city_a, file.path(child1_store, c1_rel))
    file.copy(city_b, file.path(child2_store, c2_rel))

    ch1 <- shift_stage__new(
        ShiftOutputs,
        stage = "outputs",
        store_path = child1_store,
        meta = list(
            site_id = "siteA",
            outputs = data.table::data.table(
                year = 2015:2017,
                path = c1_rel
            )
        )
    )
    ch2 <- shift_stage__new(
        ShiftOutputs,
        stage = "outputs",
        store_path = child2_store,
        meta = list(
            site_id = "siteB",
            outputs = data.table::data.table(
                year = 2015:2017,
                path = c2_rel
            )
        )
    )
    manifest <- data.table::data.table(
        site_id = c("siteA", "siteB"),
        child_key = c("k1", "k2"),
        method = c("epwshiftr", "epwshiftr"),
        scale = c("monthly", "monthly"),
        reconstruction = c("default", "default"),
        model = c("EC-Earth3", "EC-Earth3"),
        member = c("r1i1p1f1", "r1i1p1f1"),
        grid = c("gr", "gr"),
        store = c(child1_store, child2_store)
    )
    batch <- shift_stage__new(
        ShiftBatch,
        stage = "batch",
        store_path = batch_root,
        ids = list(batch_id = "mock-batch"),
        meta = list(
            children = list(k1 = ch1, k2 = ch2),
            manifest = manifest
        )
    )
    res_batch <- suppressWarnings(shift_epw_aggregate(
        batch,
        method = epw_aggregate("tmy"),
        dir = file.path(tmp, "out_batch")
    ))
    expect_identical(nrow(res_batch), 2L)
    expect_setequal(res_batch$site, c("siteA", "siteB"))
    expect_true(all(file.exists(res_batch$epw)))
})

test_that("epw_agg__assemble_and_smooth preserves sub-freezing RH when temperatures are untouched and smooths leap-year Feb 28 -> Mar 1", {
    tmp <- tempfile("epw-agg-smooth-edge-")
    on.exit(unlink(tmp, recursive = TRUE, force = TRUE), add = TRUE)
    cal <- epw_agg__canonical_calendar()

    # 1) Sub-freezing RH preservation: zero Tdb/Tdp jump across Jan 31 -> Feb 1,
    #    nonzero pressure jump -> pressure is smoothed, sub-freezing RH untouched.
    f1 <- epw_agg_test__write_year_epw(
        file.path(tmp, "cold_2019.epw"),
        year = 2019L,
        temp_month_offset = rep(-30, 12L),
        pressure_month_offset = rep(0, 12L)
    )
    f2 <- epw_agg_test__write_year_epw(
        file.path(tmp, "cold_2020.epw"),
        year = 2020L,
        temp_month_offset = rep(-30, 12L),
        pressure_month_offset = rep(1500, 12L)
    )
    rec1 <- epw_agg__read_annual_epw(f1, 2019L, cal)
    rec2 <- epw_agg__read_annual_epw(f2, 2020L, cal)
    # Pin Tdb/Tdp constant sub-freezing across boundary with custom valid RH = 82
    for (nm in c("calc", "raw")) {
        data.table::set(
            rec1[[nm]],
            j = "dry_bulb_temperature",
            value = rep(-10, 8760L)
        )
        data.table::set(
            rec1[[nm]],
            j = "dew_point_temperature",
            value = rep(-12, 8760L)
        )
        data.table::set(
            rec1[[nm]],
            j = "relative_humidity",
            value = rep(82, 8760L)
        )
        data.table::set(
            rec2[[nm]],
            j = "dry_bulb_temperature",
            value = rep(-10, 8760L)
        )
        data.table::set(
            rec2[[nm]],
            j = "dew_point_temperature",
            value = rep(-12, 8760L)
        )
        data.table::set(
            rec2[[nm]],
            j = "relative_humidity",
            value = rep(82, 8760L)
        )
    }
    sel_cold <- list(
        record_idx = c(1L, rep(2L, 11L)),
        selected_months = data.table::data.table(
            month = 1:12,
            source_year = c(2019L, rep(2020L, 11L))
        )
    )
    res_cold <- epw_agg__assemble_and_smooth(
        list(rec1, rec2),
        sel_cold,
        epw_aggregate("tmy", boundary_smoothing_hours = 6L),
        cal
    )
    # Jan 31 24:00 (hour 744) & Feb 1 01:00 (hour 745): pressure smoothed, RH stays 82
    expect_gt(res_cold$corrections$boundaries_smoothed, 0L)
    expect_equal(res_cold$weather$relative_humidity[740:750], rep(82, 11L))

    # 2) Leap-year Feb 28 -> Mar 1 smoothing is NOT skipped when both Feb and Mar
    #    come from the same leap year (where Feb 29 was dropped).
    f_leap <- epw_agg_test__write_year_epw(
        file.path(tmp, "leap_2020.epw"),
        year = 2020L,
        leap = TRUE,
        temp_month_offset = c(0, 0, 12, rep(0, 9L))
    )
    rec_leap <- epw_agg__read_annual_epw(f_leap, 2020L, cal)
    expect_true(isTRUE(rec_leap$dropped_leap))
    sel_leap <- list(
        record_idx = rep(1L, 12L),
        selected_months = data.table::data.table(
            month = 1:12,
            source_year = rep(2020L, 12L)
        )
    )
    res_leap_raw <- epw_agg__assemble_and_smooth(
        list(rec_leap),
        sel_leap,
        epw_aggregate("tmy", boundary_smoothing_hours = 0L),
        cal
    )
    res_leap_sm <- epw_agg__assemble_and_smooth(
        list(rec_leap),
        sel_leap,
        epw_aggregate("tmy", boundary_smoothing_hours = 6L),
        cal
    )
    feb_end <- sum(EPW_AGG__MONTH_HOURS[1:2])
    jump_raw <- abs(
        res_leap_raw$weather$dry_bulb_temperature[[feb_end + 1L]] -
            res_leap_raw$weather$dry_bulb_temperature[[feb_end]]
    )
    jump_sm <- abs(
        res_leap_sm$weather$dry_bulb_temperature[[feb_end + 1L]] -
            res_leap_sm$weather$dry_bulb_temperature[[feb_end]]
    )
    expect_gt(jump_raw, 5)
    expect_lt(jump_sm, jump_raw * 0.25)
})

test_that("shift_epw_aggregate() groups 4-digit annual periods together while keeping named multi-year periods distinct", {
    tmp <- withr::local_tempdir("epw-agg-annual-period-")

    # Simulate shift_epw_future(..., periods = 2041:2043) outputs: each row has
    # a 4-digit annual `period` label ("2041", "2042", "2043") and no `year`
    # column, while the underlying EPWs may all share a template year (2000).
    make_annual_set <- function(prefix, base_offset) {
        vapply(
            seq_len(3L),
            function(k) {
                epw_agg_test__write_year_epw(
                    file.path(tmp, "in", sprintf("%s_%d.epw", prefix, k)),
                    year = 2000L,
                    city = prefix,
                    temp_month_offset = rep(base_offset + (k - 2) * 1.5, 12L)
                )
            },
            character(1L)
        )
    }
    ec_paths <- make_annual_set("ec", 0)
    mpi_paths <- make_annual_set("mpi", 2)

    future_annual_tbl <- data.table::rbindlist(list(
        data.table::data.table(
            site = "alpha",
            source_id = "EC-Earth3",
            experiment_id = "ssp585",
            variant_label = "r1i1p1f1",
            grid_label = "gr",
            period = c("2041", "2042", "2043"),
            transform_method = "epwshiftr",
            export_path = ec_paths
        ),
        data.table::data.table(
            site = "alpha",
            source_id = "MPI-ESM1-2-HR",
            experiment_id = "ssp585",
            variant_label = "r1i1p1f1",
            grid_label = "gn",
            period = c("2041", "2042", "2043"),
            transform_method = "epwshiftr",
            export_path = mpi_paths
        )
    ))

    res_annual <- suppressWarnings(shift_epw_aggregate(
        future_annual_tbl,
        method = epw_aggregate("tmy"),
        dir = file.path(tmp, "out_annual")
    ))
    expect_identical(nrow(res_annual), 2L)
    expect_setequal(res_annual$source_id, c("EC-Earth3", "MPI-ESM1-2-HR"))
    expect_identical(res_annual$n_years, c(3L, 3L))
    expect_true(all(res_annual$selected_years[[1L]] %in% 2041:2043))
    expect_true(all(res_annual$selected_years[[2L]] %in% 2041:2043))

    # Named multi-year periods ("2050s" vs "2080s") MUST remain distinct groups.
    named_tbl <- data.table::rbindlist(list(
        data.table::data.table(
            site = "alpha",
            source_id = "EC-Earth3",
            experiment_id = "ssp585",
            variant_label = "r1i1p1f1",
            grid_label = "gr",
            period = "2050s",
            transform_method = "epwshiftr",
            year = 2041:2043,
            export_path = ec_paths
        ),
        data.table::data.table(
            site = "alpha",
            source_id = "EC-Earth3",
            experiment_id = "ssp585",
            variant_label = "r1i1p1f1",
            grid_label = "gr",
            period = "2080s",
            transform_method = "epwshiftr",
            year = 2071:2073,
            export_path = mpi_paths
        )
    ))
    res_named <- suppressWarnings(shift_epw_aggregate(
        named_tbl,
        method = epw_aggregate("tmy"),
        dir = file.path(tmp, "out_named")
    ))
    expect_identical(nrow(res_named), 2L)
    expect_setequal(res_named$period, c("2050s", "2080s"))
})

test_that("epw_agg__tmy3_persistence_select() computes rule maxima over surviving alive candidates only", {
    # 31-day month, 3 candidates (columns 1..3).
    # Baseline values sit inside the middle tertile [q33, q67] = [20, 20].
    # Use extreme values (30 for hot Tdb, 10 for cold Tdb, 100 for low GHI,
    # 500 for normal GHI) so thresholds are unambiguous:
    # - Candidate 1 (best WS = 0.01): longest Tdb run (10 days) AND global
    #   longest GHI run (9 days). Eliminated by Rule 1 (Tdb max run).
    # - Candidate 2 (second WS = 0.02): short Tdb run (2 days), longest GHI run
    #   AMONG SURVIVORS (6 days). Must be eliminated by Rule 2 (GHI max run)
    #   when fmax() runs on alive candidates only!
    # - Candidate 3 (third WS = 0.03): short Tdb run (2 days), short GHI run
    #   (2 days). Must survive and be selected.
    n_days <- 31L
    tdb_mat <- matrix(20, nrow = n_days, ncol = 3L)
    tdb_mat[1:10, 1L] <- 30
    tdb_mat[1:2, 2L] <- 30
    tdb_mat[1:2, 3L] <- 30
    # Add symmetric cold days at the end so 33% and 67% quantiles sit strictly
    # between 10 and 30 across the pooled distribution.
    tdb_mat[22:31, 1L] <- 10
    tdb_mat[29:30, 2L] <- 10
    tdb_mat[29:30, 3L] <- 10

    ghi_mat <- matrix(500, nrow = n_days, ncol = 3L)
    ghi_mat[1:9, 1L] <- 100
    ghi_mat[1:6, 2L] <- 100
    ghi_mat[1:2, 3L] <- 100

    res <- epw_agg__tmy3_persistence_select(
        cand_idx = 1:3,
        ws_scores = c(0.01, 0.02, 0.03),
        years = c(2001L, 2002L, 2003L),
        tdb_mat = tdb_mat,
        ghi_mat = ghi_mat
    )
    expect_identical(res$chosen, 3L)

    # Second check: count rule (max Tdb runs) after Rule 1 removes the global
    # max-run-count candidate.
    # - Cand 1: Tdb max_run = 8 (1 run of 8) + 4 isolated runs -> 5 runs total.
    #   Eliminated by Rule 1 (longest Tdb run).
    # - Cand 2 (WS = 0.02): Tdb max_run = 1, 3 isolated runs (days 1, 3, 5).
    #   Eliminated by Rule 5 (most Tdb runs among survivors: 3 > 1).
    # - Cand 3 (WS = 0.03): Tdb max_run = 1, 1 isolated run (day 1). Selected.
    tdb_cnt <- matrix(20, nrow = n_days, ncol = 3L)
    tdb_cnt[1:8, 1L] <- 30
    tdb_cnt[c(10L, 12L, 14L, 16L), 1L] <- 30
    tdb_cnt[20:26, 1L] <- 10
    tdb_cnt[c(1L, 3L, 5L), 2L] <- 30
    tdb_cnt[c(20L, 22L), 2L] <- 10
    tdb_cnt[1L, 3L] <- 30
    tdb_cnt[20L, 3L] <- 10

    # Equal GHI runs across all 3 so GHI rules are ties (no-op).
    ghi_tie <- matrix(500, nrow = n_days, ncol = 3L)
    ghi_tie[1:2, ] <- 100

    res_cnt <- epw_agg__tmy3_persistence_select(
        cand_idx = 1:3,
        ws_scores = c(0.01, 0.02, 0.03),
        years = c(2001L, 2002L, 2003L),
        tdb_mat = tdb_cnt,
        ghi_mat = ghi_tie
    )
    expect_identical(res_cnt$chosen, 3L)
})

test_that("epw_aggregate reports unknown weight index names cleanly without cli pluralization failure", {
    expect_error(
        epw_aggregate("tmy3", weights = c(dry_bulb = 1)),
        "Unknown weight index name for method"
    )
    expect_error(
        epw_aggregate("tmy3", weights = c(dry_bulb = 0.5, ghi = 0.5)),
        "Unknown weight index names for method"
    )
})

test_that("epw_agg__close_physical records sky-cover, dew-point, wind-direction, and night-radiation clamps in receipt corrections", {
    tmp <- withr::local_tempdir()
    cal <- epw_agg__canonical_calendar()
    f <- epw_agg_test__write_year_epw(
        file.path(tmp, "yr_2020.epw"),
        year = 2020L
    )
    rec <- epw_agg__read_annual_epw(f, 2020L, cal)
    assembled <- data.table::copy(rec$raw)
    calc <- data.table::copy(rec$calc)

    # Inject out-of-range sky cover, opaque > total sky cover, out-of-range
    # dew point, out-of-range wind direction, and positive nighttime DNI.
    data.table::set(calc, i = 1L, j = "total_sky_cover", value = 12)
    data.table::set(calc, i = 2L, j = "total_sky_cover", value = 10)
    data.table::set(calc, i = 2L, j = "opaque_sky_cover", value = 11)
    data.table::set(calc, i = 3L, j = "total_sky_cover", value = 5)
    data.table::set(calc, i = 3L, j = "opaque_sky_cover", value = 8)
    data.table::set(calc, i = 4L, j = "dew_point_temperature", value = -100)
    data.table::set(calc, i = 5L, j = "wind_direction", value = 400)
    data.table::set(calc, i = 6L, j = "global_horizontal_radiation", value = 0)
    data.table::set(calc, i = 6L, j = "direct_normal_radiation", value = 50)
    data.table::set(
        calc,
        i = 6L,
        j = "diffuse_horizontal_radiation",
        value = 20
    )

    res <- epw_agg__close_physical(assembled, calc)
    expect_equal(res$weather$total_sky_cover[[1L]], 10)
    expect_equal(res$weather$opaque_sky_cover[[2L]], 10)
    expect_equal(res$weather$opaque_sky_cover[[3L]], 5)
    expect_equal(res$weather$direct_normal_radiation[[6L]], 0)
    expect_equal(res$weather$diffuse_horizontal_radiation[[6L]], 0)

    expect_identical(res$corrections$total_sky_cover_clipped, 1L)
    expect_identical(res$corrections$opaque_sky_cover_clipped, 1L)
    expect_identical(res$corrections$opaque_above_total_sky_cover_clipped, 1L)
    expect_identical(res$corrections$dew_point_clipped, 1L)
    expect_identical(res$corrections$wind_direction_clipped, 1L)
    expect_identical(res$corrections$radiation_night_zeroed, 1L)
})

test_that("epw_agg__resolve_groups falls back row-wise when data.frame export_path has NAs", {
    dir <- withr::local_tempdir("epw-agg-export-fallback-")
    epw_a <- file.path(dir, "a.epw")
    epw_b <- file.path(dir, "b.epw")
    file.copy(get_cache_epw(), epw_a)
    file.copy(get_cache_epw(), epw_b)

    tbl <- data.table::data.table(
        site_id = c("site1", "site1"),
        source_id = c("EC-Earth3", "EC-Earth3"),
        experiment_id = c("ssp585", "ssp585"),
        variant_label = c("r1i1p1f1", "r1i1p1f1"),
        period = c("2041", "2042"),
        export_path = c(NA_character_, epw_b),
        path = c(epw_a, file.path(dir, "unused.epw"))
    )

    groups <- epw_agg__resolve_groups(tbl)
    expect_length(groups, 1L)
    expect_identical(
        groups[[1L]]$paths,
        normalizePath(c(epw_a, epw_b), winslash = "/", mustWork = TRUE)
    )
})

test_that("shift_epw_aggregate() returns a shift_table with epw_aggregate view", {
    in_dir <- withr::local_tempdir("epw-agg-in-")
    out_dir <- withr::local_tempdir("epw-agg-out-")
    p1 <- epw_agg_test__write_year_epw(file.path(in_dir, "2020.epw"), 2020L)
    p2 <- epw_agg_test__write_year_epw(file.path(in_dir, "2021.epw"), 2021L)

    res <- suppressWarnings(shift_epw_aggregate(
        c(p1, p2),
        method = epw_aggregate("tmy"),
        dir = out_dir,
        sites = "TestCity"
    ))
    expect_s3_class(res, "shift_table")
    expect_identical(attr(res, "shift_view", exact = TRUE), "epw_aggregate")
    expect_identical(
        class(data.table::as.data.table(res)),
        c("data.table", "data.frame")
    )
})

# vim: fdm=marker :
