test_that("EPW calculation weather recognizes every documented missing code", {
    expected_numeric <- c(
        dry_bulb_temperature = 99.9,
        dew_point_temperature = 99.9,
        relative_humidity = 999,
        atmospheric_pressure = 999999,
        extraterrestrial_horizontal_radiation = 9999,
        extraterrestrial_direct_normal_radiation = 9999,
        horizontal_infrared_radiation_intensity_from_sky = 9999,
        global_horizontal_radiation = 9999,
        direct_normal_radiation = 9999,
        diffuse_horizontal_radiation = 9999,
        global_horizontal_illuminance = 999999,
        direct_normal_illuminance = 999999,
        diffuse_horizontal_illuminance = 999999,
        zenith_luminance = 9999,
        wind_direction = 999,
        wind_speed = 999,
        total_sky_cover = 99,
        opaque_sky_cover = 99,
        visibility = 9999,
        ceiling_height = 99999,
        present_weather_observation = 9,
        precipitable_water = 999,
        aerosol_optical_depth = 0.999,
        snow_depth = 999,
        days_since_last_snow = 99,
        albedo = 999,
        liquid_precip_depth = 999,
        liquid_precip_rate = 99
    )
    actual_numeric <- vapply(
        EPW_FILE_FIELD_SPECS,
        `[[`,
        numeric(1L),
        "missing_value"
    )
    expected_threshold <- c(
        global_horizontal_illuminance = 999900,
        direct_normal_illuminance = 999900,
        diffuse_horizontal_illuminance = 999900,
        zenith_luminance = 9999
    )
    actual_threshold <- vapply(
        EPW_FILE_FIELD_SPECS,
        `[[`,
        numeric(1L),
        "missing_from"
    )

    expect_equal(actual_numeric, expected_numeric)
    expect_equal(
        actual_threshold[is.finite(actual_threshold)],
        expected_threshold
    )
    expect_identical(
        EPW_FILE_TEXT_MISSING_CODES,
        c(present_weather_codes = "999999999")
    )
})

test_that("EPW calculation weather separates missing codes from raw data", {
    weather <- data.table::data.table(
        month = c(1L, 2L),
        liquid_precip_depth = c(1000, 999),
        liquid_precip_rate = c(100, 99),
        global_horizontal_radiation = c(10000, 9999),
        global_horizontal_illuminance = c(100, 999900),
        zenith_luminance = c(100, 10000),
        ceiling_height = c(77777, 99999),
        aerosol_optical_depth = c(0.1, 0.999),
        present_weather_observation = c(0L, 9L),
        present_weather_codes = c("000000000", "999999999")
    )
    raw <- data.table::copy(weather)

    calculation <- epw_file__calculation_weather(weather)

    expect_identical(weather, raw)
    expect_equal(calculation$liquid_precip_depth, c(1000, NA_real_))
    expect_equal(calculation$liquid_precip_rate, c(100, NA_real_))
    expect_equal(calculation$global_horizontal_radiation, c(10000, NA_real_))
    expect_equal(calculation$global_horizontal_illuminance, c(100, NA_real_))
    expect_equal(calculation$zenith_luminance, c(100, NA_real_))
    # 77777 means an unlimited ceiling rather than missing weather data.
    expect_equal(calculation$ceiling_height, c(77777, NA_real_))
    expect_equal(calculation$aerosol_optical_depth, c(0.1, NA_real_))
    expect_equal(calculation$present_weather_observation, c(0L, NA_integer_))
    expect_identical(
        calculation$present_weather_codes,
        c("000000000", NA_character_)
    )

    summary <- epw_file__missing_summary(weather)
    expect_equal(
        summary[epw_field == "liquid_precip_depth", missing_hours],
        c(0L, 1L)
    )
    expect_equal(
        summary[epw_field == "present_weather_codes", missing_hours],
        c(0L, 1L)
    )
})

test_that("EPW serialization restores canonical missing codes", {
    weather <- data.table::data.table(
        dry_bulb_temperature = c(20, 71),
        global_horizontal_illuminance = c(NA_real_, 999950),
        ceiling_height = c(77777, 88888),
        present_weather_observation = c(NA_integer_, 0L),
        present_weather_codes = c(NA_character_, "000000000"),
        liquid_precip_depth = c(NA_real_, 0),
        liquid_precip_rate = c(NA_real_, 1)
    )

    filled <- epw_file_fill_abnormal(weather)

    expect_equal(filled$dry_bulb_temperature, c(20, 99.9))
    expect_equal(
        filled$global_horizontal_illuminance,
        c(999999, 999999)
    )
    expect_equal(filled$ceiling_height, c(77777, 88888))
    expect_identical(filled$present_weather_observation, c(9L, 0L))
    expect_identical(
        filled$present_weather_codes,
        c("999999999", "000000000")
    )
    expect_equal(filled$liquid_precip_depth, c(999, 0))
    expect_equal(filled$liquid_precip_rate, c(99, 1))
})

test_that("shared weather backends cannot treat EPW sentinels as temperature", {
    epw <- epw_file_read(get_cache_epw())
    weather <- epw$data()
    weather[1L, dry_bulb_temperature := 99.9]
    epw$set(weather)

    expect_error(
        temperature__epw_template(epw),
        "dry-bulb temperature must be finite"
    )
})

# Compare the public timestamp behavior with the established string parser,
# including unusual inputs that remain on the compatibility path.
test_that("EPW numeric timestamps preserve Gregorian dates and UTC attributes", {
    skip_on_cran()
    # The former implementation is an independent oracle for date conversion.
    reference <- function(year, month, day, hour) {
        safe_year <- as.integer(year)
        safe_year[
            is.na(safe_year) | safe_year < 1600L | safe_year > 9999L
        ] <- 2001L
        start <- as.POSIXct(
            sprintf(
                "%04d-%02d-%02d 00:00:00",
                safe_year,
                as.integer(month),
                as.integer(day)
            ),
            tz = "UTC"
        )
        start + as.numeric(hour) * 3600
    }
    # A complete Gregorian leap cycle covers ordinary, century, and 400-year
    # leap years, with every day checked through the original interface.
    dates <- as.POSIXlt(
        seq(as.Date("1800-01-01"), as.Date("2199-12-31"), by = "day"),
        tz = "UTC"
    )
    args <- list(
        dates$year + 1900L,
        dates$mon + 1L,
        dates$mday,
        rep(c(0, 1, 12.5, 24), length.out = length(dates))
    )
    expect_identical(
        do.call(epw_file__datetime, args),
        do.call(reference, args)
    )
    examples <- list(
        list(
            c(1600, 1900, 2000, 2100, 9999),
            rep(12, 5),
            rep(31, 5),
            rep(24, 5)
        ),
        list(
            c(NA, 0, 1599, 10000, 2000),
            rep(2, 5),
            rep(28, 5),
            c(NA, -1, 24, 25, Inf)
        ),
        list(integer(), integer(), integer(), integer()),
        list(c(2000, 2001), c(2, NA), c(29, 1), c(1, 24)),
        list(2000, c(1, 2), c(1, 29), c(1, 24)),
        list(c(2000, 2001), 1, 1, c(0, 24)),
        list(c(2000, 2000), c(2, 2), c(30, 31), c(1, 24)),
        list(c(2000, 2000), c(0, 13), c(1, 1), c(1, 24)),
        list(c(2000, 2000), c(1, 1), c(0, 32), c(1, 24)),
        list(NA_integer_, NA_integer_, NA_integer_, NA_real_),
        list(c(2000.9, 2001.2), c(2.5, 1.5), c(29.5, 1.5), c(1, 24)),
        list(c(a = 2000, b = 2001), c(1, 1), c(1, 1), c(1, 24))
    )
    # Errors are part of the existing behavior when no input date can parse.
    capture <- function(fun, args) {
        tryCatch(do.call(fun, args), error = function(e) {
            list(class = class(e), message = conditionMessage(e))
        })
    }
    for (args in examples) {
        expect_identical(
            capture(epw_file__datetime, args),
            capture(reference, args)
        )
    }
    withr::local_timezone("America/New_York")
    expect_identical(
        epw_file__datetime(2020, 3, 8, 2),
        reference(2020, 3, 8, 2)
    )
})

test_that("epw_file_fill_abnormal() audits inherent sentinels vs newly replaced values", {
    baseline <- data.table::data.table(
        dry_bulb_temperature = c(20, 21, 22, 23, 24, 99.9),
        liquid_precip_depth = c(999, 999, 0, 1.5, 999, 0),
        global_horizontal_illuminance = c(100, 999900, 200, 300, 400, 500),
        total_sky_cover = c(99L, 5L, 5L, 5L, 5L, 5L),
        present_weather_codes = c(
            "999999999",
            "000000000",
            "999999999",
            "000000000",
            "000000000",
            "000000000"
        )
    )
    weather <- data.table::data.table(
        # row 1: valid; row 2: out-of-range (>70); row 3: NaN; row 4: Inf;
        # row 5: NA on valid baseline; row 6: inherent sentinel 99.9
        dry_bulb_temperature = c(20, 75, NaN, Inf, NA_real_, 99.9),
        # row 1: inherent 999; row 2: plain NA propagating baseline 999;
        # row 3: out-of-range (-2); row 4: valid; row 5: NaN even though baseline 999;
        # row 6: NA on valid baseline
        liquid_precip_depth = c(999, NA_real_, -2, 1.5, NaN, NA_real_),
        # row 2: threshold sentinel 999950 -> canonicalized, not newly replaced;
        # row 3: Inf -> newly replaced non-finite (must not match >= missing_from)
        global_horizontal_illuminance = c(100, 999950, Inf, 300, 400, 500),
        # row 1: NA propagating baseline 99L; row 2: out-of-range 12L
        total_sky_cover = c(NA_integer_, 12L, 5L, 5L, 5L, 5L),
        # row 1: inherent sentinel; row 3: NA propagating baseline sentinel;
        # row 4: NA on valid baseline
        present_weather_codes = c(
            "999999999",
            "000000000",
            NA_character_,
            NA_character_,
            "000000000",
            "000000000"
        )
    )

    # Default return remains a plain data.table for backward compatibility.
    default_out <- epw_file_fill_abnormal(weather)
    expect_s3_class(default_out, "data.table")

    audited <- epw_file_fill_abnormal(
        weather,
        baseline = baseline,
        audit = TRUE
    )
    expect_named(audited, c("weather", "audit"))
    expect_equal(
        audited$weather$dry_bulb_temperature,
        c(20, 99.9, 99.9, 99.9, 99.9, 99.9)
    )
    expect_equal(
        audited$weather$liquid_precip_depth,
        c(999, 999, 999, 1.5, 999, 999)
    )
    expect_equal(
        audited$weather$global_horizontal_illuminance,
        c(100, 999999, 999999, 300, 400, 500)
    )
    expect_identical(
        audited$weather$total_sky_cover,
        c(99L, 99L, 5L, 5L, 5L, 5L)
    )
    expect_identical(
        audited$weather$present_weather_codes,
        c(
            "999999999",
            "000000000",
            "999999999",
            "999999999",
            "000000000",
            "000000000"
        )
    )

    audit <- audited$audit
    tdb <- audit[epw_field == "dry_bulb_temperature"]
    expect_identical(tdb$inherent_missing, 1L)
    expect_identical(tdb$replaced_nonfinite, 3L)
    expect_identical(tdb$replaced_out_of_range, 1L)
    expect_identical(tdb$replaced_total, 4L)

    pr <- audit[epw_field == "liquid_precip_depth"]
    expect_identical(pr$inherent_missing, 2L)
    expect_identical(pr$replaced_nonfinite, 2L)
    expect_identical(pr$replaced_out_of_range, 1L)
    expect_identical(pr$replaced_total, 3L)

    ghi_illum <- audit[epw_field == "global_horizontal_illuminance"]
    expect_identical(ghi_illum$inherent_missing, 1L)
    expect_identical(ghi_illum$replaced_nonfinite, 1L)
    expect_identical(ghi_illum$replaced_out_of_range, 0L)
    expect_identical(ghi_illum$replaced_total, 1L)

    sky <- audit[epw_field == "total_sky_cover"]
    expect_identical(sky$inherent_missing, 1L)
    expect_identical(sky$replaced_nonfinite, 0L)
    expect_identical(sky$replaced_out_of_range, 1L)
    expect_identical(sky$replaced_total, 1L)

    pwc <- audit[epw_field == "present_weather_codes"]
    expect_identical(pwc$inherent_missing, 2L)
    expect_identical(pwc$replaced_nonfinite, 1L)
    expect_identical(pwc$replaced_out_of_range, 0L)
    expect_identical(pwc$replaced_total, 1L)

    # Zero-row input stays typed and well-formed.
    empty_audited <- epw_file_fill_abnormal(weather[0L], audit = TRUE)
    expect_identical(nrow(empty_audited$weather), 0L)
    expect_true(all(empty_audited$audit$replaced_total == 0L))
})

test_that("EpwFile$fill_abnormal() records fill_audit() and $save() aborts on readback failure", {
    epw <- epw_file_read(get_cache_epw())
    expect_null(epw$fill_audit())

    weather <- epw$data()
    data.table::set(
        weather,
        i = c(1L, 2L),
        j = "dry_bulb_temperature",
        value = c(NaN, 85)
    )
    epw$set(weather)
    expect_null(epw$fill_audit())

    ret <- epw$fill_abnormal()
    expect_identical(ret, epw)
    audit <- epw$fill_audit()
    expect_s3_class(audit, "data.table")
    expect_identical(
        audit[epw_field == "dry_bulb_temperature", replaced_nonfinite],
        1L
    )
    expect_identical(
        audit[epw_field == "dry_bulb_temperature", replaced_out_of_range],
        1L
    )
    cloned <- epw$clone(deep = TRUE)
    expect_identical(cloned$fill_audit(), audit)

    # A readback parse failure must abort before creating or overwriting target.
    out_dir <- withr::local_tempdir()
    target_new <- file.path(out_dir, "never-created.epw")
    testthat::with_mocked_bindings(
        expect_error(
            epw$save(target_new, overwrite = FALSE),
            "EPW readback verification failed"
        ),
        epw_file__readback_read = function(path) {
            cli::cli_abort("simulated truncated EPW readback")
        },
        .package = "epwshiftr"
    )
    expect_false(file.exists(target_new))

    # Existing target with overwrite = TRUE must stay intact if readback fails.
    target_existing <- file.path(out_dir, "existing.epw")
    epw$save(target_existing, overwrite = FALSE)
    orig_bytes <- readBin(
        target_existing,
        what = "raw",
        n = file.info(target_existing)$size
    )
    testthat::with_mocked_bindings(
        expect_error(
            epw$save(target_existing, overwrite = TRUE),
            "EPW readback verification failed"
        ),
        epw_file__readback_read = function(path) {
            bad <- epw_file_read(path)
            bad$comment1("corrupted-header-during-readback")
            bad
        },
        .package = "epwshiftr"
    )
    expect_identical(
        readBin(
            target_existing,
            what = "raw",
            n = file.info(target_existing)$size
        ),
        orig_bytes
    )
})

test_that("epw_file_fill_abnormal() flags pre-filled sentinels on baseline-valid rows and integer NaN/Inf on baseline-missing rows", {
    baseline <- data.table::data.table(
        # row 1: valid; row 2: inherent sentinel; row 3: plain NA in baseline
        dry_bulb_temperature = c(22.0, 99.9, NA_real_),
        # row 1: valid; row 2: threshold sentinel
        global_horizontal_illuminance = c(250, 999900, 300),
        # rows 1-3: all baseline-missing (99L)
        total_sky_cover = c(99L, 99L, 99L),
        # row 1: valid; row 2: inherent sentinel; row 3: NA in baseline
        present_weather_codes = c("000000000", "999999999", NA_character_)
    )
    weather <- data.table::data.table(
        # row 1: pre-filled sentinel on valid baseline -> newly replaced!
        # row 2: sentinel matching baseline sentinel -> inherent_missing
        # row 3: sentinel matching baseline NA -> inherent_missing
        dry_bulb_temperature = c(99.9, 99.9, 99.9),
        # row 1: threshold sentinel on valid baseline -> newly replaced!
        # row 2: threshold sentinel on baseline sentinel -> inherent_missing
        global_horizontal_illuminance = c(999950, 999950, 300),
        # row 1: NaN on baseline-missing -> replaced_nonfinite
        # row 2: Inf on baseline-missing -> replaced_nonfinite
        # row 3: plain NA on baseline-missing -> inherent_missing
        total_sky_cover = c(NaN, Inf, NA_real_),
        # row 1: sentinel on valid baseline -> newly replaced!
        # row 2: sentinel on baseline sentinel -> inherent_missing
        # row 3: sentinel on baseline NA -> inherent_missing
        present_weather_codes = c("999999999", "999999999", "999999999")
    )

    audited <- epw_file_fill_abnormal(
        weather,
        baseline = baseline,
        audit = TRUE
    )
    audit <- audited$audit

    tdb <- audit[epw_field == "dry_bulb_temperature"]
    expect_identical(tdb$inherent_missing, 2L)
    expect_identical(tdb$replaced_nonfinite, 0L)
    expect_identical(tdb$replaced_out_of_range, 0L)
    expect_identical(tdb$replaced_sentinel, 1L)
    expect_identical(tdb$replaced_total, 1L)

    illum <- audit[epw_field == "global_horizontal_illuminance"]
    expect_identical(illum$inherent_missing, 1L)
    expect_identical(illum$replaced_sentinel, 1L)
    expect_identical(illum$replaced_total, 1L)

    sky <- audit[epw_field == "total_sky_cover"]
    expect_identical(sky$inherent_missing, 1L)
    expect_identical(sky$replaced_nonfinite, 2L)
    expect_identical(sky$replaced_out_of_range, 0L)
    expect_identical(sky$replaced_sentinel, 0L)
    expect_identical(sky$replaced_total, 2L)
    expect_identical(audited$weather$total_sky_cover, c(99L, 99L, 99L))

    pwc <- audit[epw_field == "present_weather_codes"]
    expect_identical(pwc$inherent_missing, 2L)
    expect_identical(pwc$replaced_sentinel, 1L)
    expect_identical(pwc$replaced_total, 1L)

    # Without baseline, existing sentinels stay inherent_missing.
    no_base <- epw_file_fill_abnormal(weather, baseline = NULL, audit = TRUE)
    tdb_nb <- no_base$audit[epw_field == "dry_bulb_temperature"]
    expect_identical(tdb_nb$inherent_missing, 3L)
    expect_identical(tdb_nb$replaced_sentinel, 0L)
    expect_identical(tdb_nb$replaced_total, 0L)
})

test_that("epw_file_fill_abnormal(..., special = FALSE, audit = TRUE) does not audit untouched sentinels as replaced", {
    baseline <- data.table::data.table(
        # row 1: valid; row 2: valid; row 3: valid; row 4: inherent sentinel
        dry_bulb_temperature = c(20.0, 21.0, 22.0, 99.9),
        # row 1: valid; row 2: inherent threshold sentinel; row 3: valid; row 4: valid
        global_horizontal_illuminance = c(250, 999900, 300, 350),
        # row 1: valid; row 2: inherent sentinel; row 3: valid; row 4: valid
        present_weather_codes = c(
            "000000000",
            "999999999",
            "000000000",
            "000000000"
        )
    )
    weather <- data.table::data.table(
        # row 1: sentinel on valid baseline -> untouched when special = FALSE
        # row 2: out-of-range -> replaced_out_of_range = 1L
        # row 3: NA on valid baseline -> replaced_nonfinite = 1L
        # row 4: NA propagating baseline sentinel -> inherent_missing
        dry_bulb_temperature = c(99.9, 80.0, NA_real_, NA_real_),
        # row 1: threshold sentinel on valid baseline -> stays 999950, not replaced
        # row 2: threshold sentinel on baseline sentinel -> stays 999950
        # row 3: valid; row 4: valid
        global_horizontal_illuminance = c(999950, 999950, 300, 350),
        # row 1: sentinel on valid baseline -> untouched when special = FALSE
        # row 2: NA propagating baseline sentinel -> inherent_missing
        # row 3: NA on valid baseline -> replaced_nonfinite = 1L
        # row 4: valid
        present_weather_codes = c(
            "999999999",
            NA_character_,
            NA_character_,
            "000000000"
        )
    )

    audited <- epw_file_fill_abnormal(
        weather,
        missing = TRUE,
        out_of_range = TRUE,
        special = FALSE,
        baseline = baseline,
        audit = TRUE
    )
    audit <- audited$audit

    # Threshold sentinels remain untouched when special = FALSE.
    expect_equal(
        audited$weather$global_horizontal_illuminance,
        c(999950, 999950, 300, 350)
    )
    expect_equal(
        audited$weather$dry_bulb_temperature,
        c(99.9, 99.9, 99.9, 99.9)
    )

    tdb <- audit[epw_field == "dry_bulb_temperature"]
    expect_identical(tdb$inherent_missing, 2L)
    expect_identical(tdb$replaced_nonfinite, 1L)
    expect_identical(tdb$replaced_out_of_range, 1L)
    expect_identical(tdb$replaced_sentinel, 0L)
    expect_identical(tdb$replaced_total, 2L)

    illum <- audit[epw_field == "global_horizontal_illuminance"]
    expect_identical(illum$inherent_missing, 2L)
    expect_identical(illum$replaced_nonfinite, 0L)
    expect_identical(illum$replaced_out_of_range, 0L)
    expect_identical(illum$replaced_sentinel, 0L)
    expect_identical(illum$replaced_total, 0L)

    pwc <- audit[epw_field == "present_weather_codes"]
    expect_identical(pwc$inherent_missing, 2L)
    expect_identical(pwc$replaced_nonfinite, 1L)
    expect_identical(pwc$replaced_out_of_range, 0L)
    expect_identical(pwc$replaced_sentinel, 0L)
    expect_identical(pwc$replaced_total, 1L)

    # Disabling all three flags records zero replacements across all fields.
    noop <- epw_file_fill_abnormal(
        weather,
        missing = FALSE,
        out_of_range = FALSE,
        special = FALSE,
        baseline = baseline,
        audit = TRUE
    )
    expect_true(all(noop$audit$replaced_sentinel == 0L))
    expect_true(all(noop$audit$replaced_total == 0L))
})

test_that("EpwFile$save() preserves existing destination on failed rename with overwrite = TRUE", {
    epw <- epw_file_read(get_cache_epw())
    tmp <- withr::local_tempdir()
    dest <- normalizePath(
        file.path(tmp, "existing.epw"),
        winslash = "/",
        mustWork = FALSE
    )
    writeLines("SENTINEL-PREVIOUS-EPW", dest)
    epw$save(dest, overwrite = TRUE, verify_readback = FALSE)
    expect_gt(file.info(dest, extra_cols = FALSE)$size, 1000)

    writeLines("SENTINEL-KEEP-ME", dest)
    dest <- normalizePath(dest, winslash = "/", mustWork = TRUE)
    testthat::local_mocked_bindings(
        epw_file__rename = function(from, to) {
            if (
                !grepl("\\.bak-", basename(from)) &&
                    identical(
                        normalizePath(to, winslash = "/", mustWork = FALSE),
                        dest
                    )
            ) {
                return(FALSE)
            }
            file.rename(from, to)
        },
        .package = "epwshiftr"
    )
    expect_error(
        epw$save(dest, overwrite = TRUE, verify_readback = FALSE),
        "Failed to save EPW"
    )
    expect_identical(readLines(dest), "SENTINEL-KEEP-ME")

    dir_target <- file.path(tmp, "existing-dir")
    dir.create(dir_target)
    expect_error(
        epw$save(dir_target, overwrite = TRUE, verify_readback = FALSE),
        "existing directory"
    )
    expect_true(dir.exists(dir_target))
})

# vim: fdm=marker :
