test_that("physical_units__alias normalizes supported meteorology units and rejects unknown or empty inputs", {
    expect_identical(
        physical_units__alias(c("K", "kelvin")),
        c("K", "K")
    )
    expect_identical(
        physical_units__alias(c(
            "degC",
            "\u00b0C",
            "C",
            "celsius",
            "degree_Celsius",
            "degrees_celsius"
        )),
        rep("degC", 6L)
    )
    expect_identical(
        physical_units__alias(c("Pa", "pascal", "pascals")),
        rep("Pa", 3L)
    )
    expect_identical(
        physical_units__alias(c(
            "hPa",
            "hectopascal",
            "mbar",
            "mb",
            "millibar",
            "millibars"
        )),
        rep("hPa", 6L)
    )
    expect_identical(
        physical_units__alias(c("m/s", "m s-1", "m s**-1")),
        rep("m/s", 3L)
    )
    expect_identical(
        physical_units__alias(c("W m-2", "W/m2", "W/m^2")),
        rep("W/m^2", 3L)
    )
    expect_identical(
        physical_units__alias(c("Wh/m^2", "Wh/m2", "W h m-2")),
        rep("Wh/m^2", 3L)
    )
    expect_false(identical(
        physical_units__alias("Wh/m^2"),
        physical_units__alias("W m-2")
    ))
    expect_identical(
        physical_units__alias(c("J m-2", "J/m2", "J/m^2", "J m**-2")),
        rep("J/m^2", 4L)
    )
    expect_identical(
        physical_units__alias(c("%", "percent", "percentage")),
        rep("%", 3L)
    )
    expect_identical(
        physical_units__alias(c(
            "1",
            "0-1",
            "(0-1)",
            "(0 - 1)",
            "fraction",
            "dimensionless"
        )),
        rep("1", 6L)
    )
    expect_identical(
        physical_units__alias(c("kg/kg", "kg kg-1", "kg kg^-1")),
        rep("kg/kg", 3L)
    )
    expect_identical(
        physical_units__alias(c(
            "m",
            "meter",
            "metre",
            "cm",
            "mm",
            "millimeter",
            "millimetre"
        )),
        c("m", "m", "m", "cm", "mm", "mm", "mm")
    )
    expect_identical(
        physical_units__alias(c("kg m-2", "kg/m^2")),
        rep("kg m-2", 2L)
    )
    expect_identical(
        physical_units__alias(c(
            "kg m-2 s-1",
            "kg/m2/s",
            "kg m^-2 s^-1",
            "kg m**-2 s**-1",
            "kg m-2 sec-1"
        )),
        rep("kg m-2 s-1", 5L)
    )
    expect_identical(
        physical_units__alias(c("mm d-1", "mm day-1", "mm/day", "mm/d")),
        rep("mm d-1", 4L)
    )
    expect_identical(
        physical_units__alias(c(
            "km",
            "degree",
            "d",
            "h",
            "lx",
            "cd/m^2",
            "thousandths"
        )),
        c("km", "degree", "d", "h", "lx", "cd/m^2", "thousandths")
    )
    expect_identical(
        physical_units__alias(c(NA_character_, "", "   ", "bad_unit", "degF")),
        rep(NA_character_, 5L)
    )
    expect_identical(physical_units__alias(character()), character())
})

test_that("physical_units__convert_checked validates units before empty or all-NA checks", {
    for (bad_from in list(NA_character_, "", "bad_unit")) {
        res_na <- physical_units__convert_checked(NA_real_, bad_from, "K")
        expect_false(res_na$ok)
        res_empty <- physical_units__convert_checked(numeric(), bad_from, "K")
        expect_false(res_empty$ok)
    }
    for (bad_to in list(NA_character_, "", "bad_unit")) {
        res_na <- physical_units__convert_checked(NA_real_, "K", bad_to)
        expect_false(res_na$ok)
        res_empty <- physical_units__convert_checked(numeric(), "K", bad_to)
        expect_false(res_empty$ok)
    }

    expect_false(physical_units__convert_checked(NA_real_, "K", "Pa")$ok)
    expect_false(physical_units__convert_checked(numeric(), "K", "Pa")$ok)
    expect_false(
        physical_units__convert_checked(NA_real_, "J m-2", "W m-2")$ok
    )

    ok_na <- physical_units__convert_checked(NA_real_, "K", "degC")
    expect_true(ok_na$ok)
    expect_identical(ok_na$value, NA_real_)

    ok_empty <- physical_units__convert_checked(numeric(), "K", "degC")
    expect_true(ok_empty$ok)
    expect_identical(ok_empty$value, numeric())
})

test_that("radiation and precipitation accumulation-to-flux conversions require explicit positive step_seconds", {
    expect_false(
        physical_units__convert_checked(360000, "J m-2", "W m-2")$ok
    )
    expect_false(
        physical_units__convert_checked(100, "Wh/m^2", "W m-2")$ok
    )
    expect_false(
        physical_units__convert_checked(100, "W m-2", "Wh/m^2")$ok
    )
    expect_false(
        physical_units__convert_checked(
            100,
            "Wh/m^2",
            "W m-2",
            step_seconds = 0
        )$ok
    )
    expect_false(
        physical_units__convert_checked(
            100,
            "Wh/m^2",
            "W m-2",
            step_seconds = -3600
        )$ok
    )
    expect_false(
        physical_units__convert_checked(
            100,
            "Wh/m^2",
            "W m-2",
            step_seconds = NA_real_
        )$ok
    )

    expect_equal(
        physical_units__convert_checked(
            360000,
            "J m-2",
            "W m-2",
            step_seconds = 3600
        )$value,
        100
    )
    expect_equal(
        physical_units__convert_checked(
            1080000,
            "J m-2",
            "W m-2",
            step_seconds = 10800
        )$value,
        100
    )
    expect_equal(
        physical_units__convert_checked(
            300,
            "Wh/m^2",
            "W m-2",
            step_seconds = 10800
        )$value,
        100
    )
    expect_equal(
        physical_units__convert_checked(
            100,
            "W m-2",
            "Wh/m^2",
            step_seconds = 10800
        )$value,
        300
    )
    # Pure energy conversion does not require step_seconds
    j_to_wh <- physical_units__convert_checked(360000, "J m-2", "Wh/m^2")
    expect_true(j_to_wh$ok)
    expect_equal(j_to_wh$value, 100)

    expect_false(
        physical_units__convert_checked(0.0036, "m", "kg m-2 s-1")$ok
    )
    expect_equal(
        physical_units__convert_checked(
            0.0036,
            "m",
            "kg m-2 s-1",
            step_seconds = 3600
        )$value,
        0.001
    )
    expect_equal(
        physical_units__convert_checked(1e-3, "kg m-2 s-1", "mm d-1")$value,
        86.4
    )
    expect_equal(
        physical_units__convert_checked(
            86.4,
            "mm d-1",
            "mm",
            step_seconds = 3600
        )$value,
        3.6
    )
})

test_that("dimensionless unit '1' is disambiguated strictly by variable or quantity", {
    huss_conv <- physical_units__convert_checked(
        0.012,
        "1",
        "kg/kg",
        variable = "huss"
    )
    expect_true(huss_conv$ok)
    expect_equal(huss_conv$value, 0.012)

    expect_false(
        physical_units__convert_checked(0.012, "1", "%", variable = "huss")$ok
    )
    expect_false(
        physical_units__convert_checked(0.5, "1", "%", variable = "hurs")$ok
    )
    expect_false(
        physical_units__convert_checked(0.5, "1", "%")$ok
    )

    clt_to_pct <- physical_units__convert_checked(
        0.4,
        "1",
        "%",
        variable = "clt"
    )
    expect_true(clt_to_pct$ok)
    expect_equal(clt_to_pct$value, 40)

    clt_to_frac <- physical_units__convert_checked(
        40,
        "%",
        "1",
        quantity = "fraction"
    )
    expect_true(clt_to_frac$ok)
    expect_equal(clt_to_frac$value, 0.4)
})

test_that("domain conversions preserve leap days, refuse clt magnitude guessing, and enforce physical bounds", {
    leap_times <- seq(
        as.POSIXct("2000-02-28 00:00:00", tz = "UTC"),
        as.POSIXct("2000-03-01 23:00:00", tz = "UTC"),
        by = "hour"
    )
    expect_equal(length(leap_times), 72L)

    make_raw <- function(val, units) {
        list(
            data = data.table::data.table(
                utc_time = leap_times,
                value = rep(val, length(leap_times)),
                grid_lat = 1.25,
                grid_lon = 103.75,
                grid_dist_km = 5
            ),
            units = units
        )
    }

    raw <- list(
        tas = make_raw(27, "degree_Celsius"),
        tdps = make_raw(22, "degC"),
        ps = make_raw(1013.25, "millibar"),
        uas = make_raw(3, "m s**-1"),
        vas = make_raw(4, "m/s"),
        rsds = make_raw(1800000, "J m**-2"),
        fdir = make_raw(720000, "J m-2"),
        clt = make_raw(0.4, "%"),
        pr = make_raw(0.0036, "m")
    )
    canonical <- era__canonical_hourly(
        raw,
        c("tas", "tdps", "ps", "uas", "vas", "rsds", "rsdsdiff", "clt", "pr")
    )
    expect_equal(nrow(canonical$data), 71L)
    expect_equal(
        sum(
            format(canonical$data$utc_time, "%Y-%m-%d", tz = "UTC") ==
                "2000-02-29"
        ),
        24L
    )
    expect_equal(canonical$data$tas[[1L]], 300.15)
    expect_equal(canonical$data$ps[[1L]], 101325)
    expect_equal(canonical$data$rsds[[1L]], 500)
    expect_equal(canonical$data$rsdsdiff[[1L]], 300)
    expect_equal(canonical$data$clt[[1L]], 0.4)
    expect_equal(canonical$data$pr[[1L]], 1e-3)

    bundle <- list(
        data = data.table::data.table(
            utc_time = leap_times,
            tas = 25,
            tdps = 20,
            ps = 1010,
            uas = 2,
            vas = 1,
            rsds = 500,
            fdir = 200,
            rlds = 350,
            clt = 0.5,
            pr = 1.5
        ),
        units = c(
            tas = "degC",
            tdps = "degC",
            ps = "millibar",
            uas = "m s**-1",
            vas = "m/s",
            rsds = "Wh/m^2",
            fdir = "W/m2",
            rlds = "J m-2",
            clt = "fraction",
            pr = "kg m-2"
        ),
        grid = list(latitude = 1.25, longitude = 103.75),
        interval_seconds = 3600
    )
    normalized <- era_epw__normalize(bundle)
    expect_equal(nrow(normalized$data), 72L)
    expect_equal(
        sum(
            format(normalized$data$utc_time, "%Y-%m-%d", tz = "UTC") ==
                "2000-02-29"
        ),
        24L
    )
    expect_equal(normalized$data$tas[[1L]], 298.15)
    expect_equal(normalized$data$ps[[1L]], 101000)
    expect_equal(normalized$data$rlds[[1L]], 350 / 3600)
    expect_equal(normalized$data$clt[[1L]], 0.5)
    expect_equal(normalized$data$pr[[1L]], 1.5)

    bad_pr_bundle <- bundle
    bad_pr_bundle$units[["pr"]] <- "kg m-2 s-1"
    expect_error(era_epw__normalize(bad_pr_bundle), "preceding-hour depth")

    re_clt_pct <- reanalysis_read__convert(0.4, "%", "clt")
    expect_equal(re_clt_pct$value, 0.4)
    expect_identical(re_clt_pct$units, "%")
    re_clt_frac <- reanalysis_read__convert(0.4, "(0 - 1)", "clt")
    expect_equal(re_clt_frac$value, 40)
    expect_error(
        reanalysis_read__convert(280, "bad_unit", "tas"),
        "Unknown temperature units"
    )
    expect_error(
        reanalysis_read__convert(100, "bad_unit", "foo"),
        "Unsupported raw variable"
    )
})

test_that("original_morphing__total_sky_cover converts clt fraction to percent when change_factor is FALSE", {
    data_epw <- data.table::data.table(
        datetime = as.POSIXct("2001-01-15 12:00:00", tz = "UTC"),
        year = 2001L,
        month = 1L,
        day = 15L,
        hour = 12L,
        minute = 60L,
        total_sky_cover = 2L
    )
    mean_frac <- data.table::data.table(
        activity_drs = "ScenarioMIP",
        institution_id = "inst",
        source_id = "model",
        experiment_id = "ssp585",
        member_id = "r1i1p1f1",
        table_id = "Amon",
        lon = 0,
        lat = 0,
        interval = factor("future"),
        month = 1L,
        units = "fraction",
        value = 0.6
    )
    aligned <- original_morphing__align_units(
        data.table::copy(mean_frac),
        "%",
        variable = "clt"
    )
    expect_equal(aligned$value, 60)
    expect_identical(aligned$units, "%")

    morphed <- original_morphing__total_sky_cover(
        data_epw,
        context = NULL,
        data_mean = aligned,
        change_factor = FALSE
    )
    expect_equal(morphed$total_sky_cover, 6L)
})

test_that("domain 4 callers handle huss 1==kg/kg, millibar, and invalid units cleanly", {
    expect_equal(
        weather__normalize_climate_units(
            data.table::data.table(
                variable_id = "tas",
                value = c(273.15, 25),
                units = c("kelvin", "\u00b0C"),
                frequency = "day"
            ),
            name = "test_source",
            expected_frequency = "day",
            target_units = c(tas = "degC")
        )$value,
        c(0, 25)
    )
    expect_equal(
        morpher__humidity_input_si(c(0.015, 0.02), c("1", "kg kg-1"), "huss"),
        c(0.015, 0.02)
    )
    expect_equal(
        morpher__humidity_input_si(1013.25, "millibar", "ps"),
        101325
    )
    expect_error(
        morpher__humidity_input_si(0.5, "%", "huss"),
        class = "epwshiftr_hurs_derivation_error"
    )

    clim <- data.table::data.table(
        variable_id = c("tas", "huss", "ps", "clt"),
        value = c(300, 0.012, 1000, 0.4),
        units = c("K", "1", "mbar", "fraction"),
        frequency = "day"
    )
    norm <- weather__normalize_climate_units(
        clim,
        name = "clim",
        expected_frequency = "day",
        target_units = c(tas = "degC", huss = "kg/kg", ps = "Pa", clt = "%")
    )
    expect_equal(norm[variable_id == "tas", value], 26.85)
    expect_equal(norm[variable_id == "huss", value], 0.012)
    expect_equal(norm[variable_id == "ps", value], 100000)
    expect_equal(norm[variable_id == "clt", value], 40)
})

# vim: fdm=marker :
