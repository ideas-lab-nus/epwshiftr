test_that("hourly_kqdm_input__canonical_units handles equivalent aliases, empty tables, NA, and factors", {
    tbl <- data.table::data.table(
        variable_id = factor(c("tas", "ps", "huss", "hurs", "sfcWind")),
        units = factor(c("degC", "hPa", "kg kg-1", "percent", "m s-1")),
        value = c(20, 1013.25, 0.01, 50, 4)
    )
    out <- hourly_kqdm_input__canonical_units(
        tbl,
        "observed",
        c("tas", "ps", "huss", "hurs", "sfcWind")
    )
    expect_equal(out$value, c(293.15, 101325, 0.01, 50, 4))
    expect_identical(as.character(out$units), c("K", "Pa", "1", "%", "m/s"))

    empty <- tbl[0L]
    expect_error(
        hourly_kqdm_input__canonical_units(
            empty,
            "observed",
            c("tas", "ps", "hurs", "sfcWind")
        ),
        "input contract"
    )
    expect_identical(
        nrow(hourly_kqdm_input__canonical_units(
            empty,
            "observed",
            character()
        )),
        0L
    )

    na_unit <- data.table::data.table(
        variable_id = "tas",
        units = NA_character_,
        value = 290
    )
    expect_error(
        hourly_kqdm_input__canonical_units(na_unit, "observed", "tas"),
        "unit|Unknown"
    )
})

test_that("hourly_kqdm_input__wind_rows handles agreeing/conflicting/NA duplicates and protects caller", {
    ts <- as.POSIXct("2020-01-01 00:00:00", tz = "UTC") + c(0, 0, 3600)
    agreeing <- data.table::data.table(
        time = c(ts, ts),
        variable_id = c(rep("uas", 3L), rep("vas", 3L)),
        units = "m/s",
        value = c(3, 3, 0, 4, 4, 5)
    )
    agreeing_orig <- data.table::copy(agreeing)
    out <- hourly_kqdm_input__wind_rows(agreeing, "model_future")
    expect_identical(agreeing, agreeing_orig)
    expect_identical(nrow(out), 2L)
    expect_equal(out$value, c(5, 5))

    # Downstream set() must not mutate caller data
    data.table::set(out, j = "value", value = c(99, 99))
    expect_identical(agreeing$value, c(3, 3, 0, 4, 4, 5))

    conflicting <- data.table::copy(agreeing)
    conflicting$value[2L] <- 3.5
    expect_error(
        hourly_kqdm_input__wind_rows(conflicting, "model_future"),
        "conflicting"
    )

    na_dup <- data.table::data.table(
        time = c(ts, ts),
        variable_id = c(rep("uas", 3L), rep("vas", 3L)),
        units = "m/s",
        value = c(NA_real_, NA_real_, 1, 2, 2, 2)
    )
    expect_error(
        hourly_kqdm_input__wind_rows(na_dup, "model_future"),
        "finite numeric values"
    )
})

# vim: fdm=marker :
