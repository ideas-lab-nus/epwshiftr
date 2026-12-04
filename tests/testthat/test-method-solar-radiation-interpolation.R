# Build interval-mean shortwave series with exact native CF coordinates and
# explicit POSIX surrogates for both interval bounds.
# solar_test__series {{{
solar_test__series <- function(
    calendar = "noleap",
    frequency = "3hr",
    variable = "rsds",
    interval_starts = 79 * 86400 + seq.int(21600, 43200, by = 10800),
    coordinate_position = 0.5,
    values = seq.int(300, by = 150, length.out = length(interval_starts)),
    value_offset = 0,
    longitude = 0,
    latitude = 0,
    site_id = "A"
) {
    step <- unname(TEMPORAL_SOURCE_STEPS[[frequency]])
    stopifnot(length(step) == 1L, !is.na(step))
    year_start <- data.frame(year = 2061L, month = 1L, day = 1L)
    absolute_start <- as.numeric(cf_time_date2offset(
        year_start,
        data.frame(year = 1L, month = 1L, day = 1L),
        calendar
    )) *
        86400 +
        interval_starts
    absolute_end <- absolute_start + step
    absolute_sample <- absolute_start + coordinate_position * step
    target <- temporal__target_coordinates(absolute_sample, calendar)
    surrogate_origin <- as.POSIXct("2061-01-01", tz = "UTC")
    time <- surrogate_origin + interval_starts + coordinate_position * step
    time_bound_start <- surrogate_origin + interval_starts
    time_bound_end <- time_bound_start + step

    data.frame(
        site_id = rep.int(site_id, length(interval_starts)),
        source_id = rep.int("example-model", length(interval_starts)),
        experiment_id = rep.int("ssp585", length(interval_starts)),
        variant_label = rep.int("r1i1p1f1", length(interval_starts)),
        table_id = rep.int(frequency, length(interval_starts)),
        period = rep.int("2060s", length(interval_starts)),
        variable_id = rep.int(variable, length(interval_starts)),
        value = as.numeric(values) + value_offset,
        units = rep.int("W m-2", length(interval_starts)),
        frequency = rep.int(frequency, length(interval_starts)),
        time = time,
        time_bound_start = time_bound_start,
        time_bound_end = time_bound_end,
        lon = rep.int(longitude, length(interval_starts)),
        lat = rep.int(latitude, length(interval_starts)),
        target$coordinates,
        stringsAsFactors = FALSE
    )
}
# }}}

# Assemble the two model roles required by the standalone radiation component.
# solar_test__inputs {{{
solar_test__inputs <- function(
    historical = solar_test__series(),
    future = solar_test__series(value_offset = 100),
    observed_reference = NULL
) {
    weather__new_inputs(
        observed_reference = observed_reference,
        model_historical = weather__new_input(
            "model_historical",
            historical
        ),
        model_future = weather__new_input("model_future", future)
    )
}
# }}}

test_that("longwave uses exact clock-hour overlap when source bounds are offset", {
    source <- solar_test__series(
        variable = "rlds",
        interval_starts = c(1800, 12600),
        values = c(100, 300)
    )
    input <- weather__new_input("model_future", source)
    output <- solar__role(
        input,
        "model_future",
        NULL,
        longwave = TRUE
    )$input@source
    expect_equal(output$value, c(100, 100, 200, 300, 300))
    expect_equal(sum(output$value * 3600), 100 * 2.5 * 3600 + 300 * 2.5 * 3600)
    expect_true(all(output$cf_second_of_day %% 3600 == 0))
    expect_equal(output$second_overlap_seconds, c(0, 0, 1800, 0, 0))
})

test_that("solar radiation interpolation conserves every source interval", {
    source <- solar_test__series(value_offset = 100)
    result <- solar__apply(
        solar_test__inputs(future = source),
        context = NULL,
        options = list()
    )
    future <- result@value@model_future@source
    reconstructed <- future[, .(value = mean(value)), by = source_row]

    expect_s7_class(result, WeatherStageResult)
    expect_identical(result@stage, "preprocess")
    expect_identical(result@kind, "hourly_role_inputs")
    expect_identical(result@value@model_future@frequencies, "hour")
    expect_equal(reconstructed$value, source$value, tolerance = 1e-12)
    expect_equal(
        future[, mean(solar_weight), by = source_row]$V1,
        rep.int(1, nrow(source)),
        tolerance = 1e-12
    )
    expect_true(all(future$value >= 0))
    expect_true(all(future$solar_projection >= 0))
    expect_equal(
        as.numeric(
            future$time_bound_end - future$time_bound_start,
            units = "hours"
        ),
        rep.int(1, nrow(future))
    )
    expect_identical(
        future$cf_second_of_day,
        seq.int(23400, 52200, by = 3600)
    )
    expect_true(all(diff(future[source_row == 1L]$solar_projection) > 0))
    expect_lt(
        max(result@diagnostics$solar_radiation_interpolation[[
            "maximum_conservation_error"
        ]]),
        1e-10
    )
    expect_identical(
        result@provenance$conservation_policy,
        "source_interval_mean"
    )
    expect_identical(result@provenance$published_source_frequency, "3hr")
    expect_identical(result@provenance$adapted_source_frequencies, "6hr")
})

test_that("solar radiation interpolation supports all CF calendar boundaries", {
    for (calendar in CF_TIME_CALENDARS) {
        year_days <- cf_time__year_days(2061L, calendar)[[1L]]
        starts <- c(
            year_days * 86400 - 10800,
            year_days * 86400
        )
        source <- solar_test__series(
            calendar = calendar,
            interval_starts = starts,
            values = c(0, 0)
        )
        result <- solar__apply(
            solar_test__inputs(source, source),
            NULL,
            list()
        )
        data <- result@value@model_future@source

        expect_identical(nrow(data), 6L, info = calendar)
        expect_identical(
            data$cf_year,
            c(rep.int(2061L, 3L), rep.int(2062L, 3L)),
            info = calendar
        )
        expect_identical(
            data$cf_second_of_day,
            c(77400, 81000, 84600, 1800, 5400, 9000),
            info = calendar
        )
        expect_identical(data$value, rep.int(0, 6L), info = calendar)
    }
})

test_that("solar radiation interpolation supports six-hourly diffuse flux", {
    starts <- 79 * 86400 + c(21600, 43200)
    source <- solar_test__series(
        frequency = "6hr",
        variable = "rsdsdiff",
        interval_starts = starts,
        coordinate_position = 1,
        values = c(120, 80)
    )
    result <- solar__apply(
        solar_test__inputs(source, source),
        NULL,
        list()
    )
    data <- result@value@model_future@source

    expect_identical(nrow(data), 12L)
    expect_identical(data$variable_id, rep.int("rsdsdiff", 12L))
    expect_equal(data[, mean(value), by = source_row]$V1, source$value)
    expect_identical(
        data$cf_second_of_day,
        seq.int(25200, 64800, by = 3600)
    )
    expect_identical(
        result@value@model_future@metadata$interval_bounds,
        c("time_bound_start", "time_bound_end")
    )
})

test_that("solar radiation interpolation rejects ambiguous interval semantics", {
    missing_bounds <- solar_test__series()
    missing_bounds$time_bound_start <- NULL
    expect_error(
        solar__apply(
            solar_test__inputs(missing_bounds, solar_test__series()),
            NULL,
            list()
        ),
        "missing bounded-radiation"
    )

    negative <- solar_test__series()
    negative$value[[1L]] <- -1
    expect_error(
        solar__apply(
            solar_test__inputs(negative, solar_test__series()),
            NULL,
            list()
        ),
        "finite and non-negative"
    )

    night <- solar_test__series(
        interval_starts = 79 * 86400,
        values = 10
    )
    expect_error(
        solar__apply(solar_test__inputs(night, night), NULL, list()),
        "zero solar projection"
    )

    gap <- solar_test__series()
    gap$time_bound_start[[2L]] <- gap$time_bound_start[[2L]] + 3600
    expect_error(
        solar__apply(
            solar_test__inputs(gap, solar_test__series()),
            NULL,
            list()
        ),
        "bounds do not match|gapped or overlapping"
    )

    shifted <- solar_test__series()
    shifted$time[[2L]] <- shifted$time[[2L]] + 60
    expect_error(
        solar__apply(
            solar_test__inputs(shifted, solar_test__series()),
            NULL,
            list()
        ),
        "gapped or overlapping|coordinate position|time coordinates inconsistent"
    )

    state <- solar_test__series(variable = "tas")
    expect_error(
        solar__apply(solar_test__inputs(state, state), NULL, list()),
        "without supported shortwave"
    )

    expect_error(
        solar__apply(
            solar_test__inputs(),
            NULL,
            list(extrapolate = TRUE)
        ),
        "does not accept component options"
    )
})

test_that("shared solar kernels preserve vector and matrix geometry", {
    expect_equal(solar__radians(c(0, 90, 180)), c(0, pi / 2, pi))
    expect_equal(solar__cos_zenith(0, 0, 0), 1)
    expect_equal(solar__cos_zenith(0, 0, pi / 2), 0, tolerance = 1e-15)

    angle <- matrix(c(0, pi / 2, pi, 3 * pi / 2), nrow = 2L)
    declination <- solar__spencer_declination(angle)
    equation_of_time <- solar__spencer_equation_of_time(angle)
    expect_identical(dim(declination), dim(angle))
    expect_identical(dim(equation_of_time), dim(angle))
    expect_true(all(is.finite(declination)))
    expect_true(all(is.finite(equation_of_time)))
})

test_that("Shared solar geometry helpers handle vectors, leap days, NAs, and zero-length inputs", {
    day <- c(1, 32, 183, 365, 366, NA_real_)
    day_angle <- solar__day_angle(day)
    expect_equal(
        day_angle[1:5],
        2 * pi * (c(1, 32, 183, 365, 366) - 1) / 365,
        tolerance = 0
    )
    expect_true(is.na(day_angle[[6L]]))
    expect_identical(solar__day_angle(numeric()), numeric())

    day_angle_midnight <- solar__day_angle(1, hour = 0)
    expect_equal(day_angle_midnight, -pi / 365, tolerance = 1e-15)

    declination <- solar__spencer_declination(day_angle)
    expect_length(declination, length(day))
    expect_true(all(is.finite(declination[1:5])))
    expect_true(is.na(declination[[6L]]))
    expect_identical(solar__spencer_declination(numeric()), numeric())

    eot_two_term <- solar__two_term_equation_of_time(day_angle)
    expect_equal(
        eot_two_term[1:5],
        -7.659 *
            sin(day_angle[1:5]) +
            9.863 * sin(2 * day_angle[1:5] + 3.5932),
        tolerance = 0
    )
    expect_true(is.na(eot_two_term[[6L]]))
    expect_identical(solar__two_term_equation_of_time(numeric()), numeric())

    hours <- 1:24
    day_80 <- solar__day_angle(rep(80, length(hours)))
    ast_spencer <- solar__apparent_solar_time(
        day_80,
        hours,
        longitude = 77.2,
        timezone = 5.5
    )
    ast_two_term <- solar__apparent_solar_time(
        day_80,
        hours,
        longitude = 77.2,
        timezone = 5.5,
        equation_of_time = "two_term"
    )
    expect_length(ast_spencer, 24L)
    expect_equal(
        ast_spencer - ast_two_term,
        (solar__spencer_equation_of_time(day_80) -
            solar__two_term_equation_of_time(day_80)) /
            60,
        tolerance = 1e-13
    )
    expect_true(is.na(solar__apparent_solar_time(
        NA_real_,
        12,
        longitude = 0,
        timezone = 0
    )))
    expect_identical(
        solar__apparent_solar_time(numeric(), numeric(), 0, 0),
        numeric()
    )

    expect_equal(
        solar__hour_angle(c(6, 12, 18, NA_real_)),
        c(-pi / 2, 0, pi / 2, NA_real_),
        tolerance = 1e-15
    )
    expect_identical(solar__hour_angle(numeric()), numeric())

    cosz_spencer <- solar__midpoint_cos_zenith(
        latitude = rep(28.6, length(hours)),
        longitude = rep(77.2, length(hours)),
        day_of_year = rep(366L, length(hours)),
        hour = hours,
        timezone = 5.5
    )
    cosz_two_term <- solar__midpoint_cos_zenith(
        latitude = rep(28.6, length(hours)),
        longitude = rep(77.2, length(hours)),
        day_of_year = rep(366L, length(hours)),
        hour = hours,
        timezone = 5.5,
        equation_of_time = "two_term"
    )
    expect_length(cosz_spencer, 24L)
    expect_true(all(cosz_spencer >= -1 & cosz_spencer <= 1))
    expect_true(max(cosz_spencer) > 0.5)
    expect_true(min(cosz_spencer) < 0)
    expect_true(max(abs(cosz_spencer - cosz_two_term)) > 0)
    expect_true(is.na(solar__midpoint_cos_zenith(0, 0, NA_real_, 12, 0)))
    expect_identical(
        solar__midpoint_cos_zenith(
            numeric(),
            numeric(),
            integer(),
            numeric(),
            0
        ),
        numeric()
    )
})

# vim: fdm=marker :
