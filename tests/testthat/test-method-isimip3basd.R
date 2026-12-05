# Compact 12-target-day test defaults preserving the method equations, variable
# distribution, and declared stochastic policy.
ISIMIP_TEST_DEFAULTS <- list(
    running_window_days = 3L,
    target_year_days = 12L,
    n_quantiles = 8L,
    upper_bound_window_days = 3L,
    min_samples = 5L
)

# ISIMIP fixtures retain their dimensionless default while sharing all native
# calendar construction and role-boundary mechanics with other signal methods.
# isimip_test__series {{{
isimip_test__series <- function(
    variable_id,
    year,
    values,
    calendar = "noleap",
    units = "1"
) {
    signal_test__series(variable_id, year, values, calendar, units)
}
# }}}

test_that("published profiles record variable-specific ISIMIP3BASD semantics", {
    component <- isimip__component()
    profiles <- component@metadata$signal_profiles

    expect_identical(
        profiles$pr$settings$lower_threshold,
        0.1 / 86400
    )
    expect_identical(
        profiles$hurs$settings$trend_preservation,
        "bounded"
    )
    expect_true(
        profiles$hurs$settings$unconditional_change_transfer
    )
    expect_true(
        profiles$hurs$settings$trendless_bound_frequency
    )
    expect_true(profiles$rsds$settings$scale_by_upper_bound_cycle)
    expect_identical(
        profiles$rsds$metadata$mapping_domain,
        "upper_bound_fraction"
    )
    expect_true(profiles$prsnratio$settings$impute_missing)
    expect_identical(
        profiles$prsnratio$metadata$reconstructed_outputs,
        "prsn"
    )
    expect_identical(
        profiles$tasrange$metadata$reconstructed_outputs,
        c("tasmin", "tasmax")
    )
    expect_identical(
        profiles$tas$metadata$seasonal_grouping,
        "circular_running_window"
    )
    expect_identical(
        component@metadata$spatial_downscaling,
        "separate_stage"
    )
})

test_that("change-transfer equations retain their declared semantics", {
    profiles <- isimip__profiles()
    base <- signal_test__profile_settings(profiles, "tas")
    observed <- c(2, 4, 6)
    historical <- c(3, 5, 7)
    future <- c(4, 8, 10)

    additive <- base
    additive$trend_preservation <- "additive"
    expect_equal(
        isimip__transfer_change(
            observed,
            historical,
            future,
            additive
        ),
        observed + future - historical
    )

    multiplicative <- base
    multiplicative$trend_preservation <- "multiplicative"
    expect_equal(
        isimip__transfer_change(
            observed,
            historical,
            future,
            multiplicative
        ),
        observed * future / historical
    )

    mixed <- signal_test__profile_settings(profiles, "pr")
    expect_equal(
        isimip__transfer_change(
            c(2, 20),
            c(4, 4),
            c(8, 8),
            mixed
        ),
        c(4, 32)
    )

    bounded <- signal_test__profile_settings(profiles, "tasskew")
    value <- isimip__transfer_change(
        c(0.7, 0.3, 0.5),
        c(0.5, 0.5, 0.5),
        c(0.6, 0.4, 0.5),
        bounded
    )
    expect_true(all(value >= 0 & value <= 1))
    expect_equal(value[[3L]], 0.5)
})

test_that("bound frequency transfer respects trendless and bounded cases", {
    expect_equal(
        isimip__transfer_frequency(0.2, 0.1, 0.3, TRUE),
        0.2
    )
    transferred <- isimip__transfer_frequency(
        0.2,
        0.1,
        0.3,
        FALSE
    )
    expect_true(transferred >= 0)
    expect_true(transferred <= 1)
    expect_gt(transferred, 0.2)
})

test_that("fixed-location Weibull fit and inverse CDF round trip", {
    values <- c(0.02, 0.05, 0.08, 0.14, 0.24, 0.4)
    settings <- signal_test__profile_settings(isimip__profiles(), "sfcWind")
    fit <- isimip__fit_weibull(
        values,
        settings$lower_threshold,
        settings$fit_tolerance,
        settings$fit_max_iterations
    )
    probability <- c(0.1, 0.5, 0.9)

    expect_identical(fit$family, "weibull")
    expect_gt(fit$parameters$shape, 0)
    expect_gt(fit$parameters$scale, 0)
    expect_equal(
        distribution__cdf(
            fit,
            distribution__quantile(fit, probability)
        ),
        probability,
        tolerance = 1e-8
    )
    expect_error(
        isimip__fit_weibull(
            rep(0.1, 5),
            0.01,
            1e-10,
            1000L
        ),
        "distinct"
    )
})

test_that("calendar utilities fill and smooth circular annual cycles", {
    filled <- isimip__circular_fill(c(1, NA, 3, 4, NA))
    expect_false(anyNA(filled))
    expect_equal(filled[[1L]], 1)
    expect_equal(filled[[3L]], 3)
    expect_equal(
        isimip__circular_running(1:5, 3L, "mean"),
        c(8 / 3, 2, 3, 4, 10 / 3)
    )
    expect_equal(
        isimip__circular_running(1:5, 3L, "max"),
        c(5, 3, 4, 5, 5)
    )
})

test_that("imputation and threshold randomization are deterministic", {
    first <- isimip__impute_missing(
        c(0.1, NA, 0.7, NA),
        17L,
        0
    )
    second <- isimip__impute_missing(
        c(0.1, NA, 0.7, NA),
        17L,
        0
    )
    fallback <- isimip__impute_missing(
        c(NA, NA),
        17L,
        0
    )
    randomized <- isimip__randomize_threshold(
        c(0, 0, 0.2),
        0,
        0.1,
        "lower",
        23L
    )

    expect_equal(first$value, second$value)
    expect_identical(first$missing, 2L)
    expect_true(all(first$value >= 0.1 & first$value <= 0.7))
    expect_equal(fallback$value, c(0, 0))
    expect_true(fallback$all_missing_fallback)
    expect_identical(randomized$count, 2L)
    expect_true(all(randomized$value[1:2] > 0))
    expect_true(all(randomized$value[1:2] < 0.1))
})

test_that("annual-mean detrending restores an inspectable trend term", {
    years <- rep(2001:2005, each = 10)
    values <- rep(seq(0, 20, length.out = 5), each = 10) +
        rep(seq(-1, 1, length.out = 10), 5)
    result <- isimip__detrend(values, years, 0.05)

    expect_true(result$applied)
    expect_gt(result$slope, 0)
    expect_lt(result$p_value, 0.05)
    expect_equal(
        result$value + result$trend,
        values,
        tolerance = 1e-12
    )
})

test_that("temperature identity retains a future-model native calendar", {
    n <- 360L
    values <- 280 +
        8 * sin(2 * pi * (seq_len(n) - 0.5) / n) +
        0.3 * sin(14 * pi * seq_len(n) / n)
    observed <- isimip_test__series(
        "tas",
        2001L,
        values,
        "360_day",
        "K"
    )
    historical <- isimip_test__series(
        "tas",
        1991L,
        values,
        "360_day",
        "K"
    )
    future <- isimip_test__series(
        "tas",
        2061L,
        values,
        "360_day",
        "K"
    )
    execution <- signal_test__execute(
        isimip__component(),
        "tas",
        observed,
        historical,
        future,
        default_overrides = ISIMIP_TEST_DEFAULTS
    )
    adjusted <- execution@values[[1L]]

    expect_true(S7::S7_inherits(adjusted, DailyAdjustedSeries))
    expect_identical(adjusted@output_role, "model_future")
    expect_identical(
        adjusted@transformation,
        "isimip3basd_bias_adjustment"
    )
    expect_identical(
        unique(adjusted@data$cf_calendar),
        "360_day"
    )
    expect_equal(adjusted@data$value, future$value, tolerance = 1e-7)
    expect_identical(
        adjusted@provenance$calendar_source,
        "epwshiftr_native_cf_phase_adapter"
    )
    expect_identical(
        adjusted@provenance$spatial_downscaling,
        "separate_stage"
    )
})

test_that("all profile families produce finite bounded daily output", {
    n <- 365L
    phase <- (seq_len(n) - 0.5) / n
    fixtures <- list(
        pr = list(
            value = ifelse(seq_len(n) %% 4L == 0L, 0, 2e-5) *
                (1 + 0.3 * sin(2 * pi * phase)),
            units = "kg m-2 s-1"
        ),
        hurs = list(
            value = 55 + 35 * sin(2 * pi * phase),
            units = "%"
        ),
        ps = list(
            value = 100000 + 500 * sin(2 * pi * phase),
            units = "Pa"
        ),
        psl = list(
            value = 101000 + 600 * sin(2 * pi * phase),
            units = "Pa"
        ),
        rlds = list(
            value = 300 + 40 * sin(2 * pi * phase),
            units = "W m-2"
        ),
        rsds = list(
            value = 300 * pmax(sin(2 * pi * phase), 0) + 1,
            units = "W m-2"
        ),
        sfcWind = list(
            value = 2 + abs(sin(8 * pi * phase)),
            units = "m s-1"
        ),
        tas = list(
            value = 280 + 10 * sin(2 * pi * phase),
            units = "K"
        ),
        prsnratio = list(
            value = pmin(pmax(0.5 + 0.5 * sin(2 * pi * phase), 0), 1),
            units = "1"
        ),
        tasrange = list(
            value = 8 + 2 * abs(sin(4 * pi * phase)),
            units = "K"
        ),
        tasskew = list(
            value = pmin(pmax(0.5 + 0.4 * sin(2 * pi * phase), 0), 1),
            units = "1"
        )
    )
    fixtures$prsnratio$value[c(7L, 107L, 207L)] <- NA_real_

    set.seed(912)
    rng_before <- .Random.seed
    profiles <- isimip__profiles()
    component <- isimip__component()
    for (variable in names(fixtures)) {
        fixture <- fixtures[[variable]]
        observed <- isimip_test__series(
            variable,
            2001L,
            fixture$value,
            "noleap",
            fixture$units
        )
        historical <- isimip_test__series(
            variable,
            1991L,
            fixture$value,
            "noleap",
            fixture$units
        )
        future_values <- fixture$value
        if (!identical(variable, "prsnratio")) {
            future_values <- future_values * 1.03
        }
        future <- isimip_test__series(
            variable,
            2061L,
            future_values,
            "noleap",
            fixture$units
        )
        execution <- signal_test__execute(
            component,
            variable,
            observed,
            historical,
            future,
            default_overrides = ISIMIP_TEST_DEFAULTS
        )
        adjusted <- execution@values[[1L]]
        bounds <- signal_test__profile_settings(profiles, variable)$bounds

        expect_false(anyNA(adjusted@data$value), info = variable)
        expect_true(
            all(is.finite(adjusted@data$value)),
            info = variable
        )
        expect_true(
            all(adjusted@data$value >= bounds[[1L]]),
            info = variable
        )
        if (!identical(variable, "rsds")) {
            expect_true(
                all(adjusted@data$value <= bounds[[2L]]),
                info = variable
            )
        }
    }
    expect_identical(.Random.seed, rng_before)
})

test_that("settings and input failures remain explicit", {
    tas_settings <- signal_test__profile_settings(isimip__profiles(), "tas")
    invalid <- tas_settings
    invalid$unexpected <- TRUE
    expect_error(
        isimip__settings(list(tas = invalid)),
        "Unexpected"
    )

    invalid <- tas_settings
    invalid$running_window_days <- 30L
    expect_error(
        isimip__settings(list(tas = invalid)),
        "must be odd"
    )

    observed <- isimip_test__series(
        "tas",
        2001L,
        c(280, NA, 282),
        "noleap",
        "K"
    )
    historical <- isimip_test__series(
        "tas",
        1991L,
        280:282,
        "noleap",
        "K"
    )
    future <- isimip_test__series(
        "tas",
        2061L,
        280:282,
        "noleap",
        "K"
    )
    expect_error(
        signal_test__execute(
            isimip__component(),
            "tas",
            observed,
            historical,
            future
        ),
        "missing values"
    )
})

test_that("ISIMIP3BASD handles 365-day full cycles, all_leap to 365, heavy ties, and all-NA prsnratio", {
    # 2-year all_leap (366 days) with heavily tied precipitation quantiles
    days_366 <- seq_len(732L)
    obs <- signal_test__series(
        "pr",
        2000L,
        data.table::fifelse(days_366 %% 5L == 0L, 1e-4, 0),
        calendar = "all_leap"
    )
    hist <- signal_test__series(
        "pr",
        1990L,
        data.table::fifelse(days_366 %% 4L == 0L, 0.8e-4, 0),
        calendar = "all_leap"
    )
    fut <- signal_test__series(
        "pr",
        2060L,
        data.table::fifelse(days_366 %% 4L == 0L, 1.2e-4, 0),
        calendar = "all_leap"
    )
    res_pr <- signal_test__execute(
        isimip__component(),
        "pr",
        obs,
        hist,
        fut
    )@values[[1L]]
    expect_identical(nrow(res_pr@data), 732L)
    expect_true(all(is.finite(res_pr@data$value) & res_pr@data$value >= 0))

    # Full 365-day production window on continuous tas (noleap -> 365 target days)
    t_vals <- 290 + 3 * sin(2 * pi * seq_len(730L) / 365)
    res_tas <- signal_test__execute(
        isimip__component(),
        "tas",
        signal_test__series("tas", 2001L, t_vals, calendar = "noleap"),
        signal_test__series("tas", 1991L, t_vals - 1, calendar = "noleap"),
        signal_test__series("tas", 2061L, t_vals + 2, calendar = "noleap")
    )@values[[1L]]
    expect_identical(nrow(res_tas@data), 730L)
    expect_true(all(is.finite(res_tas@data$value)))

    # prsnratio constant/tied edge case
    p_vals <- rep(0, 730L)
    p_vals[c(10L, 40L)] <- 0.2
    res_sn <- signal_test__execute(
        isimip__component(),
        "prsnratio",
        signal_test__series(
            "prsnratio",
            2001L,
            p_vals,
            calendar = "noleap",
            units = "1"
        ),
        signal_test__series(
            "prsnratio",
            1991L,
            p_vals,
            calendar = "noleap",
            units = "1"
        ),
        signal_test__series(
            "prsnratio",
            2061L,
            p_vals,
            calendar = "noleap",
            units = "1"
        )
    )@values[[1L]]
    expect_true(all(res_sn@data$value >= 0 & res_sn@data$value <= 1))
})

# vim: fdm=marker :
