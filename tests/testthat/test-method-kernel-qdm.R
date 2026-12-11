# Build one regular-lattice hourly series sampled at noon on every native CF
# day, keeping tests compact while exercising sub-daily calendar metadata.
# kqdm_test__series {{{
kqdm_test__series <- function(
    variable,
    year,
    values,
    calendar = "noleap",
    units = switch(
        variable,
        tas = "K",
        ps = "Pa",
        psl = "Pa",
        hurs = "%",
        sfcWind = "m s-1",
        rsds = "W m-2",
        rsdsdiff = "W m-2",
        rlds = "W m-2",
        "1"
    )
) {
    fields <- cf_time_offset2date(
        seq.int(0L, length(values) - 1L),
        data.frame(year = as.integer(year), month = 1L, day = 1L),
        calendar
    )
    fields$hour <- 12L
    fields$minute <- 0L
    fields$second <- 0
    data.frame(
        variable_id = rep.int(variable, length(values)),
        value = as.numeric(values),
        units = rep.int(units, length(values)),
        frequency = rep.int("hour", length(values)),
        cf_time__coordinates(fields, calendar),
        cf_second_of_day = rep.int(43200, length(values)),
        source_row = seq_along(values),
        stringsAsFactors = FALSE
    )
}
# }}}

# Return a smooth, non-constant annual signal with the exact number of days in
# the requested native calendar.
# kqdm_test__annual_values {{{
kqdm_test__annual_values <- function(year, calendar, offset = 0) {
    day_count <- cf_time__year_days(as.integer(year), calendar)
    phase <- (seq_len(day_count) - 0.5) / day_count
    10 + 2 * sin(2 * pi * phase) + 0.01 * seq_len(day_count) + offset
}
# }}}

# Execute the registered signal contract with a smaller deterministic KDE grid
# so unit tests retain the production algorithm without unnecessary runtime.
# kqdm_test__execute {{{
kqdm_test__execute <- function(
    variable,
    observed,
    historical,
    future,
    overrides = list(),
    warn_experimental = FALSE
) {
    signal_test__execute(
        kqdm__component(),
        variable = variable,
        observed = observed,
        historical = historical,
        future = future,
        overrides = overrides,
        default_overrides = list(grid_points = 512L, min_samples = 10L),
        warn_experimental = warn_experimental
    )
}
# }}}

test_that("hourly kernel QDM transfers additive quantile changes", {
    base <- kqdm_test__annual_values(1991L, "noleap")
    observed <- kqdm_test__series("tas", 2001L, base - 2)
    historical <- kqdm_test__series("tas", 1991L, base)
    future <- kqdm_test__series("tas", 2061L, base + 4)

    execution <- kqdm_test__execute(
        "tas",
        observed,
        historical,
        future
    )
    adjusted <- execution@values[[1L]]

    expect_s7_class(execution, SignalExecutionResult)
    expect_s7_class(adjusted, SubdailyAdjustedSeries)
    expect_equal(adjusted@data$value, future$value - 2, tolerance = 0.02)
    expect_identical(adjusted@data$source_row, future$source_row)
    expect_identical(adjusted@frequency, "hour")
    expect_identical(as.numeric(adjusted@time_step_seconds), 3600)
    expect_identical(adjusted@output_role, "model_future")
    expect_identical(
        adjusted@transformation,
        "kernel_quantile_delta_mapping"
    )
    expect_identical(execution@diagnostics$status, "ok")
})

test_that("hourly kernel QDM transfers multiplicative quantile changes", {
    base <- kqdm_test__annual_values(1991L, "noleap")
    observed <- kqdm_test__series("sfcWind", 2001L, base * 1.5)
    historical <- kqdm_test__series("sfcWind", 1991L, base)
    future <- kqdm_test__series("sfcWind", 2061L, base * 2)

    adjusted <- kqdm_test__execute(
        "sfcWind",
        observed,
        historical,
        future
    )@values[[1L]]

    expect_equal(adjusted@data$value, future$value * 1.5, tolerance = 0.04)
    expect_identical(adjusted@settings$transformation, "multiplicative")
    expect_true(all(adjusted@data$value >= 0))
})

test_that("hourly kernel QDM wraps month windows on native CF calendars", {
    expect_identical(kqdm__window_months(1L), c(12L, 1L, 2L))
    expect_identical(kqdm__window_months(12L), c(11L, 12L, 1L))

    for (calendar in c("360_day", "all_leap")) {
        year <- if (identical(calendar, "all_leap")) 2000L else 2001L
        values <- kqdm_test__annual_values(year, calendar)
        observed <- kqdm_test__series(
            "tas",
            year,
            values,
            calendar
        )
        historical <- kqdm_test__series(
            "tas",
            year - 10L,
            values,
            calendar
        )
        future <- kqdm_test__series(
            "tas",
            year + 60L,
            values,
            calendar
        )
        adjusted <- kqdm_test__execute(
            "tas",
            observed,
            historical,
            future
        )@values[[1L]]

        expect_equal(
            adjusted@data$value,
            values,
            tolerance = 0.02,
            info = calendar
        )
        january <- adjusted@provenance$diagnostics$months
        january <- january[january$center_month == 1L, ]
        expect_identical(january$window_months, "12,1,2", info = calendar)
        expect_identical(
            unique(adjusted@data$cf_calendar),
            calendar,
            info = calendar
        )
    }
})

test_that("hourly kernel QDM records package-selected numerical settings", {
    base <- kqdm_test__annual_values(1991L, "noleap")
    observed <- kqdm_test__series("tas", 2001L, base)
    historical <- kqdm_test__series("tas", 1991L, base)
    future <- kqdm_test__series("tas", 2061L, base + 1)

    execution <- NULL
    expect_warning(
        execution <- kqdm_test__execute(
            "tas",
            observed,
            historical,
            future,
            overrides = list(
                kernel = "epanechnikov",
                bandwidth_method = "nrd",
                bandwidth_adjust = 0.75
            ),
            warn_experimental = TRUE
        ),
        "experimental"
    )
    adjusted <- execution@values[[1L]]
    numerics <- adjusted@provenance$package_selected_numerics

    expect_identical(adjusted@settings$bandwidth_adjust, 0.75)
    expect_identical(adjusted@settings$grid_points, 512L)
    expect_identical(adjusted@settings$kernel, "epanechnikov")
    expect_identical(adjusted@settings$bandwidth_method, "nrd")
    expect_identical(numerics$kernel, "epanechnikov")
    expect_identical(numerics$bandwidth_method, "nrd")
    expect_identical(numerics$bandwidth_adjust, 0.75)
    expect_identical(numerics$grid_points, 512L)
    expect_identical(
        adjusted@provenance$published_method_settings,
        c(
            "kernel_density_cdf",
            "centered_three_month_window",
            "additive"
        )
    )
    expect_equal(nrow(adjusted@provenance$diagnostics$months), 12L)
})

test_that("hourly kernel QDM is deterministic and records clipping", {
    base <- kqdm_test__annual_values(1991L, "noleap") + 30
    observed <- kqdm_test__series("hurs", 2001L, base * 3)
    historical <- kqdm_test__series("hurs", 1991L, base)
    future <- kqdm_test__series("hurs", 2061L, base)

    first <- kqdm_test__execute(
        "hurs",
        observed,
        historical,
        future
    )@values[[1L]]
    second <- kqdm_test__execute(
        "hurs",
        observed,
        historical,
        future
    )@values[[1L]]

    expect_identical(first@data$value, second@data$value)
    expect_true(all(first@data$value <= 100))
    expect_true(first@provenance$diagnostics$clipped_values > 0L)
    expect_equal(
        sum(first@provenance$diagnostics$months$clipped_values),
        first@provenance$diagnostics$clipped_values
    )
    # Persisted mapping rows identify exact CF times and both sides of clipping.
    mapping <- first@provenance$mapping
    expect_identical(mapping$rows$row_index, seq_len(nrow(first@data)))
    expect_equal(mapping$rows$adjusted_value, first@data$value)
    expect_equal(mapping$rows$cf_year, first@data$cf_year)
    expect_equal(
        mapping$rows$bounds_correction,
        mapping$rows$adjusted_value - mapping$rows$unbounded_value
    )
    expect_equal(
        sum(mapping$rows$bounds_correction != 0),
        first@provenance$diagnostics$clipped_values
    )
    expect_equal(mapping, second@provenance$mapping)
    # Re-evaluate the numerical curves without calling the method's mapping
    # helpers. This verifies that the saved products suffice for recalculation.
    for (fit in mapping$distributions) {
        rows <- mapping$rows[mapping$rows$cf_month == fit$center_month]
        p <- stats::approx(
            fit$model_future$x,
            fit$model_future$probability,
            xout = rows$input_value,
            rule = 2,
            ties = "ordered"
        )$y
        observed <- stats::approx(
            fit$observed_reference$inverse_probability,
            fit$observed_reference$inverse_x,
            xout = p,
            rule = 2,
            ties = "ordered"
        )$y
        historical <- stats::approx(
            fit$model_historical$inverse_probability,
            fit$model_historical$inverse_x,
            xout = p,
            rule = 2,
            ties = "ordered"
        )$y
        expect_equal(p, rows$probability)
        expect_equal(observed, rows$observed_quantile)
        expect_equal(historical, rows$historical_quantile)
        expect_equal(
            observed * rows$input_value / historical,
            rows$unbounded_value
        )
        expect_equal(
            pmin(pmax(rows$unbounded_value, 0), 100),
            rows$adjusted_value
        )
    }
})

test_that("hourly kernel QDM rejects invalid numerical settings and retains subdaily role metadata", {
    base <- kqdm_test__annual_values(1991L, "noleap")
    observed <- kqdm_test__series("sfcWind", 2001L, base)
    historical <- kqdm_test__series("sfcWind", 1991L, base)
    future <- kqdm_test__series("sfcWind", 2061L, base)
    boundary <- signal_test__execution_inputs(observed, historical, future)
    settings <- signal_test__profile_settings(kqdm__profiles(), "sfcWind")
    settings$grid_points <- 512L
    settings$min_samples <- 10L

    invalid_grid <- settings
    invalid_grid$grid_points <- 500L
    expect_error(
        kqdm__apply_group(
            boundary$group@inputs,
            list(sfcWind = invalid_grid),
            list(site = "A")
        ),
        "power of two"
    )

    constant <- rep.int(5, length(base))
    expect_error(
        kqdm_test__execute(
            "sfcWind",
            kqdm_test__series("sfcWind", 2001L, constant),
            kqdm_test__series("sfcWind", 1991L, constant),
            kqdm_test__series("sfcWind", 2061L, constant)
        ),
        "at least two distinct values"
    )

    component <- kqdm__component()
    profiles <- component@metadata$signal_profiles
    expect_true(all(vapply(
        component@required_inputs,
        function(requirement) !length(requirement@frequencies),
        logical(1L)
    )))
    expect_identical(
        profiles$tas$metadata$variable_evidence,
        "method_literature"
    )
    expect_identical(
        profiles$psl$metadata$variable_evidence,
        "package_extension"
    )
    expect_identical(profiles$tas$metadata$published_settings, "transformation")
    expect_identical(
        profiles$tas$metadata$published_method$window_months,
        3L
    )
})

test_that("hourly kernel QDM preserves chronological ordering for non-chronological and subset-of-months input", {
    base <- kqdm_test__annual_values(2001L, "noleap")
    obs <- kqdm_test__series("tas", 2001L, base)
    hist <- kqdm_test__series("tas", 1991L, base)
    fut <- kqdm_test__series("tas", 2061L, base + 2)

    # Permute observed rows into reverse-month chronological order while keeping
    # identical underlying samples: window pooling must sort indices chronologically
    rev_idx <- rev(seq_len(nrow(obs)))
    obs_perm <- obs[rev_idx, ]
    res_ordered <- kqdm_test__execute("tas", obs, hist, fut)@values[[1L]]
    res_perm <- kqdm_test__execute("tas", obs_perm, hist, fut)@values[[1L]]
    expect_equal(res_perm@data$value, res_ordered@data$value, tolerance = 1e-12)

    # Subset of months (e.g. Jan, Feb, Dec only -> 3 months)
    keep_m <- obs$cf_month %in% c(1L, 2L, 12L)
    res_sub <- kqdm_test__execute(
        "tas",
        obs[keep_m, ],
        hist[keep_m, ],
        fut[keep_m, ]
    )@values[[1L]]
    expect_identical(nrow(res_sub@data), sum(keep_m))
    expect_true(all(is.finite(res_sub@data$value)))
})

test_that("kqdm__adjust_values handles 0-row model_future cleanly", {
    mk_df <- function(n) {
        data.frame(
            variable_id = rep("tas", n),
            cf_calendar = rep("noleap", n),
            cf_year = rep(2000L, n),
            cf_month = rep(1L, n),
            cf_day = rep(1L, n),
            cf_second_of_day = rep(0, n),
            value = rep(290, n),
            stringsAsFactors = FALSE
        )
    }
    series0 <- list(
        observed_reference = mk_df(10L),
        model_historical = mk_df(10L),
        model_future = mk_df(0L)
    )
    resolved <- kqdm__settings(stats::setNames(
        list(signal__profiles(kqdm__profiles())$tas@settings),
        "tas"
    ))
    out0 <- suppressWarnings(kqdm__adjust_values(series0, resolved))
    expect_identical(out0$value, numeric(0))
    expect_identical(nrow(out0$mapping$rows), 0L)
    expect_identical(out0$diagnostics$clipped_values, 0L)
    expect_identical(
        out0$diagnostics$months,
        list(
            clipped_values = integer(),
            maximum_bounds_correction = numeric()
        )
    )
    expect_identical(
        out0$diagnostics$implementation$support_policy,
        "unbounded"
    )
    expect_identical(
        out0$diagnostics$implementation$boundary_reflections,
        list(observed = 0L, historical = 0L, future = 0L)
    )
})

# Build one multi-hour diurnal radiation series containing realistic ~50% exact
# nighttime zeros and controllable sunrise/daylight fraction across all 12 months.
# kqdm_test__diurnal_radiation {{{
kqdm_test__diurnal_radiation <- function(
    variable,
    year,
    scale = 1,
    zero_floor = 0,
    calendar = "noleap"
) {
    day_count <- cf_time__year_days(as.integer(year), calendar)[[1L]]
    hour_index <- seq.int(0L, day_count * 24L - 1L)
    fields <- cf_time_offset2date(
        hour_index %/% 24L,
        data.frame(year = as.integer(year), month = 1L, day = 1L),
        calendar
    )
    fields$hour <- hour_index %% 24L
    fields$minute <- 0L
    fields$second <- 0
    coords <- cf_time__coordinates(fields, calendar)
    daylight <- pmax(0, sin(pi * (fields$hour - 6) / 12) - zero_floor)
    daylight[daylight < 1e-12] <- 0
    seasonal <- 1 + 0.25 * sin(2 * pi * coords$annual_phase)
    base <- if (identical(variable, "rsdsdiff")) 180 else 650
    twilight <- data.table::fifelse(
        fields$hour %in% c(6L, 18L) & zero_floor <= 0,
        1 + 4 * coords$annual_phase,
        0
    )
    values <- base * scale * daylight * seasonal + twilight
    data.frame(
        variable_id = rep.int(variable, length(hour_index)),
        value = as.numeric(values),
        units = rep.int("W m-2", length(hour_index)),
        frequency = rep.int("hour", length(hour_index)),
        coords,
        cf_second_of_day = as.numeric(fields$hour) * 3600,
        source_row = seq_along(hour_index),
        stringsAsFactors = FALSE
    )
}
# }}}

test_that("hourly kernel QDM bounded lower_reflection handles diurnal radiation with nighttime zeros and matches independent grid recalculation", {
    # Historical has more exact zeros (zero_floor = 0.26, ~58% dark hours) than
    # future (zero_floor = 0, ~46% dark hours with small twilight irradiance),
    # reproducing the real-world regime where unbounded Gaussian tail leakage
    # produces negative historical inverse quantiles for positive twilight
    # future radiation.
    observed <- kqdm_test__diurnal_radiation(
        "rsds",
        2001L,
        scale = 0.95,
        zero_floor = 0.04
    )
    historical <- kqdm_test__diurnal_radiation(
        "rsds",
        1991L,
        scale = 0.92,
        zero_floor = 0.26
    )
    future <- kqdm_test__diurnal_radiation(
        "rsds",
        2061L,
        scale = 1.15,
        zero_floor = 0.00
    )

    expect_gt(mean(observed$value == 0), 0.45)
    expect_gt(mean(historical$value == 0), 0.50)
    expect_gt(mean(future$value == 0), 0.45)

    # Default bounded lower_reflection succeeds cleanly and records diagnostics.
    adjusted <- kqdm_test__execute(
        "rsds",
        observed,
        historical,
        future
    )@values[[1L]]

    expect_identical(adjusted@settings$support_policy, "lower_reflection")
    expect_identical(
        adjusted@provenance$package_selected_numerics$support_policy,
        "lower_reflection"
    )
    expect_identical(
        adjusted@provenance$diagnostics$implementation$support_policy,
        "lower_reflection"
    )
    expect_identical(
        adjusted@provenance$diagnostics$implementation$boundary_reflections,
        list(observed = 12L, historical = 12L, future = 12L)
    )
    months_diag <- adjusted@provenance$diagnostics$months
    expect_true(all(months_diag$observed_boundary == "lower"))
    expect_true(all(months_diag$historical_boundary == "lower"))
    expect_true(all(months_diag$future_boundary == "lower"))
    expect_true(all(months_diag$observed_zero_fraction > 0.45))
    expect_true(all(months_diag$historical_zero_fraction > 0.50))
    expect_true(all(months_diag$future_zero_fraction > 0.45))

    # Exact nighttime zeros stay zero; every positive future hour maps positive.
    zero_mask <- future$value == 0
    expect_true(all(adjusted@data$value[zero_mask] == 0))
    expect_true(all(adjusted@data$value[!zero_mask] > 0))
    expect_true(all(is.finite(adjusted@data$value)))
    expect_identical(adjusted@provenance$diagnostics$clipped_values, 0L)

    # Verify saved CDF grids are non-negative, bandwidth uses unreflected
    # samples, and independent stats::approx() matches mapping rows exactly.
    mapping <- adjusted@provenance$mapping
    tol <- sqrt(.Machine$double.eps)
    for (fit in mapping$distributions) {
        for (role in c(
            "observed_reference",
            "model_historical",
            "model_future"
        )) {
            dist <- fit[[role]]
            expect_identical(dist$summary$support_policy, "lower_reflection")
            expect_identical(dist$summary$boundary_applied, "lower")
            expect_equal(dist$summary$density_support[[1L]], 0)
            expect_equal(dist$x[[1L]], 0)
            expect_equal(dist$probability[[1L]], 0)
            expect_equal(dist$probability[[length(dist$probability)]], 1)
        }
        # Confirm bandwidth was computed on original unreflected window samples.
        win_m <- fit$window_months
        fut_win_vals <- future$value[future$cf_month %in% win_m]
        expect_equal(
            fit$model_future$summary$bandwidth,
            stats::bw.nrd0(fut_win_vals),
            tolerance = 1e-12
        )

        # Independent Silverman reflection check: f_refl(x) = f(x) + f(-x) on [0, to].
        bw_ref <- stats::bw.nrd0(fut_win_vals)
        to_ref <- max(fut_win_vals) + 3 * bw_ref
        d_full <- stats::density(
            fut_win_vals,
            bw = bw_ref,
            n = 2048L,
            from = -to_ref,
            to = to_ref
        )
        xg <- fit$model_future$x
        yg <- stats::approx(d_full$x, d_full$y, xout = xg, rule = 2)$y +
            stats::approx(d_full$x, d_full$y, xout = -xg, rule = 2)$y
        inc <- diff(xg) * (head(yg, -1L) + tail(yg, -1L)) / 2
        cdf_indep <- c(0, cumsum(pmax(inc, 0)))
        cdf_indep <- cdf_indep / cdf_indep[[length(cdf_indep)]]
        expect_lt(max(abs(cdf_indep - fit$model_future$probability)), 2e-4)

        # Independent quantile-mapping evaluation on saved CDF grids.
        rows <- mapping$rows[mapping$rows$cf_month == fit$center_month]
        p <- stats::approx(
            fit$model_future$x,
            fit$model_future$probability,
            xout = rows$input_value,
            rule = 2,
            ties = "ordered"
        )$y
        q_obs <- stats::approx(
            fit$observed_reference$inverse_probability,
            fit$observed_reference$inverse_x,
            xout = p,
            rule = 2,
            ties = "ordered"
        )$y
        q_hist <- stats::approx(
            fit$model_historical$inverse_probability,
            fit$model_historical$inverse_x,
            xout = p,
            rule = 2,
            ties = "ordered"
        )$y
        expect_equal(p, rows$probability)
        expect_equal(q_obs, rows$observed_quantile)
        expect_equal(q_hist, rows$historical_quantile)
        valid <- q_hist > tol
        expected_adj <- numeric(nrow(rows))
        expected_adj[valid] <- q_obs[valid] *
            (rows$input_value[valid] / q_hist[valid])
        expect_equal(expected_adj, rows$adjusted_value)
    }

    # Explicit unbounded Gaussian configuration preserves strict zero-denominator
    # rejection without silent clipping or forged radiation values.
    expect_error(
        kqdm_test__execute(
            "rsds",
            observed,
            historical,
            future,
            overrides = list(support_policy = "unbounded")
        ),
        "positive future value\\(s\\) with a non-positive or near-zero historical-model quantile"
    )
})

test_that("hourly kernel QDM support_policy handles bounded_reflection, inactive bounds, and out-of-bounds guards", {
    # 1. Non-zero-adjacent positive variable (ps around 101325 Pa) does not
    #    activate lower reflection under lower_reflection so grid resolution
    #    stays tightly focused around the sample range.
    base_ps <- 101325 + 400 * sin(2 * pi * seq_len(365L) / 365)
    ps_obs <- kqdm_test__series("ps", 2001L, base_ps - 100)
    ps_hist <- kqdm_test__series("ps", 1991L, base_ps)
    ps_fut <- kqdm_test__series("ps", 2061L, base_ps + 150)
    ps_res <- kqdm_test__execute("ps", ps_obs, ps_hist, ps_fut)@values[[1L]]
    expect_identical(ps_res@settings$support_policy, "lower_reflection")
    expect_identical(
        ps_res@provenance$diagnostics$implementation$boundary_reflections,
        list(observed = 0L, historical = 0L, future = 0L)
    )
    expect_true(all(
        ps_res@provenance$diagnostics$months$future_boundary == "none"
    ))
    expect_gt(
        ps_res@provenance$mapping$distributions[[
            "1"
        ]]$model_future$summary$density_support[[
            1L
        ]],
        99000
    )

    # 2. bounded_reflection reflects upper bound on hurs [0, 100] when samples
    #    approach 100% and rejects out-of-bounds samples explicitly.
    day_seq <- seq_len(365L)
    hurs_vals <- pmin(100, 75 + 25 * abs(sin(2 * pi * day_seq / 365)))
    hurs_obs <- kqdm_test__series("hurs", 2001L, hurs_vals)
    hurs_hist <- kqdm_test__series("hurs", 1991L, hurs_vals)
    hurs_fut <- kqdm_test__series("hurs", 2061L, pmin(100, hurs_vals * 0.98))
    hurs_res <- kqdm_test__execute(
        "hurs",
        hurs_obs,
        hurs_hist,
        hurs_fut,
        overrides = list(support_policy = "bounded_reflection")
    )@values[[1L]]
    expect_identical(hurs_res@settings$support_policy, "bounded_reflection")
    expect_true(all(hurs_res@data$value >= 0 & hurs_res@data$value <= 100))
    expect_true(any(
        hurs_res@provenance$diagnostics$months$observed_boundary %in%
            c("upper", "both")
    ))
    expect_true(all(vapply(
        hurs_res@provenance$mapping$distributions,
        function(fit) {
            fit$observed_reference$summary$density_support[[2L]] <= 100
        },
        logical(1L)
    )))

    # Out-of-bounds sample (> 100) under bounded_reflection must abort loudly.
    hurs_oob <- kqdm_test__series("hurs", 2001L, hurs_vals + 15)
    expect_error(
        kqdm_test__execute(
            "hurs",
            hurs_oob,
            hurs_hist,
            hurs_fut,
            overrides = list(support_policy = "bounded_reflection")
        ),
        "above the declared upper bound"
    )

    # Out-of-bounds negative sample on additive lower-bounded variable aborts.
    neg_ps <- kqdm_test__series(
        "ps",
        2001L,
        c(-5, seq(10, 500, length.out = 364L))
    )
    pos_ps <- kqdm_test__series("ps", 1991L, seq(10, 500, length.out = 365L))
    expect_error(
        kqdm_test__execute(
            "ps",
            neg_ps,
            pos_ps,
            pos_ps,
            overrides = list(support_policy = "lower_reflection")
        ),
        "below the declared lower bound"
    )

    # 3. Invalid support_policy choice is rejected.
    expect_error(
        kqdm_test__execute(
            "ps",
            pos_ps,
            pos_ps,
            pos_ps,
            overrides = list(support_policy = "invalid_mode")
        ),
        "support_policy"
    )
})

# vim: fdm=marker :
