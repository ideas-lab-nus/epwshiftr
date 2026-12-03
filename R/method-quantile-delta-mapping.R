#' @include signal-adjustment.R calendar.R distribution.R
NULL

# Quantile Delta Mapping follows the original precipitation formulation and
# its appendix describing the additive form for interval variables.
QDM_REFERENCES <- c(
    "https://doi.org/10.1175/JCLI-D-14-00754.1"
)

# Cannon et al. treat precipitation below 0.05 mm/day as censored dry values.
# CMIP6 daily precipitation flux uses the equivalent kg m-2 s-1 value.
QDM_PR_DRY_THRESHOLD <- 0.05 / 86400

# The publication directly supports precipitation and the additive
# interval-variable form exemplified by temperature. Other variable defaults
# remain explicitly experimental package extensions.
QDM_PUBLISHED_VARIABLES <- c("pr", "tas")
QDM_EXPERIMENTAL_VARIABLES <- c(
    "hurs",
    "psl",
    "rlds",
    "sfcWind",
    "tasmin",
    "tasmax"
)

# Construct one tunable QDM settings record. The 91-day seasonal window
# represents the published three-month pool, while the odd 31-year future
# window gives a symmetric discrete-year implementation of its 30-year window.
# qdm__default_settings {{{
qdm__default_settings <- function(
    bounds,
    trend_preservation = c("absolute", "relative"),
    distribution_model = c("continuous", "precipitation_censored"),
    dry_threshold = 0
) {
    trend_preservation <- match.arg(trend_preservation)
    distribution_model <- match.arg(distribution_model)
    list(
        trend_preservation = trend_preservation,
        seasonal_window_days = 91L,
        future_window_years = 31L,
        target_year_days = 365L,
        min_samples = 10L,
        bounds = bounds,
        distribution_model = distribution_model,
        dry_threshold = dry_threshold,
        random_seed = 1L
    )
}
# }}}

# Build method-evidence-aware variable profiles without attributing
# implementation-selected transformations to the QDM publication.
# qdm__profiles {{{
qdm__profiles <- function() {
    settings <- list(
        pr = qdm__default_settings(
            c(0, Inf),
            "relative",
            "precipitation_censored",
            QDM_PR_DRY_THRESHOLD
        ),
        tas = qdm__default_settings(c(-Inf, Inf), "absolute"),
        hurs = qdm__default_settings(c(0, 100), "absolute"),
        psl = qdm__default_settings(c(0, Inf), "absolute"),
        rlds = qdm__default_settings(c(0, Inf), "absolute"),
        sfcWind = qdm__default_settings(c(0, Inf), "absolute"),
        tasmin = qdm__default_settings(c(-Inf, Inf), "absolute"),
        tasmax = qdm__default_settings(c(-Inf, Inf), "absolute")
    )
    signal__build_profiles(
        settings_by_variable = settings,
        published_variables = QDM_PUBLISHED_VARIABLES,
        references = QDM_REFERENCES,
        method = "quantile_delta_mapping",
        output_role = "model_future",
        evidence_mode = "by_variable",
        metadata_fn = function(variable, published) {
            list(
                default_source = if (published) {
                    "method_literature"
                } else {
                    "package_implementation"
                }
            )
        }
    )
}
# }}}

# Validate all tunable QDM settings at the signal-kernel boundary.
# qdm__settings {{{
qdm__settings <- function(settings) {
    expected <- c(
        "trend_preservation",
        "seasonal_window_days",
        "future_window_years",
        "target_year_days",
        "min_samples",
        "bounds",
        "distribution_model",
        "dry_threshold",
        "random_seed"
    )
    resolved <- signal__resolve_settings(
        settings,
        expected,
        "Quantile Delta Mapping"
    )
    checkmate::assert_choice(
        resolved$trend_preservation,
        c("absolute", "relative")
    )
    resolved$seasonal_window_days <- signal__integer_setting(
        resolved$seasonal_window_days,
        "seasonal_window_days",
        lower = 1L
    )
    resolved$future_window_years <- signal__integer_setting(
        resolved$future_window_years,
        "future_window_years",
        lower = 1L
    )
    resolved$target_year_days <- signal__integer_setting(
        resolved$target_year_days,
        "target_year_days",
        lower = 3L
    )
    resolved$min_samples <- signal__integer_setting(
        resolved$min_samples,
        "min_samples",
        lower = 2L
    )
    daily__window_spec(
        resolved$seasonal_window_days,
        resolved$target_year_days
    )
    if (resolved$future_window_years %% 2L != 1L) {
        cli::cli_abort(
            "Quantile Delta Mapping requires an odd `future_window_years` for a symmetric centered window."
        )
    }
    signal__ordered_bounds(
        resolved$bounds,
        "Quantile Delta Mapping bounds must be ordered from lower to upper."
    )
    checkmate::assert_choice(
        resolved$distribution_model,
        c("continuous", "precipitation_censored")
    )
    checkmate::assert_number(
        resolved$dry_threshold,
        lower = 0,
        finite = TRUE
    )
    if (
        identical(
            resolved$distribution_model,
            "precipitation_censored"
        ) &&
            resolved$dry_threshold <= 0
    ) {
        cli::cli_abort(
            "Censored-precipitation Quantile Delta Mapping requires a positive `dry_threshold`."
        )
    }
    if (
        identical(
            resolved$distribution_model,
            "precipitation_censored"
        ) &&
            !identical(resolved$trend_preservation, "relative")
    ) {
        cli::cli_abort(
            "Censored-precipitation Quantile Delta Mapping requires relative trend preservation."
        )
    }
    resolved$random_seed <- signal__random_seed(resolved$random_seed)
    resolved
}
# }}}

# Select a symmetric discrete-year window around one projected row. Seasonal
# filtering is applied separately on the calendar-neutral annual phase.
# qdm__future_year_window {{{
qdm__future_year_window <- function(year, center, width) {
    half_width <- width %/% 2L
    year >= center - half_width & year <= center + half_width
}
# }}}

# Preprocess each role once so a source row receives one reproducible censored
# value even when it contributes to several overlapping QDM windows.
# qdm__prepared_values {{{
qdm__prepared_values <- function(series, resolved, key, variable) {
    if (
        !identical(
            resolved$distribution_model,
            "precipitation_censored"
        )
    ) {
        return(list(
            values = lapply(series, `[[`, "value"),
            precipitation = NULL
        ))
    }

    randomized <- signal__randomize_threshold_values(
        series,
        resolved$random_seed,
        key,
        variable,
        resolved$dry_threshold,
        inclusive = TRUE
    )
    list(
        values = randomized$values,
        precipitation = list(
            input_censored_values = randomized$counts,
            random_seed = resolved$random_seed,
            effective_seeds = randomized$seeds,
            random_generator = "park_miller_16807",
            dry_threshold = resolved$dry_threshold
        )
    )
}
# }}}

# Apply the Cannon et al. QDM equations at one future value. The future CDF
# supplies p, then observed and historical quantiles at p define the absolute
# delta or relative ratio transferred to the observed quantile.
# qdm__map_value {{{
qdm__map_value <- function(
    observed,
    historical,
    future_sample,
    future_value,
    trend_preservation
) {
    future_cdf <- quantile__empirical_cdf(
        future_sample,
        future_value
    )
    probability <- future_cdf$probability
    historical_quantile <- quantile__inverse_cdf(
        historical,
        probability
    )
    observed_quantile <- quantile__inverse_cdf(
        observed,
        probability
    )
    if (identical(trend_preservation, "absolute")) {
        change <- future_value - historical_quantile
        adjusted <- observed_quantile + change
    } else {
        if (historical_quantile == 0) {
            cli::cli_abort(
                "Relative Quantile Delta Mapping encountered a zero historical-model quantile."
            )
        }
        change <- future_value / historical_quantile
        adjusted <- observed_quantile * change
    }
    list(
        value = adjusted,
        probability = probability,
        change = change,
        future_lower_tail = future_cdf$lower_tail,
        future_upper_tail = future_cdf$upper_tail,
        tied_observed_values = length(observed) -
            collapse::fnunique(observed),
        tied_historical_values = length(historical) -
            collapse::fnunique(historical),
        tied_future_values = future_cdf$tied_sample_values
    )
}
# }}}

# Summarize window coverage and transfer behavior without retaining one
# provenance record for every adjusted day.
# qdm__diagnostics {{{
qdm__diagnostics <- function(
    observed_samples,
    historical_samples,
    future_samples,
    future_year_counts,
    probability,
    change,
    future_lower_tail,
    future_upper_tail,
    tied_observed,
    tied_historical,
    tied_future,
    clipped,
    precipitation
) {
    diagnostics <- list(
        observed_window_samples = signal__sample_summary(observed_samples),
        historical_window_samples = signal__sample_summary(
            historical_samples
        ),
        future_window_samples = signal__sample_summary(future_samples),
        future_window_years = signal__sample_summary(future_year_counts),
        mapped_probability_range = range(probability),
        transferred_change_range = range(change),
        future_lower_tail_values = sum(future_lower_tail),
        future_upper_tail_values = sum(future_upper_tail),
        tied_observed_values = sum(tied_observed),
        tied_historical_values = sum(tied_historical),
        tied_future_values = sum(tied_future),
        zero_historical_quantiles = 0L,
        clipped_values = clipped
    )
    if (!is.null(precipitation)) {
        diagnostics$precipitation <- precipitation
    }
    diagnostics
}
# }}}

# Evaluate R's type-7 linear inverse empirical CDF directly on a pre-sorted
# finite sample so repeated phase evaluations avoid re-sorting calibration data.
# qdm__inverse_cdf_sorted {{{
qdm__inverse_cdf_sorted <- function(sorted_sample, probability) {
    n <- length(sorted_sample)
    if (n == 1L) {
        return(rep.int(sorted_sample[[1L]], length(probability)))
    }
    index <- 1 + (n - 1) * probability
    lo <- floor(index)
    hi <- ceiling(index)
    qs <- sorted_sample[lo]
    interp <- which(index > lo)
    if (length(interp)) {
        h <- index[interp] - lo[interp]
        qs[interp] <- (1 - h) * qs[interp] + h * sorted_sample[hi[interp]]
    }
    qs
}
# }}}

# Apply seasonal and future-period windows independently at each projected day
# while retaining the future-model sequence as the adjusted output backbone.
# qdm__adjust_values {{{
qdm__adjust_values <- function(series, resolved, key, variable) {
    observed <- series$observed_reference
    historical <- series$model_historical
    future <- series$model_future
    prepared <- qdm__prepared_values(series, resolved, key, variable)
    observed_value <- as.numeric(prepared$values$observed_reference)
    historical_value <- as.numeric(prepared$values$model_historical)
    future_value <- as.numeric(prepared$values$model_future)
    n_future <- nrow(future)
    observed_samples <- historical_samples <- future_samples <-
        future_year_counts <- integer(n_future)
    probability <- change <- adjusted <- numeric(n_future)
    future_lower_tail <- future_upper_tail <- logical(n_future)
    tied_observed <- tied_historical <- tied_future <- integer(n_future)

    observed_phase <- daily__check_phase(observed[["annual_phase"]])
    historical_phase <- daily__check_phase(historical[["annual_phase"]])
    future_phase <- daily__check_phase(future[["annual_phase"]])
    future_cf_year <- future[["cf_year"]]
    spec <- daily__window_spec(
        resolved$seasonal_window_days,
        resolved$target_year_days
    )
    half_width_tol <- spec$half_width + 8 * .Machine$double.eps
    is_full_cycle <- isTRUE(spec$full_cycle)
    is_absolute <- identical(resolved$trend_preservation, "absolute")
    year_half_width <- resolved$future_window_years %/% 2L

    obs_ord <- collapse::radixorder(observed_value)
    obs_s_val <- observed_value[obs_ord]
    obs_s_phase <- observed_phase[obs_ord]

    hist_ord <- collapse::radixorder(historical_value)
    hist_s_val <- historical_value[hist_ord]
    hist_s_phase <- historical_phase[hist_ord]

    fut_ord <- collapse::radixorder(future_value)
    fut_s_val <- future_value[fut_ord]
    fut_s_phase <- future_phase[fut_ord]
    fut_s_years <- future_cf_year[fut_ord]

    if (is_full_cycle) {
        phase_groups <- list(seq_len(n_future))
        unique_phases <- future_phase[[1L]]
    } else {
        phase_grp <- collapse::GRP(
            future_phase,
            sort = FALSE,
            return.groups = TRUE,
            return.order = FALSE
        )
        unique_phases <- phase_grp$groups[[1L]]
        phase_groups <- collapse::gsplit(
            seq_len(n_future),
            phase_grp,
            use.g.names = FALSE
        )
        u_obs_phase <- collapse::funique(obs_s_phase)
        obs_phase_id <- collapse::fmatch(obs_s_phase, u_obs_phase)
        u_hist_phase <- collapse::funique(hist_s_phase)
        hist_phase_id <- collapse::fmatch(hist_s_phase, u_hist_phase)
        u_fut_phase <- collapse::funique(fut_s_phase)
        fut_phase_id <- collapse::fmatch(fut_s_phase, u_fut_phase)
    }

    for (g in seq_along(phase_groups)) {
        idx_phase <- phase_groups[[g]]
        if (is_full_cycle) {
            obs_sorted <- obs_s_val
            hist_sorted <- hist_s_val
            s_vals <- fut_s_val
            s_years <- fut_s_years
        } else {
            center_phase <- unique_phases[[g]]
            obs_keep <- (daily__phase_distance(u_obs_phase, center_phase) <=
                half_width_tol)[obs_phase_id]
            hist_keep <- (daily__phase_distance(u_hist_phase, center_phase) <=
                half_width_tol)[hist_phase_id]
            fut_keep <- (daily__phase_distance(u_fut_phase, center_phase) <=
                half_width_tol)[fut_phase_id]
            obs_sorted <- obs_s_val[obs_keep]
            hist_sorted <- hist_s_val[hist_keep]
            s_vals <- fut_s_val[fut_keep]
            s_years <- fut_s_years[fut_keep]
        }

        n_obs <- length(obs_sorted)
        n_hist <- length(hist_sorted)
        if (n_obs < resolved$min_samples || n_hist < resolved$min_samples) {
            cli::cli_abort(
                "Quantile Delta Mapping future row {idx_phase[[1L]]} has fewer than {resolved$min_samples} observed, historical, or future values in its seasonal and future-period windows."
            )
        }

        tied_obs <- if (n_obs <= 1L) {
            0L
        } else {
            sum(obs_sorted[-1L] == obs_sorted[-n_obs])
        }
        tied_hist <- if (n_hist <= 1L) {
            0L
        } else {
            sum(hist_sorted[-1L] == hist_sorted[-n_hist])
        }

        fs_present_years <- collapse::funique(s_years)
        yr_rng <- collapse::frange(fs_present_years, na.rm = FALSE)
        min_fs_yr <- yr_rng[[1L]]
        max_fs_yr <- yr_rng[[2L]]
        fs_has_ties <- length(s_vals) > 1L &&
            any(s_vals[-1L] == s_vals[-length(s_vals)])

        yr_phase <- future_cf_year[idx_phase]
        eff_lo <- pmax(min_fs_yr, yr_phase - year_half_width)
        eff_hi <- pmin(max_fs_yr, yr_phase + year_half_width)
        n_phase <- length(idx_phase)
        phase_prob <- numeric(n_phase)
        phase_fut_samples <- integer(n_phase)
        phase_fut_years <- integer(n_phase)
        phase_tied_fut <- integer(n_phase)

        win_grp <- collapse::GRP(
            list(eff_lo, eff_hi),
            sort = FALSE,
            return.groups = FALSE,
            return.order = FALSE
        )
        win_groups <- if (win_grp$N.groups == 1L) {
            list(seq_len(n_phase))
        } else {
            collapse::gsplit(seq_len(n_phase), win_grp, use.g.names = FALSE)
        }

        for (w in seq_along(win_groups)) {
            sub_pos <- win_groups[[w]]
            first_sub <- sub_pos[[1L]]
            lo_w <- eff_lo[[first_sub]]
            hi_w <- eff_hi[[first_sub]]
            if (lo_w == min_fs_yr && hi_w == max_fs_yr) {
                sub_vals <- s_vals
                yr_count <- length(fs_present_years)
            } else {
                in_yr <- s_years >= lo_w & s_years <= hi_w
                sub_vals <- s_vals[in_yr]
                yr_count <- sum(
                    fs_present_years >= lo_w & fs_present_years <= hi_w
                )
            }
            n_fut <- length(sub_vals)
            if (n_fut < resolved$min_samples) {
                cli::cli_abort(
                    "Quantile Delta Mapping future row {idx_phase[[first_sub]]} has fewer than {resolved$min_samples} observed, historical, or future values in its seasonal and future-period windows."
                )
            }
            tied_fut <- if (!fs_has_ties || n_fut <= 1L) {
                0L
            } else {
                sum(sub_vals[-1L] == sub_vals[-n_fut])
            }
            f_vals <- future_value[idx_phase[sub_pos]]
            end_rank <- findInterval(f_vals, sub_vals, left.open = FALSE)
            if (tied_fut == 0L) {
                average_rank <- as.numeric(end_rank)
            } else {
                start_rank <- findInterval(
                    f_vals,
                    sub_vals,
                    left.open = TRUE
                ) +
                    1L
                average_rank <- (start_rank + end_rank) / 2
            }
            phase_prob[sub_pos] <- if (n_fut == 1L) {
                rep.int(0.5, length(f_vals))
            } else {
                (average_rank - 1) / (n_fut - 1)
            }
            phase_fut_samples[sub_pos] <- n_fut
            phase_fut_years[sub_pos] <- yr_count
            phase_tied_fut[sub_pos] <- tied_fut
        }

        hist_q <- qdm__inverse_cdf_sorted(hist_sorted, phase_prob)
        obs_q <- qdm__inverse_cdf_sorted(obs_sorted, phase_prob)
        f_phase <- future_value[idx_phase]
        if (is_absolute) {
            chg <- f_phase - hist_q
            adj <- obs_q + chg
        } else {
            if (any(hist_q == 0)) {
                cli::cli_abort(
                    "Relative Quantile Delta Mapping encountered a zero historical-model quantile."
                )
            }
            chg <- f_phase / hist_q
            adj <- obs_q * chg
        }

        observed_samples[idx_phase] <- n_obs
        historical_samples[idx_phase] <- n_hist
        future_samples[idx_phase] <- phase_fut_samples
        future_year_counts[idx_phase] <- phase_fut_years
        adjusted[idx_phase] <- adj
        probability[idx_phase] <- phase_prob
        change[idx_phase] <- chg
        tied_observed[idx_phase] <- tied_obs
        tied_historical[idx_phase] <- tied_hist
        tied_future[idx_phase] <- phase_tied_fut
    }

    if (!is.null(prepared$precipitation)) {
        recensored <- adjusted <= resolved$dry_threshold
        adjusted[recensored] <- 0
        prepared$precipitation$output_censored_values <- sum(recensored)
    }
    bounded_result <- signal__bound_values(adjusted, resolved$bounds)
    bounded <- bounded_result$value
    clipped <- bounded_result$clipped
    list(
        value = bounded,
        diagnostics = qdm__diagnostics(
            observed_samples,
            historical_samples,
            future_samples,
            future_year_counts,
            probability,
            change,
            future_lower_tail,
            future_upper_tail,
            tied_observed,
            tied_historical,
            tied_future,
            clipped,
            prepared$precipitation
        )
    )
}
# }}}

# Execute QDM for one aligned univariate signal group and return the common
# DailyAdjustedSeries contract with resolved settings and provenance.
# qdm__apply_group {{{
qdm__apply_group <- function(inputs, settings, key) {
    resolved <- qdm__settings(settings)
    variable <- names(settings)[[1L]]
    is_censored <- identical(
        resolved$distribution_model,
        "precipitation_censored"
    )
    series <- signal__validate_three_role_inputs(
        inputs,
        variable = variable,
        method = "Quantile Delta Mapping",
        min_value = if (is_censored) 0 else -Inf,
        min_value_message = if (is_censored) {
            "Censored-precipitation Quantile Delta Mapping requires non-negative input values."
        } else {
            NULL
        }
    )
    mapped <- qdm__adjust_values(series, resolved, key, variable)
    future <- series$model_future
    future[["value"]] <- mapped$value

    bias__daily_adjusted_series(
        future,
        output_role = "model_future",
        transformation = "quantile_delta_mapping",
        settings = resolved,
        provenance = list(
            method = "quantile_delta_mapping",
            mapping_type = "nonparametric",
            zero_denominator_policy = "error",
            empirical_conventions = list(
                cdf = "linear_interpolation",
                inverse_cdf = "linear_type_7",
                ties = "average_rank",
                tails = "future_window_support"
            ),
            references = QDM_REFERENCES,
            group_key = key,
            output_backbone = "model_future",
            diagnostics = mapped$diagnostics
        )
    )
}
# }}}

# Construct the reusable QDM signal with explicit daily roles and
# method-evidence-aware variable alternatives.
# qdm__component {{{
qdm__component <- function() {
    signal__three_role_component(
        name = "quantile_delta_mapping_daily",
        label = "Daily Quantile Delta Mapping",
        variables = c(QDM_PUBLISHED_VARIABLES, QDM_EXPERIMENTAL_VARIABLES),
        profiles = qdm__profiles(),
        apply_group = qdm__apply_group,
        validate_options = qdm__settings,
        method_label = "Quantile Delta Mapping",
        output_role = "model_future",
        stochastic = TRUE,
        metadata = list(
            method_family = "bias_adjustment",
            output_contract = "daily_adjusted_series",
            references = QDM_REFERENCES,
            stochastic_operation = "precipitation_censor_randomization",
            mapping_type = "nonparametric",
            zero_denominator_policy = "error",
            empirical_conventions = list(
                cdf = "linear_interpolation",
                inverse_cdf = "linear_type_7",
                ties = "average_rank",
                tails = "future_window_support"
            ),
            window_defaults = list(
                seasonal_days = 91L,
                future_years = 31L,
                future_step_years = 1L
            )
        )
    )
}
# }}}

# Register QDM once so package load and repeated tests share one discoverable
# process-local component.
# qdm__register_component {{{
qdm__register_component <- function() {
    component__register_builtin(qdm__component())
    invisible(NULL)
}
# }}}

# vim: fdm=marker :
