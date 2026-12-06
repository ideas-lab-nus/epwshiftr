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

# Build method-evidence-aware variable profiles without attributing
# implementation-selected transformations to the QDM publication.
# qdm__profiles {{{
qdm__profiles <- function() {
    base <- list(
        trend_preservation = "absolute",
        seasonal_window_days = 91L,
        future_window_years = 31L,
        target_year_days = 365L,
        min_samples = 10L,
        bounds = c(-Inf, Inf),
        distribution_model = "continuous",
        dry_threshold = 0,
        random_seed = 1L
    )
    settings <- signal__profile_settings(
        base,
        list(
            pr = list(
                trend_preservation = "relative",
                bounds = c(0, Inf),
                distribution_model = "precipitation_censored",
                dry_threshold = QDM_PR_DRY_THRESHOLD
            ),
            tas = list(),
            hurs = list(bounds = c(0, 100)),
            psl = list(bounds = c(0, Inf)),
            rlds = list(bounds = c(0, Inf)),
            sfcWind = list(bounds = c(0, Inf)),
            tasmin = list(),
            tasmax = list()
        )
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
    signal__resolve_method_settings(
        settings,
        schema = list(
            trend_preservation = list(
                type = "choice",
                choices = c("absolute", "relative")
            ),
            seasonal_window_days = list(type = "integer", lower = 1L),
            future_window_years = list(type = "integer", lower = 1L),
            target_year_days = list(type = "integer", lower = 3L),
            min_samples = list(type = "integer", lower = 2L),
            bounds = "bounds",
            distribution_model = list(
                type = "choice",
                choices = c("continuous", "precipitation_censored")
            ),
            dry_threshold = list(type = "number", lower = 0),
            random_seed = "random_seed"
        ),
        method_label = "Quantile Delta Mapping",
        daily_windows = "seasonal_window_days",
        check_fn = function(resolved) {
            if (resolved$future_window_years %% 2L != 1L) {
                cli::cli_abort(
                    "Quantile Delta Mapping requires an odd `future_window_years` for a symmetric centered window."
                )
            }
            is_censored <- identical(
                resolved$distribution_model,
                "precipitation_censored"
            )
            if (is_censored && resolved$dry_threshold <= 0) {
                cli::cli_abort(
                    "Censored-precipitation Quantile Delta Mapping requires a positive `dry_threshold`."
                )
            }
            if (
                is_censored &&
                    !identical(resolved$trend_preservation, "relative")
            ) {
                cli::cli_abort(
                    "Censored-precipitation Quantile Delta Mapping requires relative trend preservation."
                )
            }
            resolved
        }
    )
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
    prepared <- signal__prepare_values(
        series = series,
        resolved = resolved,
        mode = "randomize",
        active_model = "precipitation_censored",
        threshold_field = "dry_threshold",
        count_field = "input_censored_values",
        inclusive = TRUE,
        key = key,
        variable = variable,
        threshold_first = FALSE
    )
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

    obs_idx <- signal__phase_index(
        observed_value,
        observed_phase,
        is_full_cycle
    )
    hist_idx <- signal__phase_index(
        historical_value,
        historical_phase,
        is_full_cycle
    )
    fut_idx <- signal__phase_index(
        future_value,
        future_phase,
        is_full_cycle,
        years = future_cf_year
    )
    grouped <- signal__phase_groups(future_phase, is_full_cycle)
    phase_groups <- grouped$groups
    unique_phases <- grouped$unique_phases

    for (g in seq_along(phase_groups)) {
        idx_phase <- phase_groups[[g]]
        if (is_full_cycle) {
            obs_sorted <- obs_idx$values
            hist_sorted <- hist_idx$values
            s_vals <- fut_idx$values
            s_years <- fut_idx$years
        } else {
            center_phase <- unique_phases[[g]]
            obs_sorted <- obs_idx$values[
                signal__phase_mask(obs_idx, center_phase, half_width_tol)
            ]
            hist_sorted <- hist_idx$values[
                signal__phase_mask(hist_idx, center_phase, half_width_tol)
            ]
            fut_keep <- signal__phase_mask(
                fut_idx,
                center_phase,
                half_width_tol
            )
            s_vals <- fut_idx$values[fut_keep]
            s_years <- fut_idx$years[fut_keep]
        }

        n_obs <- length(obs_sorted)
        n_hist <- length(hist_sorted)
        if (n_obs < resolved$min_samples || n_hist < resolved$min_samples) {
            cli::cli_abort(
                "Quantile Delta Mapping future row {idx_phase[[1L]]} has fewer than {resolved$min_samples} observed, historical, or future values in its seasonal and future-period windows."
            )
        }

        tied_obs <- signal__sorted_ties(obs_sorted)
        tied_hist <- signal__sorted_ties(hist_sorted)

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
            tied_fut <- if (!fs_has_ties) {
                0L
            } else {
                signal__sorted_ties(sub_vals)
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

# Construct the reusable QDM signal with explicit daily roles and
# method-evidence-aware variable alternatives.
# qdm__component {{{
qdm__component <- function() {
    shared <- list(
        mapping_type = "nonparametric",
        zero_denominator_policy = "error",
        empirical_conventions = list(
            cdf = "linear_interpolation",
            inverse_cdf = "linear_type_7",
            ties = "average_rank",
            tails = "future_window_support"
        )
    )
    signal__bias_method_component(
        name = "quantile_delta_mapping_daily",
        label = "Daily Quantile Delta Mapping",
        method_id = "quantile_delta_mapping",
        method_label = "Quantile Delta Mapping",
        transformation = "quantile_delta_mapping",
        variables = c(QDM_PUBLISHED_VARIABLES, QDM_EXPERIMENTAL_VARIABLES),
        profiles = qdm__profiles(),
        references = QDM_REFERENCES,
        settings_fn = qdm__settings,
        adjust_fn = qdm__adjust_values,
        stochastic = TRUE,
        min_value_fn = signal__nonnegative_when(
            "distribution_model",
            "precipitation_censored",
            "Censored-precipitation Quantile Delta Mapping requires non-negative input values."
        ),
        provenance = shared,
        metadata = c(
            list(
                method_family = "bias_adjustment",
                output_contract = "daily_adjusted_series",
                references = QDM_REFERENCES,
                stochastic_operation = "precipitation_censor_randomization"
            ),
            shared,
            list(
                window_defaults = list(
                    seasonal_days = 91L,
                    future_years = 31L,
                    future_step_years = 1L
                )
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
