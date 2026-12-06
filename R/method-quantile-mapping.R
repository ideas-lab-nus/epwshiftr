#' @include signal-adjustment.R calendar.R distribution.R
NULL

# Quantile Mapping references identify the published transfer equation and
# the review used to delimit the method's assumptions and evidence.
QM_REFERENCES <- c(
    "https://doi.org/10.1175/JCLI-D-14-00754.1",
    "https://doi.org/10.1007/s40641-016-0050-x"
)

# A 0.1 mm/day trace threshold is expressed in the native CMIP6 precipitation
# flux unit kg m-2 s-1; callers using another unit must override the setting.
QM_PR_DRY_THRESHOLD <- 0.1 / 86400

# The method literature supports direct Quantile Mapping defaults for mean
# temperature and precipitation. Other variable profiles are implementation
# choices and therefore remain explicitly experimental.
QM_PUBLISHED_VARIABLES <- c("pr", "tas")
QM_EXPERIMENTAL_VARIABLES <- c(
    "hurs",
    "psl",
    "rlds",
    "sfcWind",
    "tasmin",
    "tasmax"
)

# Build published and experimental profiles without assigning literature
# provenance to implementation-selected variable defaults.
# qm__profiles {{{
qm__profiles <- function() {
    base <- list(
        seasonal_window_days = 31L,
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
                bounds = c(0, Inf),
                distribution_model = "precipitation_hurdle",
                dry_threshold = QM_PR_DRY_THRESHOLD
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
        published_variables = QM_PUBLISHED_VARIABLES,
        references = QM_REFERENCES,
        method = "quantile_mapping",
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

# Validate all tunable method settings at the kernel boundary.
# qm__settings {{{
qm__settings <- function(settings) {
    signal__resolve_method_settings(
        settings,
        schema = list(
            seasonal_window_days = list(type = "integer", lower = 1L),
            target_year_days = list(type = "integer", lower = 3L),
            min_samples = list(type = "integer", lower = 2L),
            bounds = "bounds",
            distribution_model = list(
                type = "choice",
                choices = c("continuous", "precipitation_hurdle")
            ),
            dry_threshold = list(type = "number", lower = 0),
            random_seed = "random_seed"
        ),
        method_label = "Quantile Mapping",
        daily_windows = "seasonal_window_days"
    )
}
# }}}

# Apply x* = F_obs^{-1}(F_hist(x_future)) with the declared interpolation,
# tie, and tail conventions to one or more future values.
# qm__map_continuous {{{
qm__map_continuous <- function(historical, observed, future) {
    cdf <- quantile__empirical_cdf(historical, future)
    list(
        value = quantile__inverse_cdf(observed, cdf$probability),
        probability = cdf$probability,
        lower_tail = cdf$lower_tail,
        upper_tail = cdf$upper_tail,
        tied_historical_values = cdf$tied_sample_values,
        tied_observed_values = length(observed) -
            collapse::fnunique(observed)
    )
}
# }}}

# Evaluate the empirical CDF directly from a pre-sorted finite sample.
# qm__empirical_cdf_sorted {{{
qm__empirical_cdf_sorted <- function(sorted_sample, values) {
    n <- length(sorted_sample)
    if (n == 1L) {
        anchor_vals <- sorted_sample
        anchor_probs <- 0.5
    } else {
        is_new <- c(TRUE, sorted_sample[-1L] != sorted_sample[-n])
        if (all(is_new)) {
            anchor_vals <- sorted_sample
            anchor_probs <- (seq_len(n) - 1) / (n - 1)
        } else {
            start_rank <- collapse::whichv(is_new, TRUE)
            end_rank <- c(start_rank[-1L] - 1L, n)
            anchor_vals <- sorted_sample[start_rank]
            anchor_probs <- ((start_rank + end_rank) / 2 - 1) / (n - 1)
        }
    }
    n_anchors <- length(anchor_vals)
    probability <- if (n_anchors == 1L) {
        rep.int(anchor_probs[[1L]], length(values))
    } else {
        stats::approx(
            x = anchor_vals,
            y = anchor_probs,
            xout = values,
            method = "linear",
            rule = 2,
            ties = "ordered"
        )$y
    }
    lower_tail <- values < anchor_vals[[1L]]
    upper_tail <- values > anchor_vals[[n_anchors]]
    probability[lower_tail] <- 0
    probability[upper_tail] <- 1
    list(
        probability = probability,
        lower_tail = lower_tail,
        upper_tail = upper_tail,
        tied_sample_values = n - n_anchors
    )
}
# }}}

# Sorted-input fast paths for qm__adjust_values() matching qm__map_continuous()
# and the mixed-hurdle precipitation mapping without re-sorting within each
# circular phase.
# qm__map_continuous_sorted {{{
qm__map_continuous_sorted <- function(
    historical_sorted,
    observed_sorted,
    future
) {
    cdf <- qm__empirical_cdf_sorted(historical_sorted, future)
    list(
        value = qdm__inverse_cdf_sorted(observed_sorted, cdf$probability),
        probability = cdf$probability,
        lower_tail = cdf$lower_tail,
        upper_tail = cdf$upper_tail,
        tied_historical_values = cdf$tied_sample_values,
        tied_observed_values = signal__sorted_ties(observed_sorted)
    )
}
# }}}

# Sorted-input mixed-hurdle precipitation mapping matching qm__adjust_values()
# without re-sorting historical and observed samples inside each phase window.
# qm__map_precipitation_sorted {{{
qm__map_precipitation_sorted <- function(
    historical_sorted,
    observed_sorted,
    future,
    uniform,
    dry_threshold
) {
    n_hist <- length(historical_sorted)
    n_obs <- length(observed_sorted)
    hist_split <- findInterval(dry_threshold, historical_sorted)
    obs_split <- findInterval(dry_threshold, observed_sorted)
    historical_dry_probability <- hist_split / n_hist
    observed_dry_probability <- obs_split / n_obs
    historical_positive <- if (hist_split < n_hist) {
        historical_sorted[seq.int(hist_split + 1L, n_hist)]
    } else {
        numeric(0L)
    }
    observed_positive <- if (obs_split < n_obs) {
        observed_sorted[seq.int(obs_split + 1L, n_obs)]
    } else {
        numeric(0L)
    }

    future_dry <- future <= dry_threshold
    probability <- numeric(length(future))
    probability[future_dry] <- uniform[future_dry] *
        historical_dry_probability
    positive <- !future_dry
    lower_tail <- upper_tail <- rep.int(FALSE, length(future))
    tied_historical <- 0L
    if (any(positive)) {
        if (!length(historical_positive)) {
            cli::cli_abort(
                "A precipitation window has positive future values but no positive historical-model calibration values."
            )
        }
        positive_cdf <- qm__empirical_cdf_sorted(
            historical_positive,
            future[positive]
        )
        probability[positive] <- historical_dry_probability +
            (1 - historical_dry_probability) *
                positive_cdf$probability
        lower_tail[positive] <- positive_cdf$lower_tail
        upper_tail[positive] <- positive_cdf$upper_tail
        tied_historical <- positive_cdf$tied_sample_values
    }

    mapped <- numeric(length(future))
    output_positive <- probability > observed_dry_probability
    if (any(output_positive)) {
        if (!length(observed_positive)) {
            cli::cli_abort(
                "A precipitation window requires positive output amounts but has no positive observed-reference calibration values."
            )
        }
        conditional_probability <- (probability[output_positive] -
            observed_dry_probability) /
            (1 - observed_dry_probability)
        mapped[output_positive] <- qdm__inverse_cdf_sorted(
            observed_positive,
            conditional_probability
        )
    }
    list(
        value = mapped,
        probability = probability,
        lower_tail = lower_tail,
        upper_tail = upper_tail,
        tied_historical_values = tied_historical,
        tied_observed_values = signal__sorted_ties(observed_positive),
        historical_dry_probability = historical_dry_probability,
        observed_dry_probability = observed_dry_probability,
        randomized_dry_values = sum(future_dry)
    )
}
# }}}

# Summarize sample coverage and mapping behavior without storing one additional
# provenance row for every day in a multi-decadal future series.
# qm__diagnostics {{{
qm__diagnostics <- function(
    observed_samples,
    historical_samples,
    probability,
    lower_tail,
    upper_tail,
    tied_historical,
    tied_observed,
    clipped,
    precipitation = NULL
) {
    diagnostics <- list(
        observed_window_samples = signal__sample_summary(observed_samples),
        historical_window_samples = signal__sample_summary(
            historical_samples
        ),
        mapped_probability_range = range(probability),
        lower_tail_values = sum(lower_tail),
        upper_tail_values = sum(upper_tail),
        tied_historical_values = sum(tied_historical),
        tied_observed_values = sum(tied_observed),
        clipped_values = clipped
    )
    if (!is.null(precipitation)) {
        diagnostics$precipitation <- precipitation
    }
    diagnostics
}
# }}}

# Apply the calendar-neutral circular window independently at each future day,
# retaining the future series as the output backbone.
# qm__adjust_values {{{
qm__adjust_values <- function(series, resolved, key, variable) {
    observed <- series$observed_reference
    historical <- series$model_historical
    future <- series$model_future
    n_future <- nrow(future)
    observed_samples <- historical_samples <- integer(n_future)
    probability <- adjusted <- numeric(n_future)
    lower_tail <- upper_tail <- logical(n_future)
    tied_historical <- tied_observed <- integer(n_future)
    effective_seed <- quantile__group_seed(
        resolved$random_seed,
        key,
        variable
    )
    uniform <- quantile__uniform(n_future, effective_seed)
    precipitation_diagnostics <- if (
        identical(
            resolved$distribution_model,
            "precipitation_hurdle"
        )
    ) {
        list(
            historical_dry_probability = numeric(n_future),
            observed_dry_probability = numeric(n_future),
            randomized_dry_values = 0L,
            input_dry_values = sum(
                future[["value"]] <= resolved$dry_threshold
            )
        )
    } else {
        NULL
    }

    observed_value <- observed[["value"]]
    historical_value <- historical[["value"]]
    future_value <- future[["value"]]
    observed_phase <- daily__check_phase(observed[["annual_phase"]])
    historical_phase <- daily__check_phase(historical[["annual_phase"]])
    future_phase <- daily__check_phase(future[["annual_phase"]])
    spec <- daily__window_spec(
        resolved$seasonal_window_days,
        resolved$target_year_days
    )
    half_width_tol <- spec$half_width + 8 * .Machine$double.eps
    is_full_cycle <- isTRUE(spec$full_cycle)
    is_hurdle <- identical(
        resolved$distribution_model,
        "precipitation_hurdle"
    )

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
    grouped <- signal__phase_groups(future_phase, is_full_cycle)
    phase_groups <- grouped$groups
    unique_phases <- grouped$unique_phases

    for (g in seq_along(phase_groups)) {
        idx <- phase_groups[[g]]
        if (is_full_cycle) {
            observed_sorted <- obs_idx$values
            historical_sorted <- hist_idx$values
        } else {
            center <- unique_phases[[g]]
            observed_sorted <- obs_idx$values[
                signal__phase_mask(obs_idx, center, half_width_tol)
            ]
            historical_sorted <- hist_idx$values[
                signal__phase_mask(hist_idx, center, half_width_tol)
            ]
        }
        n_obs <- length(observed_sorted)
        n_hist <- length(historical_sorted)
        if (n_obs < resolved$min_samples || n_hist < resolved$min_samples) {
            cli::cli_abort(
                "Quantile Mapping future row {idx[[1L]]} has fewer than {resolved$min_samples} observed or historical calibration values in its circular window."
            )
        }

        future_vals <- future_value[idx]
        mapped <- if (is_hurdle) {
            qm__map_precipitation_sorted(
                historical_sorted,
                observed_sorted,
                future_vals,
                uniform[idx],
                resolved$dry_threshold
            )
        } else {
            qm__map_continuous_sorted(
                historical_sorted,
                observed_sorted,
                future_vals
            )
        }
        observed_samples[idx] <- n_obs
        historical_samples[idx] <- n_hist
        adjusted[idx] <- mapped$value
        probability[idx] <- mapped$probability
        lower_tail[idx] <- mapped$lower_tail
        upper_tail[idx] <- mapped$upper_tail
        if (is_hurdle) {
            pos_idx <- idx[future_vals > resolved$dry_threshold]
            if (length(pos_idx)) {
                tied_historical[pos_idx] <- mapped$tied_historical_values
            }
        } else {
            tied_historical[idx] <- mapped$tied_historical_values
        }
        tied_observed[idx] <- mapped$tied_observed_values
        if (!is.null(precipitation_diagnostics)) {
            precipitation_diagnostics$historical_dry_probability[idx] <-
                mapped$historical_dry_probability
            precipitation_diagnostics$observed_dry_probability[idx] <-
                mapped$observed_dry_probability
            precipitation_diagnostics$randomized_dry_values <-
                precipitation_diagnostics$randomized_dry_values +
                mapped$randomized_dry_values
        }
    }

    bounded_result <- signal__bound_values(adjusted, resolved$bounds)
    bounded <- bounded_result$value
    clipped <- bounded_result$clipped
    if (!is.null(precipitation_diagnostics)) {
        precipitation_diagnostics$historical_dry_probability_range <- range(
            precipitation_diagnostics$historical_dry_probability
        )
        precipitation_diagnostics$observed_dry_probability_range <- range(
            precipitation_diagnostics$observed_dry_probability
        )
        precipitation_diagnostics$historical_dry_probability <- NULL
        precipitation_diagnostics$observed_dry_probability <- NULL
        precipitation_diagnostics$output_dry_values <- sum(
            bounded <= resolved$dry_threshold
        )
        precipitation_diagnostics$dry_threshold <- resolved$dry_threshold
        precipitation_diagnostics$random_seed <- resolved$random_seed
        precipitation_diagnostics$effective_seed <- effective_seed
        precipitation_diagnostics$random_generator <-
            "park_miller_16807"
    }
    list(
        value = bounded,
        diagnostics = qm__diagnostics(
            observed_samples,
            historical_samples,
            probability,
            lower_tail,
            upper_tail,
            tied_historical,
            tied_observed,
            clipped,
            precipitation_diagnostics
        )
    )
}
# }}}

# Construct the reusable Quantile Mapping signal with three explicit daily
# input roles and method-evidence-aware variable alternatives.
# qm__component {{{
qm__component <- function() {
    shared <- list(
        mapping_type = "nonparametric",
        detrending = "none",
        empirical_conventions = list(
            cdf = "linear_interpolation",
            inverse_cdf = "linear_type_7",
            ties = "average_rank",
            tails = "clamp"
        )
    )
    signal__bias_method_component(
        name = "quantile_mapping_daily",
        label = "Daily Quantile Mapping",
        method_id = "quantile_mapping",
        method_label = "Quantile Mapping",
        transformation = "quantile_mapping",
        variables = c(QM_PUBLISHED_VARIABLES, QM_EXPERIMENTAL_VARIABLES),
        profiles = qm__profiles(),
        references = QM_REFERENCES,
        settings_fn = qm__settings,
        adjust_fn = qm__adjust_values,
        stochastic = TRUE,
        min_value_fn = signal__nonnegative_when(
            "distribution_model",
            "precipitation_hurdle",
            "Precipitation-hurdle Quantile Mapping requires non-negative input values."
        ),
        provenance = shared,
        metadata = c(
            list(
                method_family = "bias_adjustment",
                output_contract = "daily_adjusted_series",
                references = QM_REFERENCES,
                stochastic_operation = "precipitation_dry_day_randomization"
            ),
            shared
        )
    )
}
# }}}

# Register Quantile Mapping once so package load and repeated tests share one
# discoverable process-local component.
# qm__register_component {{{
qm__register_component <- function() {
    component__register_builtin(qm__component())
    invisible(NULL)
}
# }}}

# vim: fdm=marker :
