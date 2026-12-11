#' @include signal-adjustment.R
NULL

# Wang et al. document the hourly kernel-density QDM workflow, while Cannon
# et al. provide the additive and multiplicative trend-preserving equations.
KQDM_REFERENCES <- c(
    "https://doi.org/10.1038/s41467-023-41458-5",
    "https://doi.org/10.1175/JCLI-D-14-00754.1"
)

# These variables follow the hourly weather fields and transformation families
# stated by Wang et al.; package extensions remain separate below.
KQDM_PUBLISHED_VARIABLES <- c(
    "tas",
    "ps",
    "hurs",
    "sfcWind",
    "rsds",
    "rsdsdiff"
)
KQDM_EXPERIMENTAL_VARIABLES <- c("psl", "rlds")

# Supported kernel-density boundary-handling strategies. "lower_reflection"
# applies Silverman (1986) boundary reflection at finite bounds[1] when the
# default 3-bandwidth tail crosses the boundary; "bounded_reflection" applies
# reflection at both finite bounds[1] and bounds[2]; "unbounded" preserves the
# unconstrained Gaussian/kernel tail (cut = 3).
KQDM_SUPPORT_POLICIES <- c(
    "unbounded",
    "lower_reflection",
    "bounded_reflection"
)

# Build variable-specific profiles. Every profile is labelled experimental
# because the publication does not report the kernel, bandwidth, grid, tail,
# or zero-denominator conventions needed for an executable implementation.
# kqdm__profiles {{{
kqdm__profiles <- function() {
    base <- list(
        transformation = "additive",
        kernel = "gaussian",
        bandwidth_method = "nrd0",
        bandwidth_adjust = 1,
        grid_points = 2048L,
        tail_policy = "density_grid_clamp",
        support_policy = "unbounded",
        min_samples = 30L,
        bounds = c(-Inf, Inf),
        zero_tolerance = sqrt(.Machine$double.eps),
        zero_denominator_policy = "zero_future_else_error"
    )
    settings <- signal__profile_settings(
        base,
        list(
            tas = list(),
            ps = list(bounds = c(0, Inf), support_policy = "lower_reflection"),
            hurs = list(
                transformation = "multiplicative",
                bounds = c(0, 100),
                support_policy = "lower_reflection"
            ),
            sfcWind = list(
                transformation = "multiplicative",
                bounds = c(0, Inf),
                support_policy = "lower_reflection"
            ),
            rsds = list(
                transformation = "multiplicative",
                bounds = c(0, Inf),
                support_policy = "lower_reflection"
            ),
            rsdsdiff = list(
                transformation = "multiplicative",
                bounds = c(0, Inf),
                support_policy = "lower_reflection"
            ),
            psl = list(bounds = c(0, Inf), support_policy = "lower_reflection"),
            rlds = list(
                transformation = "multiplicative",
                bounds = c(0, Inf),
                support_policy = "lower_reflection"
            )
        )
    )
    signal__build_profiles(
        settings_by_variable = settings,
        published_variables = KQDM_PUBLISHED_VARIABLES,
        references = KQDM_REFERENCES,
        method = "kernel_quantile_delta_mapping",
        output_role = "model_future",
        evidence_mode = "all_experimental",
        metadata_fn = function(variable, published) {
            list(
                variable_evidence = if (published) {
                    "method_literature"
                } else {
                    "package_extension"
                },
                published_settings = "transformation",
                published_method = list(
                    cdf_method = "kernel_density",
                    window_months = 3L,
                    window_alignment = "centered"
                ),
                package_selected_settings = c(
                    "kernel",
                    "bandwidth_method",
                    "bandwidth_adjust",
                    "grid_points",
                    "tail_policy",
                    "support_policy",
                    "min_samples",
                    "bounds",
                    "zero_tolerance",
                    "zero_denominator_policy"
                )
            )
        }
    )
}
# }}}

# Validate every executable convention at the signal boundary so user
# overrides cannot silently introduce an unsupported numerical method.
# kqdm__settings {{{
kqdm__settings <- function(settings) {
    signal__resolve_method_settings(
        settings,
        schema = list(
            transformation = list(
                type = "choice",
                choices = c("additive", "multiplicative")
            ),
            kernel = list(
                type = "choice",
                choices = c(
                    "gaussian",
                    "epanechnikov",
                    "rectangular",
                    "triangular",
                    "biweight",
                    "cosine",
                    "optcosine"
                )
            ),
            bandwidth_method = list(
                type = "choice",
                choices = c("nrd0", "nrd", "ucv", "bcv", "SJ-ste", "SJ-dpi")
            ),
            bandwidth_adjust = "positive_number",
            grid_points = list(type = "integer", lower = 128L),
            tail_policy = list(
                type = "choice",
                choices = c("density_grid_clamp", "error")
            ),
            support_policy = list(
                type = "choice",
                choices = KQDM_SUPPORT_POLICIES
            ),
            min_samples = list(type = "integer", lower = 3L),
            bounds = "bounds",
            zero_tolerance = list(type = "number", lower = 0),
            zero_denominator_policy = list(
                type = "choice",
                choices = c("zero_future_else_error", "error")
            )
        ),
        method_label = "Kernel-density Quantile Delta Mapping",
        check_fn = function(resolved) {
            if (
                abs(
                    log2(resolved$grid_points) -
                        round(log2(resolved$grid_points))
                ) >
                    sqrt(.Machine$double.eps)
            ) {
                cli::cli_abort("`grid_points` must be a power of two.")
            }
            resolved
        }
    )
}
# }}}

# Return the previous, current, and following calendar months with December-to-
# January wrapping independent of the number of days in either source calendar.
# kqdm__window_months {{{
kqdm__window_months <- function(center_month) {
    checkmate::assert_integerish(
        center_month,
        lower = 1L,
        upper = 12L,
        len = 1L,
        any.missing = FALSE
    )
    as.integer(((as.integer(center_month) - 1L + -1L:1L) %% 12L) + 1L)
}
# }}}

# Resolve a positive finite KDE bandwidth on the unreflected sample so
# boundary-reflection augmentation never shrinks bandwidth by sample doubling.
# kqdm__bandwidth {{{
kqdm__bandwidth <- function(values, method, label) {
    bw <- tryCatch(
        switch(
            method,
            nrd0 = stats::bw.nrd0(values),
            nrd = stats::bw.nrd(values),
            ucv = stats::bw.ucv(values),
            bcv = stats::bw.bcv(values),
            `SJ-ste` = stats::bw.SJ(values, method = "ste"),
            `SJ-dpi` = stats::bw.SJ(values, method = "dpi"),
            cli::cli_abort(
                "Unknown bandwidth method {.val {method}}."
            )
        ),
        error = function(error) {
            cli::cli_abort(
                "Kernel-density Quantile Delta Mapping could not fit {.val {label}} with bandwidth method {.val {method}}: {conditionMessage(error)}"
            )
        }
    )
    if (!is.finite(bw) || bw <= 0) {
        cli::cli_abort(
            "Kernel-density Quantile Delta Mapping could not estimate a positive bandwidth for {.val {label}}."
        )
    }
    bw
}
# }}}

# Estimate a kernel-density CDF on an explicit grid. Both forward and inverse
# grids are retained so a saved mapping can be evaluated without refitting.
# kqdm__density_cdf {{{
kqdm__density_cdf <- function(values, resolved, label) {
    sample_count <- length(values)
    if (sample_count < resolved$min_samples) {
        cli::cli_abort(
            "Kernel-density Quantile Delta Mapping {.val {label}} has {sample_count} samples; at least {resolved$min_samples} are required."
        )
    }
    if (collapse::fnunique(values) < 2L) {
        cli::cli_abort(
            "Kernel-density Quantile Delta Mapping {.val {label}} requires at least two distinct values."
        )
    }
    sample_range <- collapse::frange(values, na.rm = FALSE)
    lower_bound <- resolved$bounds[[1L]]
    upper_bound <- resolved$bounds[[2L]]
    support_policy <- resolved$support_policy
    use_lower <- support_policy %in%
        c("lower_reflection", "bounded_reflection") &&
        is.finite(lower_bound)
    use_upper <- identical(support_policy, "bounded_reflection") &&
        is.finite(upper_bound)

    if (use_lower && sample_range[[1L]] < lower_bound) {
        cli::cli_abort(
            "Kernel-density Quantile Delta Mapping {.val {label}} contains value(s) below the declared lower bound {lower_bound} under {.val {support_policy}}."
        )
    }
    if (use_upper && sample_range[[2L]] > upper_bound) {
        cli::cli_abort(
            "Kernel-density Quantile Delta Mapping {.val {label}} contains value(s) above the declared upper bound {upper_bound} under {.val {support_policy}}."
        )
    }

    base_bw <- kqdm__bandwidth(values, resolved$bandwidth_method, label)
    effective_bw <- base_bw * resolved$bandwidth_adjust
    if (!is.finite(effective_bw) || effective_bw <= 0) {
        cli::cli_abort(
            "Kernel-density Quantile Delta Mapping could not estimate a positive bandwidth for {.val {label}}."
        )
    }

    raw_from <- sample_range[[1L]] - 3 * effective_bw
    raw_to <- sample_range[[2L]] + 3 * effective_bw
    reflect_lower <- use_lower && raw_from < lower_bound
    reflect_upper <- use_upper && raw_to > upper_bound

    # The explicit three-bandwidth support and grid size make the otherwise
    # unreported numerical CDF approximation reproducible across executions.
    # When Silverman reflection is active at a finite bound, reflecting samples
    # across the boundary preserves total probability mass without leaking
    # density across the physical endpoint (e.g. negative solar radiation).
    if (reflect_lower || reflect_upper) {
        from <- if (reflect_lower) lower_bound else raw_from
        to <- if (reflect_upper) upper_bound else raw_to
        if (!is.finite(from) || !is.finite(to) || to <= from) {
            cli::cli_abort(
                "Kernel-density Quantile Delta Mapping produced an invalid density support [{from}, {to}] for {.val {label}}."
            )
        }
        reflected <- list(values)
        if (reflect_lower) {
            reflected <- c(reflected, list(2 * lower_bound - values))
        }
        if (reflect_upper) {
            reflected <- c(reflected, list(2 * upper_bound - values))
        }
        density_values <- unlist(reflected, use.names = FALSE)
        estimate <- tryCatch(
            stats::density(
                density_values,
                bw = base_bw,
                adjust = resolved$bandwidth_adjust,
                kernel = resolved$kernel,
                n = resolved$grid_points,
                from = from,
                to = to,
                na.rm = FALSE
            ),
            error = function(error) {
                cli::cli_abort(
                    "Kernel-density Quantile Delta Mapping could not fit {.val {label}} with bandwidth method {.val {resolved$bandwidth_method}}: {conditionMessage(error)}"
                )
            }
        )
    } else {
        estimate <- tryCatch(
            stats::density(
                values,
                bw = base_bw,
                adjust = resolved$bandwidth_adjust,
                kernel = resolved$kernel,
                n = resolved$grid_points,
                cut = 3,
                na.rm = FALSE
            ),
            error = function(error) {
                cli::cli_abort(
                    "Kernel-density Quantile Delta Mapping could not fit {.val {label}} with bandwidth method {.val {resolved$bandwidth_method}}: {conditionMessage(error)}"
                )
            }
        )
    }
    bandwidth <- estimate$bw
    if (!is.finite(bandwidth) || bandwidth <= 0) {
        cli::cli_abort(
            "Kernel-density Quantile Delta Mapping could not estimate a positive bandwidth for {.val {label}}."
        )
    }
    increments <- diff(estimate$x) *
        (head(estimate$y, -1L) + tail(estimate$y, -1L)) /
        2
    cumulative <- c(0, cumsum(pmax(increments, 0)))
    total <- cumulative[[length(cumulative)]]
    if (!is.finite(total) || total <= 0) {
        cli::cli_abort(
            "Kernel-density Quantile Delta Mapping produced an invalid CDF for {.val {label}}."
        )
    }
    cumulative <- cumulative / total
    inverse_index <- c(
        cumulative[-1L] != cumulative[-length(cumulative)],
        TRUE
    )
    if (sum(inverse_index) < 2L) {
        cli::cli_abort(
            "Kernel-density Quantile Delta Mapping produced fewer than two distinct CDF probabilities for {.val {label}}."
        )
    }
    boundary_applied <- if (reflect_lower && reflect_upper) {
        "both"
    } else if (reflect_lower) {
        "lower"
    } else if (reflect_upper) {
        "upper"
    } else {
        "none"
    }
    list(
        x = estimate$x,
        probability = cumulative,
        inverse_probability = cumulative[inverse_index],
        inverse_x = estimate$x[inverse_index],
        summary = list(
            samples = sample_count,
            sample_range = sample_range,
            bandwidth = bandwidth,
            density_support = collapse::frange(estimate$x, na.rm = FALSE),
            support_policy = support_policy,
            boundary_applied = boundary_applied,
            zero_fraction = sum(abs(values) <= resolved$zero_tolerance) /
                sample_count
        )
    )
}
# }}}

# Evaluate one fitted KDE CDF with the declared endpoint clamp and report use
# of the finite density-grid tails for diagnostics.
# kqdm__cdf {{{
kqdm__cdf <- function(distribution, values, tail_policy) {
    lower_tail <- values < distribution$x[[1L]]
    upper_tail <- values > distribution$x[[length(distribution$x)]]
    if (
        identical(tail_policy, "error") &&
            any(lower_tail | upper_tail)
    ) {
        cli::cli_abort(
            "Kernel-density Quantile Delta Mapping encountered {sum(lower_tail | upper_tail)} value(s) outside the fitted density grid."
        )
    }
    list(
        probability = stats::approx(
            distribution$x,
            distribution$probability,
            xout = values,
            rule = 2,
            ties = "ordered"
        )$y,
        lower_tail = lower_tail,
        upper_tail = upper_tail
    )
}
# }}}

# Numerically invert one monotone KDE CDF grid using the same endpoint clamp as
# forward evaluation so tail behavior stays explicit and deterministic.
# kqdm__inverse_cdf {{{
kqdm__inverse_cdf <- function(distribution, probability) {
    stats::approx(
        distribution$inverse_probability,
        distribution$inverse_x,
        xout = probability,
        rule = 2,
        ties = "ordered"
    )$y
}
# }}}

# Apply the additive or multiplicative QDM equation to every future value in
# one calendar month after fitting all three role distributions.
# kqdm__map_values {{{
kqdm__map_values <- function(
    observed_distribution,
    historical_distribution,
    future_distribution,
    future_values,
    resolved,
    center_month
) {
    future_cdf <- kqdm__cdf(
        future_distribution,
        future_values,
        resolved$tail_policy
    )
    probability <- future_cdf$probability
    observed_quantile <- kqdm__inverse_cdf(
        observed_distribution,
        probability
    )
    historical_quantile <- kqdm__inverse_cdf(
        historical_distribution,
        probability
    )

    if (identical(resolved$transformation, "additive")) {
        # Additive QDM transfers x_future - Q_historical(p) onto the observed
        # quantile without replacing the future model's hourly chronology.
        change <- future_values - historical_quantile
        adjusted <- observed_quantile + change
        zero_future_values <- 0L
        zero_denominator_used <- rep(FALSE, length(future_values))
    } else {
        denominator_invalid <- (historical_quantile <= resolved$zero_tolerance)
        future_zero <- abs(future_values) <= resolved$zero_tolerance
        undefined <- denominator_invalid &
            (!future_zero |
                identical(resolved$zero_denominator_policy, "error"))
        if (any(undefined)) {
            cli::cli_abort(
                "Multiplicative kernel-density Quantile Delta Mapping month {center_month} encountered {sum(undefined)} positive future value(s) with a non-positive or near-zero historical-model quantile."
            )
        }

        # Exact future zeros remain zero when their smoothed historical
        # quantile is undefined; all positive values use the published ratio.
        change <- numeric(length(future_values))
        valid <- !denominator_invalid
        change[valid] <- future_values[valid] / historical_quantile[valid]
        adjusted <- numeric(length(future_values))
        adjusted[valid] <- observed_quantile[valid] * change[valid]
        zero_future_values <- sum(denominator_invalid & future_zero)
        zero_denominator_used <- denominator_invalid & future_zero
    }
    list(
        value = adjusted,
        probability = probability,
        change = change,
        observed_quantile = observed_quantile,
        historical_quantile = historical_quantile,
        zero_denominator_used = zero_denominator_used,
        lower_tail = future_cdf$lower_tail,
        upper_tail = future_cdf$upper_tail,
        zero_future_values = zero_future_values
    )
}
# }}}

# Fit centered three-month KDEs independently for each output month, then map
# all rows while retaining the original future-model ordering and coordinates.
# kqdm__adjust_values {{{
kqdm__adjust_values <- function(series, resolved, key = NULL, variable = NULL) {
    observed <- series$observed_reference
    historical <- series$model_historical
    future <- series$model_future
    n_future <- nrow(future)
    adjusted <- collapse::alloc(NA_real_, n_future)
    center_months <- collapse::funique(future[["cf_month"]], sort = TRUE)
    diagnostics <- vector("list", length(center_months))
    fits <- vector("list", length(center_months))
    names(fits) <- as.character(center_months)
    # Row indices refer to the adjusted series in its original future order.
    # Native CF coordinates avoid silently turning a 360-day date into UTC.
    coordinates <- intersect(
        c(
            "variable_id",
            "cf_calendar",
            "cf_year",
            "cf_month",
            "cf_day",
            "cf_second_of_day"
        ),
        names(future)
    )
    mapping <- collapse::get_vars(future, coordinates) |>
        data.table::copy() |>
        data.table::setDT()
    data.table::set(mapping, j = "row_index", value = seq_len(n_future))
    data.table::set(mapping, j = "input_value", value = future[["value"]])
    for (name in c(
        "probability",
        "observed_quantile",
        "historical_quantile",
        "change"
    )) {
        data.table::set(
            mapping,
            j = name,
            value = collapse::alloc(NA_real_, n_future)
        )
    }
    for (name in c("lower_tail", "upper_tail", "zero_denominator_used")) {
        data.table::set(
            mapping,
            j = name,
            value = collapse::alloc(FALSE, n_future)
        )
    }

    obs_idx_by_m <- collapse::gsplit(
        seq_len(nrow(observed)),
        factor(observed[["cf_month"]], levels = 1:12),
        use.g.names = FALSE
    )
    hist_idx_by_m <- collapse::gsplit(
        seq_len(nrow(historical)),
        factor(historical[["cf_month"]], levels = 1:12),
        use.g.names = FALSE
    )
    fut_idx_by_m <- collapse::gsplit(
        seq_len(n_future),
        factor(future[["cf_month"]], levels = 1:12),
        use.g.names = FALSE
    )

    for (month_index in seq_along(center_months)) {
        center_month <- center_months[[month_index]]
        window_months <- kqdm__window_months(center_month)
        obs_idx <- sort.int(unlist(obs_idx_by_m[window_months], FALSE, FALSE))
        hist_idx <- sort.int(unlist(hist_idx_by_m[window_months], FALSE, FALSE))
        fut_win_idx <- sort.int(unlist(
            fut_idx_by_m[window_months],
            FALSE,
            FALSE
        ))
        observed_values <- observed[["value"]][obs_idx]
        historical_values <- historical[["value"]][hist_idx]
        future_values <- future[["value"]][fut_win_idx]
        observed_distribution <- kqdm__density_cdf(
            observed_values,
            resolved,
            sprintf("observed month %d window", center_month)
        )
        historical_distribution <- kqdm__density_cdf(
            historical_values,
            resolved,
            sprintf("historical-model month %d window", center_month)
        )
        future_distribution <- kqdm__density_cdf(
            future_values,
            resolved,
            sprintf("future-model month %d window", center_month)
        )

        output_index <- fut_idx_by_m[[center_month]]
        mapped <- kqdm__map_values(
            observed_distribution,
            historical_distribution,
            future_distribution,
            future[["value"]][output_index],
            resolved,
            center_month
        )
        adjusted[output_index] <- mapped$value
        fits[[month_index]] <- list(
            center_month = center_month,
            window_months = window_months,
            observed_reference = observed_distribution,
            model_historical = historical_distribution,
            model_future = future_distribution
        )
        for (name in c(
            "probability",
            "observed_quantile",
            "historical_quantile",
            "change",
            "lower_tail",
            "upper_tail",
            "zero_denominator_used"
        )) {
            data.table::set(
                mapping,
                i = output_index,
                j = name,
                value = mapped[[name]]
            )
        }
        diagnostics[[month_index]] <- data.frame(
            center_month = center_month,
            window_months = paste(window_months, collapse = ","),
            observed_samples = observed_distribution$summary$samples,
            historical_samples = historical_distribution$summary$samples,
            future_samples = future_distribution$summary$samples,
            observed_bandwidth = observed_distribution$summary$bandwidth,
            historical_bandwidth = historical_distribution$summary$bandwidth,
            future_bandwidth = future_distribution$summary$bandwidth,
            observed_boundary = observed_distribution$summary$boundary_applied,
            historical_boundary = historical_distribution$summary$boundary_applied,
            future_boundary = future_distribution$summary$boundary_applied,
            observed_zero_fraction = observed_distribution$summary$zero_fraction,
            historical_zero_fraction = historical_distribution$summary$zero_fraction,
            future_zero_fraction = future_distribution$summary$zero_fraction,
            probability_min = min(mapped$probability),
            probability_max = max(mapped$probability),
            change_min = min(mapped$change),
            change_max = max(mapped$change),
            future_lower_tail_values = sum(mapped$lower_tail),
            future_upper_tail_values = sum(mapped$upper_tail),
            zero_future_values = mapped$zero_future_values,
            stringsAsFactors = FALSE
        )
    }
    if (anyNA(adjusted)) {
        cli::cli_abort(
            "Kernel-density Quantile Delta Mapping did not assign every future-model row."
        )
    }

    bounded_result <- signal__bound_values(adjusted, resolved$bounds)
    bounded <- bounded_result$value
    data.table::set(mapping, j = "unbounded_value", value = adjusted)
    data.table::set(mapping, j = "adjusted_value", value = bounded)
    data.table::set(
        mapping,
        j = "bounds_correction",
        value = bounded - adjusted
    )
    if (length(diagnostics)) {
        month_diagnostics <- collapse::rowbind(diagnostics)
        fut_m_sorted <- collapse::qF(future[["cf_month"]], sort = TRUE)
        month_diagnostics$clipped_values <- as.integer(collapse::fsum(
            as.integer(bounded != adjusted),
            fut_m_sorted,
            use.g.names = FALSE,
            na.rm = FALSE
        ))
        rownames(month_diagnostics) <- NULL
        month_diagnostics$maximum_bounds_correction <- collapse::fmax(
            abs(mapping$bounds_correction),
            fut_m_sorted,
            use.g.names = FALSE,
            na.rm = FALSE
        )
    } else {
        month_diagnostics <- list(
            clipped_values = integer(),
            maximum_bounds_correction = numeric()
        )
    }
    list(
        value = bounded,
        mapping = list(distributions = fits, rows = mapping),
        diagnostics = list(
            months = month_diagnostics,
            mapped_probability_range = range(c(
                month_diagnostics$probability_min,
                month_diagnostics$probability_max
            )),
            transferred_change_range = range(c(
                month_diagnostics$change_min,
                month_diagnostics$change_max
            )),
            clipped_values = sum(month_diagnostics$clipped_values),
            implementation = list(
                kernel = resolved$kernel,
                bandwidth_method = resolved$bandwidth_method,
                grid_points = resolved$grid_points,
                tail_policy = resolved$tail_policy,
                support_policy = resolved$support_policy,
                boundary_reflections = if (length(diagnostics)) {
                    list(
                        observed = as.integer(sum(
                            month_diagnostics$observed_boundary != "none"
                        )),
                        historical = as.integer(sum(
                            month_diagnostics$historical_boundary != "none"
                        )),
                        future = as.integer(sum(
                            month_diagnostics$future_boundary != "none"
                        ))
                    )
                } else {
                    list(observed = 0L, historical = 0L, future = 0L)
                }
            )
        )
    )
}
# }}}

# Execute one aligned hourly univariate group through the shared signal
# component pipeline for callers and tests invoking the kernel directly.
# kqdm__apply_group {{{
kqdm__apply_group <- function(inputs, settings, key) {
    kqdm__component()@operations$apply_group(inputs, settings, key)
}
# }}}

# Construct the reusable hourly signal with explicit role, variable, frequency,
# intermediate-kind, and output-contract declarations.
# kqdm__component {{{
kqdm__component <- function() {
    # Source roles may begin at three- or six-hour resolution because a
    # preprocessing stage produces the hourly intermediate consumed here. The
    # input kind and group kernel enforce the actual hourly boundary.
    signal__bias_method_component(
        name = "kernel_quantile_delta_mapping_hourly",
        label = "Hourly kernel-density Quantile Delta Mapping",
        method_id = "kernel_quantile_delta_mapping",
        method_label = "Kernel-density Quantile Delta Mapping",
        transformation = "kernel_quantile_delta_mapping",
        variables = c(KQDM_PUBLISHED_VARIABLES, KQDM_EXPERIMENTAL_VARIABLES),
        profiles = kqdm__profiles(),
        references = KQDM_REFERENCES,
        settings_fn = kqdm__settings,
        adjust_fn = kqdm__adjust_values,
        frequency = "hour",
        time_step_seconds = 3600,
        require_frequencies = character(),
        input_kinds = "calendar_indexed_hourly_series",
        output_kinds = "subdaily_adjusted_series",
        temporal_message = paste0(
            "Kernel-density Quantile Delta Mapping output must retain the ",
            "hourly frequency and 3600-second timestep."
        ),
        min_value_fn = signal__nonnegative_when(
            "transformation",
            "multiplicative",
            "Multiplicative kernel-density Quantile Delta Mapping requires non-negative input values."
        ),
        provenance_fn = function(resolved, key, variable, mapped) {
            list(
                published_method_settings = c(
                    "kernel_density_cdf",
                    "centered_three_month_window",
                    resolved$transformation
                ),
                package_selected_numerics = resolved[c(
                    "kernel",
                    "bandwidth_method",
                    "bandwidth_adjust",
                    "grid_points",
                    "tail_policy",
                    "support_policy",
                    "zero_denominator_policy"
                )],
                diagnostics = mapped$diagnostics,
                mapping = mapped$mapping
            )
        },
        metadata = list(
            method_family = "bias_adjustment",
            output_contract = "subdaily_adjusted_series",
            output_frequency = "hour",
            output_step_seconds = 3600,
            references = KQDM_REFERENCES,
            published_method = list(
                cdf = "kernel_density",
                window = "centered_three_months",
                window_months = 3L,
                window_alignment = "centered",
                additive_variables = c("tas", "ps"),
                multiplicative_variables = c(
                    "hurs",
                    "sfcWind",
                    "rsds",
                    "rsdsdiff"
                )
            ),
            unreported_numerical_defaults = c(
                "kernel",
                "bandwidth_method",
                "bandwidth_adjust",
                "grid_points",
                "tail_policy",
                "support_policy",
                "min_samples",
                "bounds",
                "zero_tolerance",
                "zero_denominator_policy"
            )
        )
    )
}
# }}}

# Register the standalone signal once so recipes and component inspection can
# resolve it without constructing an author-specific complete workflow.
# kqdm__register_component {{{
kqdm__register_component <- function() {
    component__register_builtin(kqdm__component())
    invisible(NULL)
}
# }}}

# vim: fdm=marker :
