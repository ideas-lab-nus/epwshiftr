# Shared temperature-to-EPW components
# The reusable hourly projectors consume only a numerical tolerance. Signal and
# EPW-header options remain owned by their corresponding stages.
EPW_MORPH_TEMPERATURE_PROJECTION_OPTIONS <- list(tolerance = 1e-8)

# Reduce one hourly projection to auditable daily targets and numerical closure
# values shared by POWER, daily BTWS, and monthly BTWS workflows.
# temperature__factor_rows {{{
temperature__factor_rows <- function(targets, projected) {
    method_columns <- intersect(
        c(
            "shape_exponent",
            "btws_scale",
            "btws_m",
            "btws_n",
            "btws_fallback_reason"
        ),
        names(projected)
    )
    projection_columns <- c(
        "dry_bulb_temperature",
        "target_mean",
        "target_minimum",
        "target_maximum",
        "projected_mean",
        "projected_minimum",
        "projected_maximum",
        "dtr_status",
        "projection_status",
        method_columns,
        "boundary_jump",
        "boundary_jump_change"
    )
    # Explicit .SD access keeps package checks free from data.table NSE notes
    # while preserving one diagnostic value for every projected target day.
    daily_projection <- projected[,
        {
            row <- list(
                baseline_mean = mean(.SD[["dry_bulb_temperature"]]),
                baseline_minimum = min(.SD[["dry_bulb_temperature"]]),
                baseline_maximum = max(.SD[["dry_bulb_temperature"]]),
                target_mean = unique(.SD[["target_mean"]]),
                target_minimum = unique(.SD[["target_minimum"]]),
                target_maximum = unique(.SD[["target_maximum"]]),
                projected_mean = unique(.SD[["projected_mean"]]),
                projected_minimum = unique(.SD[["projected_minimum"]]),
                projected_maximum = unique(.SD[["projected_maximum"]]),
                dtr_status = unique(.SD[["dtr_status"]]),
                projection_status = unique(.SD[["projection_status"]])
            )
            for (column in method_columns) {
                row[[column]] <- unique(.SD[[column]])
            }
            row$boundary_jump <- unique(.SD[["boundary_jump"]])
            row$boundary_jump_change <-
                unique(.SD[["boundary_jump_change"]])
            row
        },
        by = "target_day",
        .SDcols = projection_columns
    ]
    factors <- collapse::join(
        data.table::copy(targets),
        daily_projection,
        on = c("target_day", "dtr_status"),
        how = "left",
        multiple = TRUE,
        suffix = c(".x", ".y"),
        keep.col.order = FALSE,
        verbose = 0L,
        overid = 2L
    )
    data.table::set(
        factors,
        j = "mean_closure_error",
        value = factors[["projected_mean"]] - factors[["target_mean"]]
    )
    data.table::set(
        factors,
        j = "minimum_closure_error",
        value = factors[["projected_minimum"]] - factors[["target_minimum"]]
    )
    data.table::set(
        factors,
        j = "maximum_closure_error",
        value = factors[["projected_maximum"]] - factors[["target_maximum"]]
    )
    data.table::setorderv(factors, "target_day")
    factors[]
}
# }}}

# Preserve the baseline EPW day order after a temperature signal has produced
# one successful target group.
# temperature__sequence_generate {{{
temperature__sequence_generate <- function(
    data,
    inputs,
    context,
    options
) {
    signal__single_value(data, "Daily temperature")
}
# }}}

# Select and validate only options owned by the shared hourly temperature
# projection contract, excluding signal overrides and header policies.
# temperature__projection_options {{{
temperature__projection_options <- function(options) {
    names <- intersect(
        names(options),
        names(EPW_MORPH_TEMPERATURE_PROJECTION_OPTIONS)
    )
    temperature__backend_options(
        options[names],
        defaults = EPW_MORPH_TEMPERATURE_PROJECTION_OPTIONS,
        label = "Temperature projection",
        unknown_label = "temperature projection"
    )
}
# }}}

# Run one selected hourly projector and assemble the common payload consumed by
# the shared physical closure component.
# temperature__hourly_result {{{
temperature__hourly_result <- function(data, options, projector) {
    checkmate::assert_function(projector)
    options <- temperature__projection_options(options)
    baseline <- data$baseline
    targets <- data$targets
    projected <- projector(
        baseline$template,
        targets,
        value = "dry_bulb_temperature",
        day = "target_day",
        hour = "hour",
        tolerance = options$tolerance
    )
    # The kernel guarantees caller-order output, so this private row key can be
    # added after projection without colliding with its own working column.
    data.table::set(
        projected,
        j = ".daily_row",
        value = seq_len(nrow(projected))
    )
    factors <- temperature__factor_rows(targets, projected)

    # Join target deltas back to every hourly row before physical closure.
    target_columns <- c(
        "target_day",
        "annual_phase",
        "mean_delta",
        "minimum_delta",
        "maximum_delta",
        "dtr_delta"
    )
    hourly <- collapse::join(
        projected,
        targets[, target_columns, with = FALSE],
        on = "target_day",
        how = "left",
        multiple = TRUE,
        suffix = c(".x", ".y"),
        keep.col.order = FALSE,
        verbose = 0L
    )
    data.table::setorderv(hourly, ".daily_row")
    result <- list(
        baseline = baseline,
        targets = targets,
        projected = projected,
        factors = factors,
        hourly = hourly
    )
    # Method adapters may retain their native factors or change functions as
    # inspectable result parts without changing the common hourly contract.
    if (!is.null(data$method_parts)) {
        result$method_parts <- data$method_parts
    }
    if (!is.null(data$full_variable_targets)) {
        result$full_variable_targets <- data$full_variable_targets
        result$resolved_sources <- data$resolved_sources
    }
    result
}
# }}}

# Translate a shared physical result back to the established daily-temperature
# payload. BWS+BTWS reuses it after adding bounded-weather candidates.
# temperature__physics_payload {{{
temperature__physics_payload <- function(data, physical) {
    if (!S7::S7_inherits(physical, EpwPhysicalResult)) {
        cli::cli_abort("{.arg physical} must be an EpwPhysicalResult object.")
    }
    baseline <- data$baseline
    hourly <- data$hourly
    factors <- data$factors
    humidity <- physical@state$humidity
    weather <- data.table::copy(physical@weather)

    method_diagnostic_values <- if ("shape_exponent" %in% names(hourly)) {
        list(
            daily_temperature_shape_exponent = hourly[["shape_exponent"]]
        )
    } else {
        list(
            btws_scale = hourly[["btws_scale"]],
            btws_m = hourly[["btws_m"]],
            btws_n = hourly[["btws_n"]],
            btws_fallback_reason = hourly[["btws_fallback_reason"]]
        )
    }
    diagnostic_values <- c(
        list(
            daily_target_day = hourly[["target_day"]],
            daily_annual_phase = hourly[["annual_phase"]],
            daily_temperature_mean_delta = hourly[["mean_delta"]],
            daily_temperature_minimum_delta = hourly[["minimum_delta"]],
            daily_temperature_maximum_delta = hourly[["maximum_delta"]],
            daily_temperature_dtr_delta = hourly[["dtr_delta"]],
            daily_temperature_dtr_status = hourly[["dtr_status"]],
            daily_temperature_projection_status = hourly[["projection_status"]]
        ),
        method_diagnostic_values,
        list(
            daily_temperature_target_mean = hourly[["target_mean"]],
            daily_temperature_target_minimum = hourly[["target_minimum"]],
            daily_temperature_target_maximum = hourly[["target_maximum"]],
            daily_temperature_projected_mean = hourly[["projected_mean"]],
            daily_temperature_projected_minimum = hourly[["projected_minimum"]],
            daily_temperature_projected_maximum = hourly[["projected_maximum"]],
            daily_temperature_boundary_jump = hourly[["boundary_jump"]],
            daily_temperature_boundary_jump_change = hourly[[
                "boundary_jump_change"
            ]],
            daily_temperature_baseline_specific_humidity = humidity$baseline_specific_humidity,
            daily_temperature_specific_humidity = humidity$specific_humidity,
            daily_temperature_moisture_status = humidity$status
        )
    )
    data.table::set(
        weather,
        j = names(diagnostic_values),
        value = diagnostic_values
    )

    diagnostics <- list()
    if (any(factors[["dtr_status"]] == "inherited_missing_extremes")) {
        diagnostics[[length(diagnostics) + 1L]] <- morpher__diagnostic(
            stage = "runtime",
            severity = "warning",
            code = "daily_temperature_dtr_inherited",
            message = paste(
                "Daily temperature range was inherited from the baseline EPW",
                "because paired future and historical tasmin/tasmax were unavailable."
            ),
            variable_id = "tasmin,tasmax",
            epw_field = "dry_bulb_temperature",
            action = paste(
                "Provide paired daily tasmin and tasmax for both future and",
                "historical periods to adjust the daily temperature range."
            )
        )
    }
    if ("btws_fallback_reason" %in% names(factors)) {
        fallback <- !is.na(factors[["btws_fallback_reason"]]) &
            nzchar(factors[["btws_fallback_reason"]])
        if (any(fallback)) {
            reasons <- sort(unique(
                factors[["btws_fallback_reason"]][fallback]
            ))
            diagnostics[[length(diagnostics) + 1L]] <-
                morpher__diagnostic(
                    stage = "runtime",
                    severity = "warning",
                    code = "btws_mean_shift_fallback",
                    message = sprintf(
                        paste(
                            "BTWS used the additive mean-shift fallback",
                            "for %d target day(s): %s."
                        ),
                        sum(fallback),
                        paste(reasons, collapse = ", ")
                    ),
                    variable_id = "tas,tasmin,tasmax",
                    epw_field = "dry_bulb_temperature",
                    action = paste(
                        "Inspect btws_fallback_reason in the morphed",
                        "data artifact."
                    )
                )
        }
    }
    # Use the correction count produced by the shared physical executor so this
    # component does not independently reinterpret a closure status.
    clipped <- physical@corrections$humidity_saturation_clipped
    if (clipped > 0L) {
        diagnostics[[length(diagnostics) + 1L]] <- morpher__diagnostic(
            stage = "runtime",
            severity = "info",
            code = "daily_temperature_moisture_saturation_clipped",
            message = sprintf(
                "Inherited baseline moisture was clipped to saturation for %d hourly row(s).",
                clipped
            ),
            epw_field = "relative_humidity",
            action = "Inspect daily_temperature_moisture_status in the morphed data artifact."
        )
    }

    result <- list(
        epw = baseline$epw,
        weather = weather,
        projected = data$projected,
        factors = factors,
        diagnostics = morpher__bind_diagnostics(diagnostics)
    )
    if (!is.null(data$method_parts)) {
        result$method_parts <- data$method_parts
    }
    result
}
# }}}

# Close a temperature-only projection through the shared physical policy while
# preserving the existing POWER and BTWS diagnostic columns and messages.
# Handles both representative-year payloads and multi-year year-by-year lists.
# temperature__physics_apply {{{
temperature__physics_apply <- function(
    data,
    inputs,
    context,
    options
) {
    if (isTRUE(data$multi_year)) {
        closed_items <- lapply(data$items, function(item) {
            physical <- epwphys__apply_temperature(
                template = item$baseline$weather,
                temperature = item$hourly[["temperature_projected"]],
                policy = epwphys__policy("preserve_specific_humidity"),
                adapter = "daily_temperature"
            )
            payload <- temperature__physics_payload(item, physical)
            data.table::set(
                payload$weather,
                j = "year",
                value = rep.int(
                    as.integer(item$weather_year),
                    nrow(payload$weather)
                )
            )
            payload$weather_year <- as.integer(item$weather_year)
            payload
        })
        return(list(
            multi_year = TRUE,
            years = data$years,
            items = closed_items,
            baseline = data$baseline,
            method_parts = data$method_parts
        ))
    }
    if (!is.null(data$full_variable_targets)) {
        return(daily_morph__physics_apply(
            data = data,
            options = daily_morph__options(options),
            context = context
        ))
    }
    physical <- epwphys__apply_temperature(
        template = data$baseline$weather,
        temperature = data$hourly[["temperature_projected"]],
        policy = epwphys__policy("preserve_specific_humidity"),
        adapter = "daily_temperature"
    )
    temperature__physics_payload(data, physical)
}
# }}}

# Assemble the shared physics-closed payload into the existing backend result
# contract (epw_morph_result for representative-year, WeatherSequenceResult for
# multi_year) while leaving persistent file writes to EpwMorpher.
# temperature__output_write {{{
temperature__output_write <- function(
    data,
    inputs,
    context,
    options,
    stages
) {
    if (isTRUE(data$multi_year)) {
        members <- lapply(data$items, function(item) {
            sequence__member(
                data = item$weather,
                weather_year = item$weather_year,
                sequence_id = sprintf("year_%d", as.integer(item$weather_year)),
                calendar = "epw_365_day",
                provenance = list(
                    weather_year = as.integer(item$weather_year),
                    n_days = as.integer(nrow(item$factors))
                )
            )
        })
        diags <- morpher__bind_diagnostics(lapply(
            data$items,
            `[[`,
            "diagnostics"
        ))
        parts <- list(
            daily_targets = stats::setNames(
                lapply(data$items, `[[`, "factors"),
                as.character(data$years)
            ),
            runtime_diagnostics = diags
        )
        if (!is.null(data$method_parts)) {
            parts <- c(parts, data$method_parts)
        }
        return(sequence__result(
            context,
            members,
            output_type = "multi_year",
            parts = parts,
            diagnostics = diags,
            provenance = list(
                method = "daily_temperature_epw_result",
                target_calendar = "epw_365_day",
                weather_years = as.integer(data$years)
            )
        ))
    }
    parts <- list(
        temperature = data$projected,
        daily_targets = data$factors
    )
    if (!is.null(data$method_parts)) {
        parts <- c(parts, data$method_parts)
    }
    epw_morph_result(
        context,
        epw = data$epw,
        data = data$weather,
        parts = parts,
        diagnostics = data$diagnostics,
        factors = data$factors
    )
}
# }}}

# Pipeline stage wrapper for daily_temperature_epw_result that tags the exact
# output kind ("epw_morph_result" vs "weather_sequence_result") in
# WeatherStageResult.
# temperature__output_stage_write {{{
temperature__output_stage_write <- function(
    data,
    inputs,
    context,
    options,
    stages
) {
    res <- temperature__output_write(data, inputs, context, options, stages)
    kind <- if (S7::S7_inherits(res, WeatherSequenceResult)) {
        "weather_sequence_result"
    } else {
        "epw_morph_result"
    }
    WeatherStageResult(
        stage = "output",
        component = "daily_temperature_epw_result",
        kind = kind,
        value = res
    )
}
# }}}

# Apply the constrained 24-hour projection to the preserved EPW sequence and
# retain hourly and daily closure values for the later physics stage.
# temperature__constrained_hourly_reconstruct {{{
temperature__constrained_hourly_reconstruct <- function(
    data,
    inputs,
    context,
    options
) {
    if (isTRUE(data$multi_year)) {
        hourly_items <- lapply(data$items, function(item) {
            res <- temperature__hourly_result(
                item,
                options,
                daily__project_temperature
            )
            res$weather_year <- as.integer(item$weather_year)
            res
        })
        return(list(
            multi_year = TRUE,
            years = data$years,
            items = hourly_items,
            baseline = data$baseline,
            method_parts = data$method_parts
        ))
    }
    temperature__hourly_result(
        data,
        options,
        daily__project_temperature
    )
}
# }}}

# Build the sequence, hourly, physics, and output components shared by every
# workflow that produces the package's daily temperature target representation.
# temperature__component_specs {{{
temperature__component_specs <- function() {
    template <- component__input_requirement(
        "weather_template",
        representations = "epw",
        frequencies = "hour",
        calendars = "gregorian"
    )
    list(
        sequence = component__spec(
            name = "preserve_epw_sequence",
            stage = "sequence",
            label = "Preserve baseline EPW day sequence",
            required_inputs = list(weather_template = template),
            input_kinds = "daily_temperature_targets",
            output_kinds = "daily_temperature_sequence",
            scopes = "multivariate",
            operations = list(
                generate = temperature__sequence_generate
            )
        ),
        hourly = component__spec(
            name = "constrained_daily_temperature",
            stage = "hourly",
            label = "Constrained 24-hour temperature reconstruction",
            required_inputs = list(weather_template = template),
            input_kinds = "daily_temperature_sequence",
            output_kinds = "hourly_temperature_projected",
            scopes = "multivariate",
            operations = list(
                reconstruct = temperature__constrained_hourly_reconstruct
            ),
            metadata = list(
                reconstruction = "constrained_daily_temperature"
            )
        ),
        physics = component__spec(
            name = "specific_humidity_closure",
            stage = "physics",
            label = "Specific-humidity temperature closure",
            required_inputs = list(weather_template = template),
            input_kinds = "hourly_temperature_projected",
            output_kinds = "hourly_weather_closed",
            scopes = "multivariate",
            operations = list(
                apply = temperature__physics_apply
            ),
            metadata = list(
                physical_policies = "preserve_specific_humidity"
            )
        ),
        output = component__spec(
            name = "daily_temperature_epw_result",
            stage = "output",
            label = "Daily temperature EPW result",
            required_inputs = list(weather_template = template),
            input_kinds = "hourly_weather_closed",
            output_kinds = c("epw_morph_result", "weather_sequence_result"),
            scopes = "multivariate",
            operations = list(
                write = temperature__output_stage_write
            ),
            metadata = list(
                target_calendar = "epw_365_day"
            )
        )
    )
}
# }}}

# Register the method-neutral temperature-to-EPW components once while
# preserving any explicit process-local extensions under the same keys.
# temperature__register_components {{{
temperature__register_components <- function() {
    component__register_builtins(temperature__component_specs())
}
# }}}

# vim: fdm=marker :
