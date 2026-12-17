#' @include weather-temperature.R
NULL

# Ek daily temperature workflow
# The first Ek implementation is deliberately temperature-only. The paper's
# prose and Table 2 disagree for wind and cloud, so those variables remain
# unsupported until their transformations can be reproduced without invention.
EPW_MORPH_EK_DAILY_TEMPERATURE_METHODS <- c(tdb = "daily_mean_dtr")

# Dry-bulb temperature uses paired daily extrema. Humidity fields are either
# preserved in paper-faithful mode or closed by the harmonized policy later.
EPW_MORPH_EK_DAILY_TEMPERATURE_RULES <- data.table::data.table(
    step = c("tdb", "rh", "tdew"),
    epw_field = c(
        "dry_bulb_temperature",
        "relative_humidity",
        "dew_point_temperature"
    ),
    variable_id = c("tasmin,tasmax", NA_character_, NA_character_),
    optional_variable_id = NA_character_,
    method = c("daily_mean_dtr", "policy", "policy"),
    required = c(TRUE, FALSE, FALSE),
    derived = c(FALSE, TRUE, TRUE),
    method_choices = list("daily_mean_dtr", "policy", "policy")
)

# Ek does not publish a smoothing window. These options therefore contain only
# numerical tolerance and the shared deterministic EPW-header policies.
EPW_MORPH_EK_DAILY_TEMPERATURE_OPTIONS <- EPW_MORPH_TEMPERATURE_OPTIONS

# Validate Ek settings through the shared temperature validator without
# exposing the injected daily-window value to the method itself.
# ek__daily_temperature_options {{{
ek__daily_temperature_options <- function(options = NULL) {
    temperature__backend_options(
        options,
        defaults = EPW_MORPH_EK_DAILY_TEMPERATURE_OPTIONS,
        label = "Ek daily temperature"
    )
}
# }}}

# Normalize one native-calendar year onto the 365 EPW phase grid with circular
# linear interpolation. This is a calendar adapter, not a smoothing window:
# every target value is determined by the two adjacent native-calendar days.
# ek__interpolate_calendar_year {{{
ek__interpolate_calendar_year <- function(annual_phase, value, target_phase) {
    annual_phase <- daily__check_phase(annual_phase)
    checkmate::assert_numeric(
        value,
        finite = TRUE,
        any.missing = FALSE
    )
    checkmate::assert_numeric(
        target_phase,
        lower = 0,
        upper = 1,
        finite = TRUE,
        any.missing = FALSE
    )
    if (
        length(annual_phase) != length(value) ||
            length(annual_phase) < 3L
    ) {
        cli::cli_abort(
            "Each Ek calendar year must contain at least three aligned daily values."
        )
    }

    order <- order(annual_phase)
    annual_phase <- annual_phase[order]
    value <- as.numeric(value[order])
    if (anyDuplicated(annual_phase)) {
        cli::cli_abort(
            "Each Ek variable and calendar year must contain one value per annual phase."
        )
    }

    # Extend one cycle on both sides so interpolation across New Year is
    # continuous and does not privilege a Gregorian January 1 boundary.
    daily__circular_interpolate(annual_phase, value, target_phase)
}
# }}}

# Reproduce Ek's day-of-year baseline construction while adapting each native
# CF calendar year to the common 365-day coordinate before averaging years.
# ek__daily_temperature_climatology {{{
ek__daily_temperature_climatology <- function(
    data,
    name,
    climate_aggregate = NULL
) {
    agg_spec <- climate_agg__normalize(climate_aggregate)
    use_default <- climate_agg__is_default_mean(agg_spec)
    checkmate::assert_data_frame(data)
    checkmate::assert_string(name, min.chars = 1L)
    required <- c("variable_id", "annual_phase", "value")
    missing <- setdiff(required, names(data))
    if (length(missing)) {
        cli::cli_abort(
            "{.arg {name}} is missing Ek daily column{?s}: {.val {missing}}."
        )
    }

    source <- data.table::as.data.table(data.table::copy(data))
    source <- morpher__resolve_calendar_columns(source)
    if (!"year" %in% names(source) || anyNA(source[["year"]])) {
        cli::cli_abort(
            "{.arg {name}} must provide a source-calendar year for every daily value."
        )
    }
    source <- source[
        get("variable_id") %in% c("tasmin", "tasmax")
    ]
    variables <- sort(unique(as.character(source[["variable_id"]])))
    missing_variables <- setdiff(c("tasmin", "tasmax"), variables)
    if (length(missing_variables)) {
        cli::cli_abort(
            "{.arg {name}} is missing required variable{?s}: {.val {missing_variables}}."
        )
    }
    source_phase <- daily__check_phase(
        source[["annual_phase"]],
        sprintf("%s annual_phase", name)
    )
    source_value <- as.numeric(source[["value"]])
    if (any(!is.finite(source_value))) {
        cli::cli_abort(
            "{.arg {name}} must contain finite daily temperature values."
        )
    }
    data.table::set(source, j = "annual_phase", value = source_phase)
    data.table::set(source, j = "value", value = source_value)

    target_phase <- daily__phase_grid(365L)
    yearly <- source[,
        data.table::data.table(
            target_day = seq_len(365L),
            annual_phase = target_phase,
            value = ek__interpolate_calendar_year(
                .SD[["annual_phase"]],
                .SD[["value"]],
                target_phase
            )
        ),
        by = c("variable_id", "year"),
        .SDcols = c("annual_phase", "value")
    ]

    # Ek used 30-year periods. The package records the actual contributing
    # years rather than silently rejecting shorter controlled test periods.
    climatology <- yearly[,
        list(
            climatology = if (use_default) {
                mean(.SD[["value"]])
            } else {
                climate_agg__apply_vector(
                    .SD[["value"]],
                    years = .SD[["year"]],
                    spec = agg_spec
                )
            },
            n_years = .N
        ),
        by = c("variable_id", "target_day", "annual_phase"),
        .SDcols = c("value", "year")
    ]
    if (!use_default) {
        piv <- collapse::pivot(
            climatology,
            ids = "target_day",
            values = "climatology",
            names = "variable_id",
            how = "wider",
            FUN = "first",
            sort = FALSE
        )
        if (all(c("tasmin", "tasmax") %in% names(piv))) {
            mid <- (piv[["tasmin"]] + piv[["tasmax"]]) / 2
            repaired <- climate_agg__repair_temp_order(
                mid,
                piv[["tasmin"]],
                piv[["tasmax"]]
            )
            if (repaired$n_repaired > 0L) {
                cli::cli_warn(
                    sprintf(
                        "Non-linear climate aggregation (%s) inverted tasmin <= tasmax on %d %s Ek daily climatology day(s); clamped inverted extrema to midpoint.",
                        agg_spec@id,
                        repaired$n_repaired,
                        name
                    ),
                    class = "epwshiftr_climate_aggregate_temp_order_repaired"
                )
                min_rows <- collapse::whichv(
                    climatology[["variable_id"]],
                    "tasmin"
                )
                idx <- collapse::fmatch(
                    climatology[["target_day"]][min_rows],
                    piv[["target_day"]],
                    overid = 2L
                )
                data.table::set(
                    climatology,
                    i = min_rows,
                    j = "climatology",
                    value = repaired$tasmin[idx]
                )
                max_rows <- collapse::whichv(
                    climatology[["variable_id"]],
                    "tasmax"
                )
                idx <- collapse::fmatch(
                    climatology[["target_day"]][max_rows],
                    piv[["target_day"]],
                    overid = 2L
                )
                data.table::set(
                    climatology,
                    i = max_rows,
                    j = "climatology",
                    value = repaired$tasmax[idx]
                )
            }
        }
    }
    data.table::setorderv(
        climatology,
        c("variable_id", "target_day")
    )
    climatology[]
}
# }}}

# Convert aligned tasmin/tasmax baselines into Ek temperature change factors.
# The relative DTR change is the Belcher-compatible interpretation that makes
# zero climate change an identity and satisfies the mean/variance statements
# accompanying Ek equation (5).
# ek__daily_temperature_factors {{{
ek__daily_temperature_factors <- function(
    future_climatology,
    historical_climatology,
    tolerance = 1e-8
) {
    checkmate::assert_data_frame(future_climatology)
    checkmate::assert_data_frame(historical_climatology)
    checkmate::assert_number(tolerance, lower = 0, finite = TRUE)
    keys <- c("variable_id", "target_day", "annual_phase")
    aligned <- collapse::join(
        data.table::as.data.table(future_climatology),
        data.table::as.data.table(historical_climatology),
        on = keys,
        how = "full",
        multiple = TRUE,
        suffix = c("_future", "_historical"),
        verbose = 0L,
        overid = 2L
    )
    required <- c(
        "climatology_future",
        "climatology_historical",
        "n_years_future",
        "n_years_historical"
    )
    missing <- setdiff(required, names(aligned))
    if (
        length(missing) ||
            nrow(aligned) != 730L ||
            any(!is.finite(aligned[["climatology_future"]])) ||
            any(!is.finite(aligned[["climatology_historical"]]))
    ) {
        cli::cli_abort(
            "Matching future and historical Ek tasmin/tasmax climatologies are required for all 365 target days."
        )
    }

    factors <- data.table::data.table(
        target_day = seq_len(365L),
        annual_phase = daily__phase_grid(365L)
    )
    for (variable in c("tasmin", "tasmax")) {
        rows <- aligned[aligned[["variable_id"]] == variable]
        rows <- rows[match(factors[["target_day"]], rows[["target_day"]])]
        statistic <- if (identical(variable, "tasmin")) {
            "minimum"
        } else {
            "maximum"
        }
        for (period in c("future", "historical")) {
            data.table::set(
                factors,
                j = sprintf("%s_%s", period, statistic),
                value = rows[[sprintf("climatology_%s", period)]]
            )
            data.table::set(
                factors,
                j = sprintf("n_years_%s_%s", period, statistic),
                value = as.integer(rows[[sprintf("n_years_%s", period)]])
            )
        }
    }

    invalid <- factors[["future_maximum"]] < factors[["future_minimum"]] |
        factors[["historical_maximum"]] < factors[["historical_minimum"]]
    if (any(invalid)) {
        cli::cli_abort(
            "Ek daily extrema must satisfy {.val tasmax >= tasmin} in both periods."
        )
    }

    historical_mean <- (factors[["historical_minimum"]] +
        factors[["historical_maximum"]]) /
        2
    future_mean <- (factors[["future_minimum"]] +
        factors[["future_maximum"]]) /
        2
    historical_dtr <- factors[["historical_maximum"]] -
        factors[["historical_minimum"]]
    future_dtr <- factors[["future_maximum"]] -
        factors[["future_minimum"]]
    adjusted <- historical_dtr > tolerance
    relative_change <- rep.int(0, nrow(factors))
    relative_change[adjusted] <- (future_dtr[adjusted] -
        historical_dtr[adjusted]) /
        historical_dtr[adjusted]

    values <- list(
        historical_mean = historical_mean,
        future_mean = future_mean,
        historical_dtr = historical_dtr,
        future_dtr = future_dtr,
        mean_delta = future_mean - historical_mean,
        dtr_relative_change = relative_change,
        dtr_ratio = 1 + relative_change,
        dtr_status = data.table::fifelse(
            adjusted,
            "adjusted",
            "inherited_zero_historical_dtr"
        )
    )
    for (column in names(values)) {
        data.table::set(factors, j = column, value = values[[column]])
    }
    factors[]
}
# }}}

# Apply Ek equation (5) day by day using relative DTR change as the anomaly
# multiplier: x = x0 + delta_mean + alpha_dtr * (x0 - daily_mean_x0).
# ek__hourly_reconstruct {{{
ek__hourly_reconstruct <- function(data, options = NULL) {
    options <- ek__daily_temperature_options(options)
    baseline <- data$baseline
    targets <- data.table::as.data.table(data.table::copy(data$targets))
    template <- data.table::as.data.table(
        data.table::copy(baseline$template)
    )
    target_index <- match(
        template[["target_day"]],
        targets[["target_day"]]
    )
    if (anyNA(target_index)) {
        cli::cli_abort(
            "Ek factors must cover every baseline EPW target day."
        )
    }

    projected_value <- numeric(nrow(template))
    daily_rows <- vector("list", 365L)
    for (target_day in seq_len(365L)) {
        index <- which(template[["target_day"]] == target_day)
        factor <- targets[target_day]
        baseline_value <- template[["dry_bulb_temperature"]][index]
        baseline_mean <- mean(baseline_value)
        relative_change <- factor[["dtr_relative_change"]]
        if (!identical(factor[["dtr_status"]], "adjusted")) {
            relative_change <- 0
        }

        # This form preserves the original hourly timing and ranks while
        # changing the daily mean and range by the model-derived factors.
        projected <- baseline_value +
            factor[["mean_delta"]] +
            relative_change * (baseline_value - baseline_mean)
        projected_value[index] <- projected
        daily_rows[[target_day]] <- data.table::data.table(
            target_day = target_day,
            annual_phase = factor[["annual_phase"]],
            baseline_mean = baseline_mean,
            baseline_minimum = min(baseline_value),
            baseline_maximum = max(baseline_value),
            baseline_dtr = max(baseline_value) - min(baseline_value),
            target_mean = baseline_mean + factor[["mean_delta"]],
            target_dtr = (max(baseline_value) - min(baseline_value)) *
                factor[["dtr_ratio"]],
            projected_mean = mean(projected),
            projected_minimum = min(projected),
            projected_maximum = max(projected),
            projected_dtr = max(projected) - min(projected),
            projection_status = if (
                identical(
                    factor[["dtr_status"]],
                    "adjusted"
                )
            ) {
                "daily_mean_dtr"
            } else {
                "mean_shift_zero_historical_dtr"
            }
        )
    }
    factors <- collapse::join(
        targets,
        data.table::rbindlist(daily_rows),
        on = c("target_day", "annual_phase"),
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
        j = "dtr_closure_error",
        value = factors[["projected_dtr"]] - factors[["target_dtr"]]
    )

    projected <- data.table::copy(template)
    data.table::set(
        projected,
        j = "temperature_projected",
        value = projected_value
    )
    hourly_columns <- c(
        "annual_phase",
        "mean_delta",
        "dtr_relative_change",
        "dtr_ratio",
        "dtr_status"
    )
    for (column in hourly_columns) {
        data.table::set(
            projected,
            j = column,
            value = targets[[column]][target_index]
        )
    }

    daily_first_baseline <- template[,
        .SD[["dry_bulb_temperature"]][[1L]],
        by = "target_day",
        .SDcols = "dry_bulb_temperature"
    ][["V1"]]
    daily_last_baseline <- template[,
        .SD[["dry_bulb_temperature"]][[.N]],
        by = "target_day",
        .SDcols = "dry_bulb_temperature"
    ][["V1"]]
    daily_first_projected <- projected[,
        .SD[["temperature_projected"]][[1L]],
        by = "target_day",
        .SDcols = "temperature_projected"
    ][["V1"]]
    daily_last_projected <- projected[,
        .SD[["temperature_projected"]][[.N]],
        by = "target_day",
        .SDcols = "temperature_projected"
    ][["V1"]]
    baseline_jump <- daily_first_baseline -
        daily__cyclic_previous(daily_last_baseline)
    projected_jump <- daily_first_projected -
        daily__cyclic_previous(daily_last_projected)
    jump_change <- projected_jump - baseline_jump
    for (column in c(
        "boundary_jump",
        "boundary_jump_change",
        "projection_status"
    )) {
        values <- switch(
            column,
            boundary_jump = projected_jump,
            boundary_jump_change = jump_change,
            projection_status = factors[["projection_status"]]
        )
        data.table::set(
            factors,
            j = column,
            value = values
        )
        data.table::set(
            projected,
            j = column,
            value = values[match(
                projected[["target_day"]],
                factors[["target_day"]]
            )]
        )
    }
    data.table::setorderv(factors, "target_day")

    list(
        baseline = baseline,
        targets = targets,
        projected = projected,
        factors = factors,
        hourly = projected,
        options = options
    )
}
# }}}

# Select paper-faithful humidity preservation or shared humidity closure
# without changing the preceding Ek signal and hourly transformation.
# ek__physics_apply {{{
ek__physics_apply <- function(data, context) {
    hourly <- data$hourly
    factors <- data$factors
    extra_diagnostics <- list()
    fallback <- factors[["dtr_status"]] == "inherited_zero_historical_dtr"
    if (any(fallback)) {
        extra_diagnostics[[1L]] <- morpher__diagnostic(
            stage = "runtime",
            severity = "warning",
            code = "ek_zero_historical_model_dtr",
            message = sprintf(
                "Ek inherited the baseline EPW DTR for %d target day(s) with zero historical model DTR.",
                sum(fallback)
            ),
            variable_id = "tasmin,tasmax",
            epw_field = "dry_bulb_temperature",
            action = "Inspect ek_temperature_dtr_status."
        )
    }
    closed <- temperature__policy_physics_apply(
        baseline = data$baseline,
        temperature = hourly[["temperature_projected"]],
        policy_recipe = context$recipe,
        adapter = "ek_daily_temperature",
        prefix = "ek",
        label = "Ek",
        hourly_cols = list(
            ek_target_day = hourly[["target_day"]],
            ek_annual_phase = hourly[["annual_phase"]],
            ek_temperature_mean_delta = hourly[["mean_delta"]],
            ek_temperature_dtr_relative_change = hourly[[
                "dtr_relative_change"
            ]],
            ek_temperature_dtr_ratio = hourly[["dtr_ratio"]],
            ek_temperature_dtr_status = hourly[["dtr_status"]],
            ek_temperature_projection_status = hourly[["projection_status"]],
            ek_temperature_boundary_jump = hourly[["boundary_jump"]],
            ek_temperature_boundary_jump_change = hourly[[
                "boundary_jump_change"
            ]]
        ),
        inconsistent_code = "ek_temperature_only_state_not_closed",
        inconsistent_message = "The Ek paper-faithful mode left %d hourly humidity state(s) inconsistent with projected dry-bulb temperature.",
        extra_diagnostics = extra_diagnostics
    )

    settings <- list(
        climatology = "per-year daily values averaged after 365-phase mapping",
        smoothing = "none",
        temperature_mean = "(tasmin + tasmax) / 2",
        dtr_relative_change = paste(
            "(DTR_future - DTR_historical) / DTR_historical"
        ),
        hourly_equation = paste(
            "x0 + delta_mean + alpha_dtr *",
            "(x0 - baseline_daily_mean)"
        ),
        physical_policy = closed$physical_policy
    )

    list(
        epw = closed$epw,
        weather = closed$weather,
        projected = data$projected,
        factors = factors,
        diagnostics = closed$diagnostics,
        settings = settings
    )
}
# }}}

# Execute the Ek daily temperature change-factor workflow directly on a
# canonical morphing context and return a standard epw_morph_result.
# ek__run {{{
ek__run <- function(context, backend = NULL) {
    morpher__validate_context(context)
    options <- ek__daily_temperature_options(context$recipe$options)
    prepared <- temperature__preprocess_inputs(context$inputs, options)
    future_climatology <- ek__daily_temperature_climatology(
        prepared$future,
        "future climate",
        climate_aggregate = climate_agg__for_role(
            options$climate_aggregate,
            role = "model_future",
            available_years = climate_agg__resolve_years(prepared$future)
        )
    )
    historical_climatology <- ek__daily_temperature_climatology(
        prepared$historical,
        "historical climate",
        climate_aggregate = climate_agg__for_role(
            options$climate_aggregate,
            role = "model_historical",
            available_years = climate_agg__resolve_years(prepared$historical)
        )
    )
    targets <- ek__daily_temperature_factors(
        future_climatology,
        historical_climatology,
        options$tolerance
    )
    hourly <- ek__hourly_reconstruct(
        list(baseline = prepared$baseline, targets = targets),
        options = options
    )
    closed <- ek__physics_apply(hourly, context = context)
    epw_morph_result(
        context,
        epw = closed$epw,
        data = closed$weather,
        parts = list(
            temperature = closed$projected,
            factors = closed$factors,
            settings = closed$settings
        ),
        diagnostics = closed$diagnostics,
        factors = closed$factors
    )
}
# }}}

# vim: fdm=marker :
