#' @include weather-temperature.R component-temperature-epw.R
NULL

# Daily weather morphing backend
# Supports default full-variable EPW morphing (`variables = "all"`) across
# temperature, humidity, pressure, wind, solar/infrared radiation, sky cover,
# and precipitation with ASHRAE closure, plus an opt-in lightweight
# temperature-only mode (`variables = "temperature"`).
EPW_MORPH_DAILY_TEMPERATURE_METHODS <- c(tdb = "constrained")

# The BTWS composition requires all three temperature statistics because the
# hourly projection preserves separate mean, minimum, and maximum targets
# rather than inheriting a missing daily range.
EPW_MORPH_DAILY_TEMPERATURE_BTWS_METHODS <- c(tdb = "btws")

# The daily POWER and BTWS recipes add their circular-window setting to the
# method-neutral temperature output controls.
EPW_MORPH_DAILY_TEMPERATURE_OPTIONS <- c(
    list(window_days = 31L),
    EPW_MORPH_TEMPERATURE_OPTIONS
)

# Validate and complete the JSON-safe options used by foreground, background,
# and resumed daily morphing recipes (both `variables = "all"` and
# `variables = "temperature"`).
# daily__temperature_backend_options {{{
daily__temperature_backend_options <- function(options = NULL) {
    daily_morph__options(options)
}
# }}}

# Normalize the three role-addressable sources before calendar mapping. This
# stage is the only daily-morphing component that interprets raw source
# representations and units.
# daily__temperature_preprocess_apply {{{
daily__temperature_preprocess_apply <- function(
    inputs,
    context,
    options
) {
    morpher__validate_context(context)
    options <- daily__temperature_backend_options(options)
    if (identical(options$variables, "all")) {
        return(daily_morph__preprocess_inputs(inputs, options))
    }
    temperature__preprocess_inputs(inputs, options)
}
# }}}

# Map future and historical daily sources onto the common 365-day phase grid,
# then build the aligned role payload consumed by the signal kernel.
# daily__temperature_calendar_apply {{{
daily__temperature_calendar_apply <- function(
    data,
    inputs,
    context,
    options
) {
    future <- daily__temperature_source(
        data$future,
        "future climate",
        character()
    )
    historical <- daily__temperature_source(
        data$historical,
        "historical climate",
        character()
    )
    fut_agg <- climate_agg__for_role(
        data$options$climate_aggregate,
        role = "model_future",
        available_years = climate_agg__resolve_years(data$future)
    )
    hist_agg <- climate_agg__for_role(
        data$options$climate_aggregate,
        role = "model_historical",
        available_years = climate_agg__resolve_years(data$historical)
    )
    future_climatology <- daily__temperature_climatology(
        future,
        character(),
        data$options$window_days,
        365L,
        climate_aggregate = fut_agg
    )
    historical_climatology <- daily__temperature_climatology(
        historical,
        character(),
        data$options$window_days,
        365L,
        climate_aggregate = hist_agg
    )
    if (
        identical(data$options$variables, "all") &&
            !is.null(data$resolved_sources)
    ) {
        active_vars <- data$resolved_sources$active_variables
        attr(future_climatology, "daily_morph_extra") <- list(
            climatology = daily_morph__climatology(
                data$future,
                variables = active_vars,
                window_days = data$options$window_days,
                target_year_days = 365L,
                climate_aggregate = fut_agg
            ),
            resolved_sources = data$resolved_sources
        )
        attr(historical_climatology, "daily_morph_extra") <- list(
            climatology = daily_morph__climatology(
                data$historical,
                variables = active_vars,
                window_days = data$options$window_days,
                target_year_days = 365L,
                climate_aggregate = hist_agg
            )
        )
    }
    list(signal__group(
        inputs = list(
            weather_template = data$baseline,
            model_historical = historical_climatology,
            model_future = future_climatology
        ),
        variables = "tas"
    ))
}
# }}}

# Calculate future-minus-historical daily mean and range changes from calendar-
# aligned climatologies. Calendar interpretation is intentionally absent here.
# daily__temperature_signal_apply_group {{{
daily__temperature_signal_apply_group <- function(
    inputs,
    settings,
    key
) {
    out <- list(
        baseline = inputs$weather_template,
        targets = daily__temperature_target_changes(
            inputs$model_future,
            inputs$model_historical
        )
    )
    fut_extra <- attr(inputs$model_future, "daily_morph_extra")
    hist_extra <- attr(inputs$model_historical, "daily_morph_extra")
    if (!is.null(fut_extra) && !is.null(hist_extra)) {
        out$full_variable_targets <- daily_morph__variable_targets(
            future_clim = fut_extra$climatology,
            historical_clim = hist_extra$climatology,
            resolved_sources = fut_extra$resolved_sources
        )
        out$resolved_sources <- fut_extra$resolved_sources
    }
    out
}
# }}}

# Build the components that implement the daily temperature signal. Shared
# sequence, hourly POWER, physics, and output components live in
# component-temperature-epw.R.
# daily__temperature_component_specs {{{
daily__temperature_component_specs <- function() {
    template <- component__input_requirement(
        "weather_template",
        representations = "epw",
        frequencies = "hour",
        calendars = "gregorian"
    )
    historical <- component__input_requirement(
        "model_historical",
        representations = "series",
        frequencies = "day",
        variable_sets = "tas"
    )
    future <- component__input_requirement(
        "model_future",
        representations = "series",
        frequencies = "day",
        variable_sets = "tas"
    )
    complete_inputs <- list(
        weather_template = template,
        model_historical = historical,
        model_future = future
    )

    list(
        preprocess = component__spec(
            name = "daily_temperature_inputs",
            stage = "preprocess",
            label = "Daily temperature input normalization",
            required_inputs = complete_inputs,
            input_kinds = "role_inputs",
            output_kinds = "daily_temperature_preprocessed",
            scopes = "multivariate",
            operations = list(
                apply = daily__temperature_preprocess_apply
            )
        ),
        calendar = component__spec(
            name = "daily_temperature_calendar",
            stage = "calendar",
            label = "Calendar-neutral daily temperature climatology",
            required_inputs = complete_inputs,
            input_kinds = "daily_temperature_preprocessed",
            output_kinds = "calendar_indexed_temperature",
            scopes = "multivariate",
            operations = list(
                apply = daily__temperature_calendar_apply
            )
        ),
        signal = signal__component(
            name = "daily_temperature_delta",
            label = "Daily temperature delta change",
            required_inputs = complete_inputs,
            input_kinds = "calendar_indexed_temperature",
            output_kinds = "daily_temperature_targets",
            scopes = "multivariate",
            profiles = list(signal__variable_profile(
                "tas",
                evidence = "experimental",
                references = c(
                    "https://doi.org/10.1016/j.dib.2025.111667",
                    "https://github.com/ideas-lab-nus/epwshiftr/pull/141"
                )
            )),
            apply_group = daily__temperature_signal_apply_group
        )
    )
}
# }}}

# Register built-in daily temperature components once without replacing an
# existing implementation under the same stable registry key.
# daily__register_temperature_components {{{
daily__register_temperature_components <- function() {
    temperature__register_components()
    component__register_builtins(daily__temperature_component_specs())
}
# }}}

# Return a seven-stage daily temperature pipeline with an explicitly selected
# hourly reconstruction component. The climate signal and all other stages stay
# identical so either projection can reuse the same surrounding workflow.
# daily__temperature_pipeline {{{
daily__temperature_pipeline <- function(
    reconstruction = c("power", "btws")
) {
    reconstruction <- match.arg(reconstruction)
    daily__register_temperature_components()
    hourly <- "constrained_daily_temperature"
    if (identical(reconstruction, "btws")) {
        btws__register_hourly_component()
        hourly <- "btws_temperature_projection"
    }
    pipeline__spec(list(
        preprocess = "daily_temperature_inputs",
        calendar = "daily_temperature_calendar",
        signal = "daily_temperature_delta",
        sequence = "preserve_epw_sequence",
        hourly = hourly,
        physics = "specific_humidity_closure",
        output = "daily_temperature_epw_result"
    ))
}
# }}}

# vim: fdm=marker :
