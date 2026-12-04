#' @include component-hourly-weather-interpolation.R epw-morph-context.R
NULL

# The published workflow bias-adjusts six canonical signals after reconstructing
# seven raw CMIP model variables on a common hourly lattice.
HOURLY_KQDM_SIGNAL_VARIABLES <- c(
    "tas",
    "ps",
    "hurs",
    "sfcWind",
    "rsds",
    "rsdsdiff"
)

HOURLY_KQDM_MODEL_VARIABLES <- c(
    "tas",
    "ps",
    "huss",
    "uas",
    "vas",
    "rsds",
    "rsdsdiff"
)

# CMIP6 stores instantaneous state and wind fields under `3hrPt`, averaged
# radiation fluxes under `3hr`, and optional temperature extrema under `day`.
HOURLY_KQDM_MODEL_FREQUENCIES <- c(
    tas = "3hrPt",
    ps = "3hrPt",
    huss = "3hrPt",
    uas = "3hrPt",
    vas = "3hrPt",
    rsds = "3hr",
    rsdsdiff = "3hr",
    tasmin = "day",
    tasmax = "day"
)

HOURLY_KQDM_CANONICAL_UNITS <- c(
    tas = "K",
    ps = "Pa",
    huss = "1",
    hurs = "%",
    uas = "m/s",
    vas = "m/s",
    sfcWind = "m/s",
    rsds = "W/m^2",
    rsdsdiff = "W/m^2",
    rlds = "W/m^2"
)

# Convert every signal or raw-model variable to one method-owned unit before
# roles are aligned, avoiding false mismatches between equivalent unit labels.
# hourly_kqdm_input__canonical_units {{{
hourly_kqdm_input__canonical_units <- function(data, role, expected) {
    data <- data.table::as.data.table(data.table::copy(data))
    present <- collapse::funique(
        as.character(data[["variable_id"]]),
        sort = TRUE
    ) |>
        collapse::na_rm()
    if (!setequal(present, expected)) {
        missing <- setdiff(expected, present)
        unexpected <- setdiff(present, expected)
        cli::cli_abort(c(
            "Role {.val {role}} does not match the hourly kernel QDM input contract.",
            "i" = "Missing variable(s): {.val {missing}}.",
            "i" = "Unexpected variable(s): {.val {unexpected}}."
        ))
    }
    for (variable in expected) {
        rows <- collapse::whichv(data[["variable_id"]], variable)
        raw_units <- collapse::funique(data[["units"]][rows])
        aliases <- collapse::funique(physical_units__alias(raw_units))
        if (length(aliases) != 1L || is.na(aliases)) {
            cli::cli_abort(
                "Role {.val {role}} variable {.val {variable}} must use one supported unit."
            )
        }
        target <- HOURLY_KQDM_CANONICAL_UNITS[[variable]]
        converted <- physical_units__convert_checked(
            data[["value"]][rows],
            aliases,
            target,
            variable = variable
        )
        if (!isTRUE(converted$ok)) {
            cli::cli_abort("{converted$message}")
        }
        data.table::set(data, i = rows, j = "value", value = converted$value)
        data.table::set(data, i = rows, j = "units", value = target)
    }
    data[]
}
# }}}

# Derive scalar wind and meteorological direction from aligned reconstructed
# eastward and northward model components while preserving source metadata.
# hourly_kqdm_input__wind_rows {{{
hourly_kqdm_input__wind_rows <- function(data, role) {
    required <- c("variable_id", "time", "value", "units")
    missing <- setdiff(required, names(data))
    if (length(missing)) {
        cli::cli_abort(
            "Role {.val {role}} cannot derive wind because column(s) are missing: {.val {missing}}."
        )
    }
    key <- intersect(
        c(
            "source_id",
            "experiment_id",
            "variant_label",
            "frequency",
            "table_id",
            "grid_label",
            "site_id",
            "time"
        ),
        names(data)
    )
    if (!"time" %in% key) {
        cli::cli_abort(
            "Role {.val {role}} cannot derive wind without aligned times."
        )
    }

    # Duplicate rows from overlapping source files are harmless only when
    # their component values agree exactly at the same identity and time.
    prepare <- function(variable) {
        idx <- collapse::whichv(data[["variable_id"]], variable)
        rows <- collapse::ss(data, idx, check = FALSE)
        key_df <- collapse::get_vars(rows, key)
        if (collapse::any_duplicated(key_df)) {
            g <- collapse::GRP(
                key_df,
                sort = FALSE,
                return.groups = FALSE,
                return.order = FALSE
            )
            counts <- collapse::fndistinct(
                rows[["value"]],
                g,
                use.g.names = FALSE,
                na.rm = FALSE
            )
            if (any(counts > 1L)) {
                cli::cli_abort(
                    "Role {.val {role}} variable {.val {variable}} has conflicting aligned wind values."
                )
            }
            keep <- collapse::whichv(
                collapse::fduplicated(key_df),
                FALSE
            )
            rows <- collapse::ss(rows, keep, check = FALSE)
        }
        rows
    }
    eastward <- prepare("uas")
    northward <- prepare("vas") |>
        collapse::get_vars(c(key, "value")) |>
        collapse::frename(.northward = value)
    out <- collapse::join(
        eastward,
        northward,
        on = key,
        how = "left",
        multiple = FALSE,
        sort = FALSE,
        verbose = 0L,
        overid = 2L
    ) |>
        data.table::copy() |>
        data.table::setDT()
    if (nrow(out) != nrow(eastward) || anyNA(out[[".northward"]])) {
        cli::cli_abort(
            "Role {.val {role}} requires fully aligned `uas` and `vas` timestamps."
        )
    }
    vector <- epwphys__wind_from_components(
        out[["value"]],
        out[[".northward"]]
    )
    data.table::set(out, j = "variable_id", value = "sfcWind")
    if ("variable" %in% names(out)) {
        data.table::set(out, j = "variable", value = "sfcWind")
    }
    data.table::set(out, j = "value", value = vector$speed)
    data.table::set(out, j = "units", value = "m/s")
    data.table::set(out, j = "wind_direction", value = vector$direction)
    data.table::set(out, j = "derived_from", value = "uas,vas")
    data.table::set(
        out,
        j = "derivation",
        value = "vector magnitude and meteorological direction"
    )
    data.table::set(out, j = ".northward", value = NULL)
    out[]
}
# }}}

# Replace reconstructed model humidity and vector wind with canonical signals.
# The published six-signal path optionally carries the declared longwave extension.
# hourly_kqdm_input__model_role {{{
hourly_kqdm_input__model_role <- function(
    input,
    role,
    include_longwave = FALSE
) {
    model_variables <- c(
        HOURLY_KQDM_MODEL_VARIABLES,
        if (include_longwave) "rlds"
    )
    signal_variables <- c(
        HOURLY_KQDM_SIGNAL_VARIABLES,
        if (include_longwave) "rlds"
    )
    data <- hourly_kqdm_input__canonical_units(
        input@source,
        role,
        model_variables
    )
    humidity <- morpher__derive_hurs_rows(data)
    wind <- hourly_kqdm_input__wind_rows(data, role)
    humidity_raw <- as.numeric(humidity[["value"]])
    humidity_bounded <- pmin(100, pmax(0, humidity_raw))
    data.table::set(humidity, j = "value", value = humidity_bounded)
    retained <- collapse::ss(
        data,
        data[["variable_id"]] %iin% c("tas", "ps", "rsds", "rsdsdiff", "rlds"),
        check = FALSE
    )
    output <- data.table::rbindlist(
        list(retained, humidity, wind),
        use.names = TRUE,
        fill = TRUE
    )
    order_columns <- unique(c(
        intersect(TEMPORAL_ID_COLUMNS, names(output)),
        "cf_calendar",
        "cf_year",
        "cf_day_of_year",
        "cf_second_of_day"
    ))
    data.table::setorderv(output, order_columns)
    transformed <- weather__new_input(
        role,
        collapse::qDF(output),
        representation = "series",
        variables = signal_variables,
        frequencies = "hour",
        calendars = collapse::funique(as.character(output[["cf_calendar"]])),
        provenance = utils::modifyList(
            input@provenance,
            list(
                hourly_kqdm_input = list(
                    humidity = "huss_tas_ps_to_hurs",
                    wind = "uas_vas_to_speed_direction"
                )
            )
        ),
        metadata = input@metadata
    )
    list(
        input = transformed,
        diagnostics = data.frame(
            role = role,
            source_variables = paste(model_variables, collapse = ","),
            output_variables = paste(signal_variables, collapse = ","),
            humidity_values_bounded = sum(humidity_bounded != humidity_raw),
            wind_directions_derived = nrow(wind),
            stringsAsFactors = FALSE
        )
    )
}
# }}}

# Normalize the already-hourly observed role to the same canonical signal
# units without applying any model-derived transformation.
# hourly_kqdm_input__observed_role {{{
hourly_kqdm_input__observed_role <- function(
    input,
    role,
    include_longwave = FALSE
) {
    signal_variables <- c(
        HOURLY_KQDM_SIGNAL_VARIABLES,
        if (include_longwave) "rlds"
    )
    data <- hourly_kqdm_input__canonical_units(
        input@source,
        role,
        signal_variables
    )
    list(
        input = weather__new_input(
            role,
            collapse::qDF(data),
            representation = "series",
            variables = signal_variables,
            frequencies = "hour",
            calendars = collapse::funique(as.character(data[["cf_calendar"]])),
            provenance = input@provenance,
            metadata = input@metadata
        ),
        diagnostics = data.frame(
            role = role,
            source_variables = paste(signal_variables, collapse = ","),
            output_variables = paste(signal_variables, collapse = ","),
            humidity_values_bounded = 0L,
            wind_directions_derived = 0L,
            stringsAsFactors = FALSE
        )
    )
}
# }}}

# Execute raw-model reconstruction and canonical signal preparation through
# the shared hourly interpolation implementation.
# hourly_kqdm_input__apply {{{
hourly_kqdm_input__apply <- function(inputs, context, options) {
    checkmate::assert_list(options, names = "unique")
    if (!is.null(options$include_longwave)) {
        checkmate::assert_flag(options$include_longwave)
    }
    include_longwave <- isTRUE(options$include_longwave)
    # Consume method-owned configuration before entering shared interpolation.
    options$include_longwave <- NULL
    weather_interp__apply_core(
        inputs,
        context,
        options,
        model_transform = function(input, role) {
            hourly_kqdm_input__model_role(input, role, include_longwave)
        },
        observed_transform = function(input, role) {
            hourly_kqdm_input__observed_role(input, role, include_longwave)
        },
        component_name = "hourly_kernel_qdm_input_preparation",
        method = "hourly_kernel_qdm_input_preparation",
        extra_provenance = list(
            raw_model_variables = c(
                HOURLY_KQDM_MODEL_VARIABLES,
                if (include_longwave) "rlds"
            ),
            signal_variables = c(
                HOURLY_KQDM_SIGNAL_VARIABLES,
                if (include_longwave) "rlds"
            ),
            longwave_extension = include_longwave,
            humidity_derivation = "huss_tas_ps_to_hurs",
            wind_derivation = "uas_vas_to_speed_direction"
        ),
        extra_metadata = list(
            raw_to_signal_contract = TRUE,
            model_wind_direction_retained = TRUE
        )
    )
}
# }}}

# Describe the method-specific raw-to-signal adapter while reusing the generic
# variable-aware interpolation stage for all temporal reconstruction.
# hourly_kqdm_input__component {{{
hourly_kqdm_input__component <- function() {
    component__spec(
        name = "hourly_kernel_qdm_input_preparation",
        stage = "preprocess",
        label = "Hourly kernel QDM input preparation",
        required_inputs = list(
            observed_reference = component__input_requirement(
                "observed_reference",
                representations = "series",
                frequencies = "hour",
                calendars = CF_TIME_CALENDARS,
                variable_sets = HOURLY_KQDM_SIGNAL_VARIABLES
            ),
            model_historical = component__input_requirement(
                "model_historical",
                representations = "series",
                frequencies = unique(unname(
                    HOURLY_KQDM_MODEL_FREQUENCIES
                )),
                variable_frequencies = as.list(
                    HOURLY_KQDM_MODEL_FREQUENCIES
                ),
                calendars = CF_TIME_CALENDARS,
                variable_sets = HOURLY_KQDM_MODEL_VARIABLES
            ),
            model_future = component__input_requirement(
                "model_future",
                representations = "series",
                frequencies = unique(unname(
                    HOURLY_KQDM_MODEL_FREQUENCIES
                )),
                variable_frequencies = as.list(
                    HOURLY_KQDM_MODEL_FREQUENCIES
                ),
                calendars = CF_TIME_CALENDARS,
                variable_sets = HOURLY_KQDM_MODEL_VARIABLES
            )
        ),
        input_kinds = "role_inputs",
        output_kinds = "hourly_role_inputs",
        scopes = "multivariate",
        stochastic = FALSE,
        operations = list(apply = hourly_kqdm_input__apply),
        metadata = list(
            algorithm = "raw_model_to_hourly_kqdm_signals",
            scoped_options = c("include_longwave", "model_utc_offset_hours"),
            references = HOURLY_WEATHER_REFERENCES,
            raw_model_variables = HOURLY_KQDM_MODEL_VARIABLES,
            variable_frequencies = HOURLY_KQDM_MODEL_FREQUENCIES,
            signal_variables = HOURLY_KQDM_SIGNAL_VARIABLES,
            target_frequency = "hour"
        )
    )
}
# }}}

# Register the method-specific adapter once while preserving process-local
# replacements under the same component key.
# hourly_kqdm_input__register_component {{{
hourly_kqdm_input__register_component <- function() {
    component__register_builtin(hourly_kqdm_input__component())
    invisible(NULL)
}
# }}}

# vim: fdm=marker :
