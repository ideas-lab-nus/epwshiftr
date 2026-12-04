#' @include backend-registry.R epw-morph-context.R epw-physics.R
NULL

# Original morphing backends
EPW_MORPH_ORIGINAL_METHOD_DEFAULTS <- c(
    tdb = "stretch",
    rh = "stretch",
    p = "stretch",
    hor_ir = "stretch",
    glob_rad = "stretch",
    wind = "stretch"
)

EPW_MORPH_ORIGINAL_CHANGE_FACTOR_METHOD_DEFAULTS <- c(
    tdb = "shift",
    rh = "shift",
    p = "shift",
    hor_ir = "stretch",
    glob_rad = "stretch",
    wind = "stretch"
)

EPW_MORPH_ORIGINAL_METHOD_CHOICES <- c("shift", "stretch", "combined")

# Profiles make the numerical compatibility boundary explicit. The legacy
# profile retains the published independent-field handling while using the
# publication's combined mean-and-diurnal-range temperature transformation;
# enhanced adds guarded fallbacks and the standards-based post-process.
EPW_MORPH_ORIGINAL_PROFILES <- c("enhanced", "legacy")
EPW_MORPH_ORIGINAL_PROFILE_METHODS <- list(
    enhanced = utils::modifyList(
        as.list(EPW_MORPH_ORIGINAL_CHANGE_FACTOR_METHOD_DEFAULTS),
        list(tdb = "auto")
    ),
    legacy = utils::modifyList(
        as.list(EPW_MORPH_ORIGINAL_CHANGE_FACTOR_METHOD_DEFAULTS),
        list(tdb = "combined")
    )
)
EPW_MORPH_ORIGINAL_ABSOLUTE_PROFILE_METHODS <- list(
    enhanced = utils::modifyList(
        as.list(EPW_MORPH_ORIGINAL_METHOD_DEFAULTS),
        list(tdb = "auto")
    ),
    legacy = as.list(EPW_MORPH_ORIGINAL_METHOD_DEFAULTS)
)

# Each profile owns a complete option set so recipe JSON never depends on
# process-global defaults when a queued or resumed task is reconstructed.
EPW_MORPH_ORIGINAL_PROFILE_OPTIONS <- list(
    enhanced = list(
        transition_hours = 72L,
        humidity_source = "auto",
        diffuse_model = "rbl_2010",
        illuminance_model = "perez_1990",
        snow_depth = "auto",
        precipitation = "required",
        ground_temperatures = "recalculate",
        typical_extreme_periods = "recalculate",
        design_conditions = "drop"
    ),
    legacy = list(
        transition_hours = 0L,
        humidity_source = "hurs",
        diffuse_model = "preserve_fraction",
        illuminance_model = "preserve",
        snow_depth = "off",
        precipitation = "required",
        ground_temperatures = "preserve",
        typical_extreme_periods = "preserve",
        design_conditions = "preserve"
    )
)

EPW_MORPH_ORIGINAL_OPTION_CHOICES <- list(
    humidity_source = c("auto", "huss", "hurs"),
    diffuse_model = c("rbl_2010", "preserve_fraction"),
    illuminance_model = c("perez_1990", "preserve"),
    snow_depth = c("auto", "required", "off"),
    precipitation = c("required", "off"),
    ground_temperatures = c("recalculate", "preserve"),
    typical_extreme_periods = c("recalculate", "preserve"),
    design_conditions = c("drop", "preserve")
)

# This table is the single source for original-morphing field requirements and
# choices. Snow depth remains optional; recipe options decide whether it is
# queried, required, or disabled.
EPW_MORPH_ORIGINAL_RULES <- data.table::data.table(
    step = c(
        "tdb",
        "rh",
        "p",
        "hor_ir",
        "glob_rad",
        "wind",
        "total_cover",
        "precip",
        "snow_depth",
        "tdew",
        "diff_rad",
        "norm_rad",
        "opaque_cover",
        "precip_rate"
    ),
    epw_field = c(
        "dry_bulb_temperature",
        "relative_humidity",
        "atmospheric_pressure",
        "horizontal_infrared_radiation_intensity_from_sky",
        "global_horizontal_radiation",
        "wind_speed",
        "total_sky_cover",
        "liquid_precip_depth",
        "snow_depth",
        "dew_point_temperature",
        "diffuse_horizontal_radiation",
        "direct_normal_radiation",
        "opaque_sky_cover",
        "liquid_precip_rate"
    ),
    variable_id = c(
        "tas",
        "hurs",
        "psl",
        "rlds",
        "rsds",
        "sfcWind",
        "clt",
        "pr",
        "snd",
        rep(NA_character_, 5L)
    ),
    optional_variable_id = c(
        "tasmax,tasmin",
        "hursmax,hursmin",
        rep(NA_character_, 12L)
    ),
    method = c(
        EPW_MORPH_ORIGINAL_METHOD_DEFAULTS,
        "sky_cover",
        "precipitation",
        "ratio",
        rep("derived", 5L)
    ),
    required = c(rep(TRUE, 8L), rep(FALSE, 6L)),
    derived = c(rep(FALSE, 9L), rep(TRUE, 5L))
)

# Temperature alone accepts the automatic combined-to-shift fallback. Other
# user-selectable fields retain the three published transformation types.
EPW_MORPH_ORIGINAL_RULES[,
    method_choices := lapply(step, function(step_name) {
        if (identical(step_name, "tdb")) {
            c("auto", EPW_MORPH_ORIGINAL_METHOD_CHOICES)
        } else if (
            step_name %in%
                names(EPW_MORPH_ORIGINAL_CHANGE_FACTOR_METHOD_DEFAULTS)
        ) {
            EPW_MORPH_ORIGINAL_METHOD_CHOICES
        } else {
            method[step == step_name]
        }
    })
]

# Resolve partial options and validate the complete profile once before a recipe
# can be persisted or sent to workers. Check unknown names before merging so
# even an unknown option with a NULL value is rejected.
# original_morphing__resolve_options {{{
original_morphing__resolve_options <- function(profile, options = NULL) {
    defaults <- EPW_MORPH_ORIGINAL_PROFILE_OPTIONS[[profile]]
    if (is.null(options)) {
        options <- defaults
    } else {
        if (!is.list(options)) {
            cli::cli_abort("Original morphing `options` must be a named list.")
        }
        unknown <- setdiff(names(options), names(defaults))
        if (length(unknown)) {
            cli::cli_abort(
                "Unknown original morphing option(s): {.val {unknown}}."
            )
        }
        options <- utils::modifyList(defaults, unclass(options))
    }
    transition_hours <- options$transition_hours
    checkmate::assert_count(transition_hours, na.ok = FALSE)
    if (transition_hours > 336L) {
        cli::cli_abort("`transition_hours` must be between 0 and 336.")
    }
    options$transition_hours <- as.integer(transition_hours)
    for (name in names(EPW_MORPH_ORIGINAL_OPTION_CHOICES)) {
        value <- options[[name]]
        checkmate::assert_string(value, min.chars = 1L)
        value <- tolower(value)
        allowed <- EPW_MORPH_ORIGINAL_OPTION_CHOICES[[name]]
        if (!value %in% allowed) {
            cli::cli_abort(
                "Unsupported original morphing option value {.val {value}} for {.field {name}}. Allowed value(s): {.val {allowed}}."
            )
        }
        options[[name]] <- value
    }
    class(options) <- unique(c("original_morphing_options", class(options)))
    options
}
# }}}

# Resolve the profile-specific method baseline independently of the backend's
# registry default so legacy recipes retain their historical methods.
# original_morphing__profile_methods {{{
original_morphing__profile_methods <- function(backend, profile) {
    methods <- if (identical(backend$name, "original_morphing_absolute")) {
        EPW_MORPH_ORIGINAL_ABSOLUTE_PROFILE_METHODS[[profile]]
    } else {
        EPW_MORPH_ORIGINAL_PROFILE_METHODS[[profile]]
    }
    unlist(methods, use.names = TRUE)
}
# }}}

# original_morphing__monthly_variable {{{
original_morphing__monthly_variable <- function(context, variable_id) {
    data <- morpher__context_variable(context, variable_id)
    if (!nrow(data)) {
        return(data.table::data.table())
    }
    year_labels <- morpher__context_year_labels(context)
    morpher__monthly_climate(
        data,
        years = year_labels$years,
        labels = year_labels$labels,
        warning = context$warning
    )
}
# }}}

# original_morphing__monthly_reference_variable {{{
original_morphing__monthly_reference_variable <- function(
    context,
    variable_id
) {
    data <- morpher__context_reference_variable(context, variable_id)
    if (!nrow(data)) {
        return(data.table::data.table())
    }
    morpher__monthly_climate(
        data,
        years = context$reference_years,
        labels = context$reference_labels,
        warning = context$warning
    )
}
# }}}

# original_morphing__epw_monthly {{{
original_morphing__epw_monthly <- function(data_epw, var) {
    if (!nrow(data_epw)) {
        return(data.table::data.table(
            month = integer(),
            val_mean = numeric(),
            val_max = numeric(),
            val_min = numeric()
        ))
    }
    value <- as.numeric(data_epw[[var]])
    if (any(!is.finite(value))) {
        value[!is.finite(value)] <- NA_real_
    }
    g_mon <- collapse::GRP(
        data_epw[["month"]],
        sort = FALSE,
        return.groups = TRUE,
        return.order = FALSE
    )
    val_mean <- vapply(
        collapse::gsplit(value, g_mon, use.g.names = FALSE),
        mean,
        numeric(1L),
        na.rm = TRUE
    )
    if (any(is.nan(val_mean))) {
        val_mean[is.nan(val_mean)] <- NA_real_
    }
    data.table::data.table(
        month = g_mon$groups[[1L]],
        val_mean = val_mean,
        val_max = collapse::fmax(
            value,
            g_mon,
            use.g.names = FALSE,
            na.rm = TRUE
        ),
        val_min = collapse::fmin(
            value,
            g_mon,
            use.g.names = FALSE,
            na.rm = TRUE
        )
    )
}
# }}}

# Compute the EPW diurnal range from daily extrema, not from the single most
# extreme hours in a month. This is the denominator used by every combined
# temperature transform and is intentionally independent of CMIP sampling.
# original_morphing__epw_monthly_dtr {{{
original_morphing__epw_monthly_dtr <- function(data_epw, var) {
    if (!nrow(data_epw)) {
        return(data.table::data.table(
            month = integer(),
            val_mean = numeric(),
            val_daily_max = numeric(),
            val_daily_min = numeric(),
            val_dtr = numeric()
        ))
    }
    values <- as.numeric(data_epw[[var]])
    g_day <- collapse::GRP(
        list(
            year = as.integer(data_epw$year),
            month = as.integer(data_epw$month),
            day = as.integer(data_epw$day)
        ),
        sort = FALSE,
        return.groups = TRUE,
        return.order = FALSE
    )
    daily_max <- collapse::fmax(
        values,
        g_day,
        use.g.names = FALSE,
        na.rm = TRUE
    )
    daily_min <- collapse::fmin(
        values,
        g_day,
        use.g.names = FALSE,
        na.rm = TRUE
    )
    g_mon_d <- collapse::GRP(
        g_day$groups[["month"]],
        sort = FALSE,
        return.groups = TRUE,
        return.order = FALSE
    )
    val_daily_max <- vapply(
        collapse::gsplit(daily_max, g_mon_d, use.g.names = FALSE),
        mean,
        numeric(1L),
        na.rm = TRUE
    )
    val_daily_min <- vapply(
        collapse::gsplit(daily_min, g_mon_d, use.g.names = FALSE),
        mean,
        numeric(1L),
        na.rm = TRUE
    )
    if (any(is.nan(val_daily_max))) {
        val_daily_max[is.nan(val_daily_max)] <- NA_real_
    }
    if (any(is.nan(val_daily_min))) {
        val_daily_min[is.nan(val_daily_min)] <- NA_real_
    }
    g_mon <- collapse::GRP(
        as.integer(data_epw$month),
        sort = FALSE,
        return.groups = TRUE,
        return.order = FALSE
    )
    val_mean <- vapply(
        collapse::gsplit(values, g_mon, use.g.names = FALSE),
        mean,
        numeric(1L),
        na.rm = TRUE
    )
    if (any(is.nan(val_mean))) {
        val_mean[is.nan(val_mean)] <- NA_real_
    }
    mon_idx <- collapse::fmatch(g_mon$groups[[1L]], g_mon_d$groups[[1L]])
    d_max <- val_daily_max[mon_idx]
    d_min <- val_daily_min[mon_idx]
    data.table::data.table(
        month = g_mon$groups[[1L]],
        val_mean = val_mean,
        val_daily_max = d_max,
        val_daily_min = d_min,
        val_dtr = d_max - d_min
    )
}
# }}}

# Map an EPW field name to its canonical climate variable when aligning units.
# original_morphing__epw_field_variable {{{
original_morphing__epw_field_variable <- function(field) {
    switch(
        as.character(field)[1L],
        dry_bulb_temperature = "tas",
        dew_point_temperature = "tdps",
        relative_humidity = "hurs",
        atmospheric_pressure = "psl",
        horizontal_infrared_radiation_intensity_from_sky = "rlds",
        global_horizontal_radiation = "rsds",
        wind_speed = "sfcWind",
        total_sky_cover = "clt",
        liquid_precip_depth = "pr",
        snow_depth = "snd",
        NULL
    )
}
# }}}

# Convert climate values from their declared source units into the explicit EPW
# field unit before monthly morphing factors are calculated.
# original_morphing__align_units {{{
original_morphing__align_units <- function(
    data,
    target_units,
    variable = NULL,
    step_seconds = 3600
) {
    n <- nrow(data)
    if (is.null(variable) && "variable_id" %in% names(data)) {
        vars <- collapse::funique(as.character(data[["variable_id"]]))
        vars <- vars[!is.na(vars) & nzchar(vars)]
        if (length(vars) == 1L) {
            variable <- vars[[1L]]
        }
    }
    if (!n) {
        data.table::set(data, NULL, "value", numeric(0L))
        data.table::set(data, NULL, "units", rep(target_units, 0L))
        return(data)
    }
    raw_units <- as.character(data[["units"]])
    raw_values <- as.numeric(data[["value"]])
    unique_units <- collapse::funique(raw_units)
    if (length(unique_units) == 1L) {
        converted <- physical_units__convert_checked(
            raw_values,
            unique_units[[1L]],
            target_units,
            step_seconds = step_seconds,
            variable = variable
        )
        if (!isTRUE(converted$ok)) {
            cli::cli_abort(c(
                "Climate values cannot be converted to the EPW field unit {.val {target_units}}.",
                "x" = converted$message
            ))
        }
        data.table::set(data, NULL, "value", converted$value)
        data.table::set(data, NULL, "units", target_units)
        return(data)
    }

    u_grp <- collapse::GRP(
        raw_units,
        sort = FALSE,
        return.groups = TRUE,
        return.order = FALSE
    )
    grp_idx <- collapse::gsplit(seq_len(n), u_grp, use.g.names = FALSE)
    g_units <- u_grp$groups[[1L]]
    out_values <- raw_values
    errors <- character()
    for (g in seq_along(grp_idx)) {
        idx <- grp_idx[[g]]
        converted <- physical_units__convert_checked(
            raw_values[idx],
            g_units[[g]],
            target_units,
            step_seconds = step_seconds,
            variable = variable
        )
        if (!isTRUE(converted$ok)) {
            errors <- c(errors, converted$message)
        } else {
            out_values[idx] <- converted$value
        }
    }
    if (length(errors)) {
        messages <- collapse::funique(errors)
        cli::cli_abort(c(
            "Climate values cannot be converted to the EPW field unit {.val {target_units}}.",
            "x" = messages
        ))
    }
    data.table::set(data, NULL, "value", out_values)
    data.table::set(data, NULL, "units", target_units)
    data
}
# }}}

# original_morphing__drop_units {{{
original_morphing__drop_units <- function(data, vars) {
    for (var in c(vars, "delta", "alpha")) {
        if (var %in% names(data)) {
            data.table::set(data, NULL, var, as.numeric(data[[var]]))
        }
    }
    data
}
# }}}

# Shared EPW calendar and identity column projections for original morphing.
ORIGINAL_MORPHING_TIME_COLS <- c(
    "datetime",
    "year",
    "month",
    "day",
    "hour",
    "minute"
)
ORIGINAL_MORPHING_OUTPUT_COLS <- c(
    "activity_drs",
    "institution_id",
    "source_id",
    "experiment_id",
    "member_id",
    "table_id",
    "lon",
    "lat",
    "interval",
    ORIGINAL_MORPHING_TIME_COLS
)

# Project one morphed hourly table to the canonical identity, value, and factor
# columns while preserving legacy column order.
# original_morphing__select_output {{{
original_morphing__select_output <- function(
    data,
    vars,
    extra = character(),
    intersect_cols = FALSE
) {
    cols <- c(ORIGINAL_MORPHING_OUTPUT_COLS, vars, "delta", "alpha", extra)
    if (isTRUE(intersect_cols)) {
        cols <- intersect(cols, names(data))
    }
    data[, .SD, .SDcols = cols]
}
# }}}

# Extract numeric site latitude, longitude, and timezone tuple from an EpwFile.
# morpher__epw_location {{{
morpher__epw_location <- function(epw) {
    list(
        latitude = morpher__epw_location_numeric(
            epw,
            c("latitude", "lat", "N2_latitude")
        ),
        longitude = morpher__epw_location_numeric(
            epw,
            c("longitude", "lon", "N3_longitude")
        ),
        timezone = morpher__epw_location_numeric(
            epw,
            c("time_zone", "timezone", "N4_time_zone"),
            default = 0
        )
    )
}
# }}}

# Apply a calendar-ordered per-case transform while restoring caller row order.
# A representative EPW may assemble months from different source years, so
# sorting by calendar month/day/hour/minute keeps December-January cyclic.
# original_morphing__by_case {{{
original_morphing__by_case <- function(data, fn) {
    case_cols <- morpher__factor_case_columns(data)
    if (!length(case_cols)) {
        rows <- data.table::copy(data)
        data.table::set(rows, j = ".case_order", value = seq_len(nrow(rows)))
        data.table::setorderv(rows, c("month", "day", "hour", "minute"))
        out <- fn(rows)
        data.table::setorderv(out, ".case_order")
        data.table::set(out, j = ".case_order", value = NULL)
        return(out[])
    }
    if (!nrow(data)) {
        return(data.table::copy(data)[])
    }
    g_case <- collapse::GRP(
        collapse::get_vars(data, case_cols),
        sort = FALSE,
        return.groups = FALSE,
        return.order = FALSE
    )
    n_groups <- g_case$N.groups
    if (n_groups == 1L) {
        rows <- data.table::copy(data)
        data.table::set(rows, j = ".case_order", value = seq_len(nrow(rows)))
        data.table::setorderv(rows, c("month", "day", "hour", "minute"))
        out <- fn(rows)
        data.table::setorderv(out, ".case_order")
        data.table::set(out, j = ".case_order", value = NULL)
        return(out[])
    }
    grp_indices <- collapse::gsplit(
        seq_len(nrow(data)),
        g_case,
        use.g.names = FALSE
    )
    pieces <- vector("list", n_groups)
    for (i in seq_len(n_groups)) {
        idx <- grp_indices[[i]]
        rows <- collapse::ss(data, idx, check = FALSE) |>
            data.table::copy() |>
            data.table::setDT()
        data.table::set(rows, j = ".case_order", value = idx)
        data.table::setorderv(rows, c("month", "day", "hour", "minute"))
        pieces[[i]] <- fn(rows)
    }
    out <- data.table::rbindlist(pieces, use.names = TRUE, fill = TRUE)
    data.table::setorderv(out, ".case_order")
    data.table::set(out, j = ".case_order", value = NULL)
    out[]
}
# }}}

# original_morphing__day_angle {{{
original_morphing__day_angle <- function(day_of_year) {
    2.0 * pi * (day_of_year - 1.0) / 365.0
}
# }}}

# original_morphing__equation_of_time {{{
original_morphing__equation_of_time <- function(day_of_year) {
    d <- original_morphing__day_angle(day_of_year)
    (-7.659 * sin(d) + 9.863 * sin(2.0 * d + 3.5932)) / 60.0
}
# }}}

# original_morphing__solar_time {{{
original_morphing__solar_time <- function(
    longitude,
    day_of_year,
    hour,
    timezone
) {
    local_standard_time <- (hour - 0.5) %% 24.0
    local_standard_time +
        (longitude - timezone * 15.0) / 15.0 +
        original_morphing__equation_of_time(day_of_year)
}
# }}}

# original_morphing__hour_angle {{{
original_morphing__hour_angle <- function(
    longitude,
    day_of_year,
    hour,
    timezone
) {
    solar_time <- original_morphing__solar_time(
        longitude,
        day_of_year,
        hour,
        timezone
    )
    360 / 24 * (solar_time - 12)
}
# }}}

# original_morphing__declination {{{
original_morphing__declination <- function(day_of_year) {
    d <- original_morphing__day_angle(day_of_year)
    solar__spencer_declination(d)
}
# }}}

# original_morphing__solar_angle {{{
original_morphing__solar_angle <- function(
    latitude,
    longitude,
    day_of_year,
    hour,
    timezone
) {
    declination <- original_morphing__declination(day_of_year)
    hour_angle <- original_morphing__hour_angle(
        longitude,
        day_of_year,
        hour,
        timezone
    )
    solar__cos_zenith(
        solar__radians(latitude),
        declination,
        solar__radians(hour_angle)
    )
}
# }}}

# Check completeness at the month/case level. The selector is deliberately
# case-wide: future and historical periods may not switch humidity source in
# individual months.
# morpher__humidity_variable_complete {{{
morpher__humidity_variable_complete <- function(
    context,
    variable_id,
    reference = FALSE
) {
    data <- if (isTRUE(reference)) {
        original_morphing__monthly_reference_variable(context, variable_id)
    } else {
        original_morphing__monthly_variable(context, variable_id)
    }
    if (!nrow(data) || !all(1:12 %in% unique(data$month))) {
        return(FALSE)
    }
    values <- as.numeric(data$value)
    all(is.finite(values))
}
# }}}

# Select one humidity source for the complete case. Enhanced auto mode prefers
# HUSS only when huss, tas, and ps are complete in both future and reference;
# non-shift RH methods stay on HURS because they explicitly override that path.
# original_morphing__humidity_source {{{
original_morphing__humidity_source <- function(context) {
    source <- context$recipe$options$humidity_source
    if (!identical(context$recipe$profile, "enhanced")) {
        return("hurs")
    }
    if (
        identical(source, "auto") &&
            !identical(context$recipe$methods[["rh"]], "shift")
    ) {
        source <- "hurs"
    }
    has_reference <- !is.null(context$reference_climate)
    complete <- function(variable_id) {
        morpher__humidity_variable_complete(context, variable_id) &&
            (!has_reference ||
                morpher__humidity_variable_complete(
                    context,
                    variable_id,
                    reference = TRUE
                ))
    }
    huss_complete <- all(vapply(c("huss", "tas", "ps"), complete, logical(1L)))
    hurs_complete <- complete("hurs")
    if (identical(source, "huss")) {
        if (!huss_complete) {
            cli::cli_abort(
                "Original morphing with humidity_source = 'huss' requires complete huss + tas + ps data for both future and reference periods.",
                class = "epwshiftr_huss_required_error"
            )
        }
        return("huss")
    }
    if (identical(source, "hurs")) {
        return("hurs")
    }
    if (huss_complete) {
        return("huss")
    }
    if (hurs_complete) {
        return("hurs")
    }
    if (isTRUE(context$strict)) {
        cli::cli_abort(
            "Enhanced original morphing requires either complete huss + tas + ps or complete hurs data."
        )
    }
    "hurs"
}
# }}}

# Normalize monthly HUSS summaries to kg/kg before calculating a state change.
# original_morphing__monthly_huss {{{
original_morphing__monthly_huss <- function(context, reference = FALSE) {
    data <- if (isTRUE(reference)) {
        original_morphing__monthly_reference_variable(context, "huss")
    } else {
        original_morphing__monthly_variable(context, "huss")
    }
    if (!nrow(data)) {
        return(data.table::data.table())
    }
    data <- data.table::copy(data)
    data[, value := morpher__humidity_input_si(value, units, "huss")]
    data[, units := "kg/kg"]
    data[]
}
# }}}

# Apply the monthly HUSS state change to baseline EPW specific humidity, smooth
# it cyclically, cap at saturation, and invert the future state to RH and dew
# point using morphed temperature and station pressure.
# original_morphing__huss_state {{{
original_morphing__huss_state <- function(data_epw, context, tdb, pressure) {
    if (!nrow(tdb)) {
        return(list(
            rh = data.table::data.table(),
            tdew = data.table::data.table()
        ))
    }
    future <- original_morphing__monthly_huss(context)
    if (!nrow(future)) {
        return(list(
            rh = data.table::data.table(),
            tdew = data.table::data.table()
        ))
    }
    external_reference <- !is.null(context$reference_climate)
    if (external_reference) {
        reference <- original_morphing__monthly_huss(context, reference = TRUE)
        future <- original_morphing__attach_reference(
            future,
            reference,
            "reference_value"
        )
        future <- original_morphing__handle_missing_reference(
            future,
            "huss",
            strict = context$strict
        )
        future[, huss_target := as.numeric(value - reference_value)]
    } else {
        future[, huss_target := as.numeric(value)]
    }

    hourly <- data.table::copy(tdb)
    baseline <- data_epw[,
        .SD,
        .SDcols = c(
            ORIGINAL_MORPHING_TIME_COLS,
            "dry_bulb_temperature",
            "relative_humidity",
            "atmospheric_pressure"
        )
    ]
    hourly[
        baseline,
        on = ORIGINAL_MORPHING_TIME_COLS,
        `:=`(
            baseline_tdb = i.dry_bulb_temperature,
            baseline_rh = i.relative_humidity,
            baseline_pressure = i.atmospheric_pressure
        )
    ]
    hourly[, future_pressure := NA_real_]
    if (nrow(pressure)) {
        pressure_join <- intersect(
            c(
                "source_id",
                "experiment_id",
                "member_id",
                "interval",
                ORIGINAL_MORPHING_TIME_COLS
            ),
            intersect(names(hourly), names(pressure))
        )
        hourly[
            pressure,
            on = pressure_join,
            future_pressure := i.atmospheric_pressure
        ]
    }
    hourly[is.na(future_pressure), future_pressure := baseline_pressure]
    hourly[,
        baseline_huss := epwphys__huss_from_rh_si(
            baseline_tdb,
            baseline_rh,
            baseline_pressure
        )
    ]

    join_cols <- intersect(
        ORIGINAL_MORPHING_PROJECTED_EXTREME_IDENTITY_COLUMNS,
        intersect(names(hourly), names(future))
    )
    hourly[future, on = join_cols, climate_huss_target := i.huss_target]
    hourly <- original_morphing__by_case(hourly, function(rows) {
        if (external_reference) {
            delta_target <- morpher__monthly_target_vector(
                rows,
                "climate_huss_target"
            )
        } else {
            g_m <- collapse::GRP(
                rows[["month"]],
                sort = FALSE,
                return.groups = TRUE,
                return.order = FALSE
            )
            b_mean <- collapse::fmean(
                rows[["baseline_huss"]],
                g_m,
                use.g.names = FALSE,
                na.rm = TRUE
            )
            t_first <- collapse::ffirst(
                rows[["climate_huss_target"]],
                g_m,
                use.g.names = FALSE,
                na.rm = FALSE
            )
            delta_target <- rep(NA_real_, 12L)
            m_idx <- as.integer(g_m$groups[[1L]])
            ok <- !is.na(m_idx) & m_idx >= 1L & m_idx <= 12L
            delta_target[m_idx[ok]] <- (t_first - b_mean)[ok]
        }
        # Assign via set() rather than `:=` because `rows` inherits column
        # `delta` (dry-bulb change in degC) from `tdb`.
        huss_delta <- morpher__constrained_month_series(
            rows$month,
            delta_target,
            context$recipe$options$transition_hours
        )
        data.table::set(rows, j = "huss_delta", value = huss_delta)
        rows
    })

    hourly[, huss_unclipped := baseline_huss + huss_delta]
    humidity <- epwphys__close_specific_humidity(
        hourly[["dry_bulb_temperature"]],
        hourly[["future_pressure"]],
        hourly[["huss_unclipped"]]
    )
    hourly[, `:=`(
        saturation_huss = humidity$saturation_specific_humidity,
        future_huss = humidity$specific_humidity,
        relative_humidity = humidity$relative_humidity,
        dew_point_temperature = humidity$dew_point_temperature,
        delta = huss_delta,
        alpha = NA_real_,
        factor_status = data.table::fifelse(
            humidity$status == "missing",
            NA_character_,
            data.table::fifelse(
                humidity$status == "ok",
                "ok",
                "saturation_clipped"
            )
        )
    )]

    list(
        rh = original_morphing__select_output(
            hourly,
            "relative_humidity",
            extra = "factor_status",
            intersect_cols = TRUE
        ),
        tdew = original_morphing__select_output(
            hourly,
            "dew_point_temperature",
            extra = "factor_status",
            intersect_cols = TRUE
        )
    )
}
# }}}

# Normalize the narrowly supported CF units needed by the hurs derivation.
# Rejecting unknown units is safer than silently treating scaled humidity or
# pressure as SI input.
# original_morphing__tdew {{{
original_morphing__tdew <- function(tdb, rh) {
    # Join only on scientific case identity and EPW time. Enhanced factor
    # diagnostics legitimately differ between temperature and humidity and
    # must not become accidental equality keys.
    join_cols <- intersect(
        c(
            "activity_drs",
            "institution_id",
            "source_id",
            "experiment_id",
            "member_id",
            "lon",
            "lat",
            "interval",
            "datetime",
            "year",
            "month",
            "day",
            "hour",
            "minute"
        ),
        intersect(names(tdb), names(rh))
    )
    if (!"datetime" %in% join_cols) {
        cli::cli_abort(
            "Cannot derive dew point without a shared datetime column."
        )
    }
    tdew <- data.table::copy(tdb)[
        rh,
        on = join_cols,
        relative_humidity := i.relative_humidity
    ]

    tdew[
        !is.na(dry_bulb_temperature) & !is.na(relative_humidity),
        dew_point_temperature := epwphys__dew_point_from_rh(
            dry_bulb_temperature,
            relative_humidity / 100
        )
    ]

    data.table::set(tdew, NULL, c("delta", "alpha"), NA_real_)
    data.table::set(
        tdew,
        NULL,
        c("dry_bulb_temperature", "relative_humidity"),
        NULL
    )

    data.table::setcolorder(
        tdew,
        c(
            setdiff(names(tdew), c("dew_point_temperature", "delta", "alpha")),
            "dew_point_temperature",
            "delta",
            "alpha"
        )
    )

    tdew
}
# }}}

# original_morphing__diffuse_radiation {{{
original_morphing__diffuse_radiation <- function(data_epw, glob_rad) {
    diff_rad <- data.table::copy(glob_rad)
    if (!nrow(diff_rad)) {
        return(data.table::data.table())
    }
    diff_rad[
        data_epw[,
            .SD,
            .SDcols = c("month", "day", "hour", "diffuse_horizontal_radiation")
        ],
        on = c("month", "day", "hour"),
        diffuse_horizontal_radiation := i.diffuse_horizontal_radiation * alpha
    ]
    diff_rad[, global_horizontal_radiation := NULL]
    diff_rad[,
        diffuse_horizontal_radiation := as.numeric(diffuse_horizontal_radiation)
    ][]
}
# }}}

# original_morphing__direct_normal_radiation {{{
original_morphing__direct_normal_radiation <- function(
    glob_rad,
    diff_rad,
    latitude = NULL,
    longitude = NULL,
    timezone = NULL
) {
    if (!nrow(glob_rad) || !nrow(diff_rad)) {
        return(data.table::data.table())
    }
    norm_rad <- data.table::copy(glob_rad)
    day_of_year <- data.table::yday(norm_rad$datetime)
    lat_calc <- if (!is.null(latitude) && !is.na(latitude)) {
        rep(as.numeric(latitude), nrow(norm_rad))
    } else {
        as.numeric(norm_rad$lat)
    }
    lon_calc <- if (!is.null(longitude) && !is.na(longitude)) {
        rep(as.numeric(longitude), nrow(norm_rad))
    } else {
        as.numeric(norm_rad$lon)
    }
    if (is.null(timezone) || is.na(timezone)) {
        timezone <- 0
    }
    hour_vals <- norm_rad$hour
    g_sol <- collapse::GRP(
        list(lat_calc, lon_calc, day_of_year, hour_vals),
        sort = FALSE,
        return.groups = TRUE,
        return.order = FALSE
    )
    sg <- g_sol$groups
    u_ang <- original_morphing__solar_angle(
        sg[[1L]],
        sg[[2L]],
        sg[[3L]],
        sg[[4L]],
        timezone
    )
    sin_altitude <- if (g_sol$N.groups < nrow(norm_rad)) {
        u_ang[g_sol$group.id]
    } else {
        u_ang
    }
    ghi <- as.numeric(norm_rad$global_horizontal_radiation)
    dhi <- as.numeric(diff_rad$diffuse_horizontal_radiation)
    dni <- data.table::fifelse(
        is.finite(sin_altitude) & sin_altitude > 0 & is.finite(ghi) & ghi > 0,
        pmax(0, (ghi - dhi) / sin_altitude),
        0
    )
    dni <- pmin(dni, pmax(0, ghi) * 3)
    data.table::set(
        norm_rad,
        j = "direct_normal_radiation",
        value = as.numeric(dni)
    )
    data.table::set(norm_rad, j = "global_horizontal_radiation", value = NULL)
    norm_rad[]
}
# }}}

# Integrate solar geometry at one-minute midpoints over the EPW interval that
# precedes each record time. Irradiance multiplied by 1/60 hour yields the
# Wh/m2 values required by EPW N10 and N11.

# Ridley-Boland-Lauret (2010) expresses hourly diffuse fraction as a logistic
# function of hourly/daily clearness, apparent solar time, solar altitude, and
# persistence. The output is clamped to the physically admissible [0, 1].
# radiation__rbl_2010_diffuse {{{
radiation__rbl_2010_diffuse <- function(
    ghi,
    geometry,
    day_key,
    case_key = rep("case", length(ghi))
) {
    if (!length(ghi)) {
        return(numeric())
    }
    ghi <- pmax(0, as.numeric(ghi))
    ext_horizontal <- as.numeric(geometry$extraterrestrial_horizontal_radiation)
    kt <- data.table::fifelse(
        ext_horizontal > .Machine$double.eps,
        ghi / ext_horizontal,
        0
    )
    case_list <- if (is.list(case_key)) {
        unclass(case_key)
    } else {
        list(as.character(case_key))
    }
    day_list <- if (is.list(day_key)) {
        unclass(day_key)
    } else {
        list(as.character(day_key))
    }
    g_day <- collapse::GRP(
        c(case_list, day_list),
        sort = FALSE,
        return.groups = FALSE,
        return.order = FALSE
    )
    sum_ghi <- collapse::fsum(ghi, g_day, TRA = "fill", na.rm = TRUE)
    sum_ext <- collapse::fsum(
        ext_horizontal,
        g_day,
        TRA = "fill",
        na.rm = TRUE
    )
    daily_kt <- data.table::fifelse(
        sum_ext > .Machine$double.eps,
        sum_ghi / sum_ext,
        0
    )

    g_case <- collapse::GRP(
        case_list,
        sort = FALSE,
        return.groups = FALSE,
        return.order = FALSE
    )
    if (g_case$N.groups <= 1L) {
        prev_kt <- collapse::flag(kt, 1L)
        next_kt <- collapse::flag(kt, -1L)
    } else {
        # Supplying within-group rowidv() as `t` keeps collapse::flag() safe
        # when case groups are interleaved rather than contiguous.
        t_id <- data.table::rowidv(case_list)
        prev_kt <- collapse::flag(kt, 1L, g = g_case, t = t_id)
        next_kt <- collapse::flag(kt, -1L, g = g_case, t = t_id)
    }
    p_ok <- is.finite(prev_kt)
    n_ok <- is.finite(next_kt)
    persistence <- data.table::fcase(
        p_ok & n_ok               ,
        0.5 * (prev_kt + next_kt) ,
        p_ok                      ,
        prev_kt                   ,
        n_ok                      ,
        next_kt                   ,
        default = kt
    )

    linear_predictor <- -5.38 +
        6.63 * kt +
        0.006 * as.numeric(geometry$apparent_solar_time) +
        -0.007 * as.numeric(geometry$solar_altitude) +
        1.75 * daily_kt +
        1.31 * persistence
    diffuse_fraction <- 1 / (1 + exp(linear_predictor))
    diffuse_fraction <- pmin(1, pmax(0, diffuse_fraction))
    diffuse <- ghi * diffuse_fraction
    dark <- ext_horizontal <= .Machine$double.eps
    diffuse[dark] <- ghi[dark]
    pmin(ghi, pmax(0, diffuse))
}
# }}}

# Perez et al. (1990), Table 4. Rows correspond to the eight sky-clearness
# bins; columns are the four coefficients in each published transfer equation.
ILLUMINANCE__PEREZ_GLOBAL <- rbind(
    c(96.63, -0.47, 11.50, -9.16),
    c(107.54, 0.79, 1.79, -1.19),
    c(98.73, 0.70, 4.40, -6.95),
    c(92.72, 0.56, 8.36, -8.31),
    c(86.73, 0.98, 7.10, -10.94),
    c(88.34, 1.39, 6.06, -7.60),
    c(78.63, 1.47, 4.93, -11.37),
    c(99.65, 1.86, -4.46, -3.15)
)
ILLUMINANCE__PEREZ_DIFFUSE <- rbind(
    c(97.24, -0.46, 12.00, -8.91),
    c(107.22, 1.15, 0.59, -3.95),
    c(104.97, 2.96, -5.53, -8.77),
    c(102.39, 5.59, -13.95, -13.90),
    c(100.71, 5.94, -22.75, -23.74),
    c(106.42, 3.83, -36.15, -28.83),
    c(141.88, 1.90, -53.24, -14.03),
    c(152.23, 0.35, -45.27, -7.98)
)
ILLUMINANCE__PEREZ_DIRECT <- rbind(
    c(57.20, -4.55, -2.98, 117.12),
    c(98.99, -3.46, -1.21, 12.38),
    c(109.83, -4.90, -1.71, -8.81),
    c(110.34, -5.84, -1.99, -4.56),
    c(106.36, -3.97, -1.75, -6.16),
    c(107.19, -1.25, -1.51, -26.73),
    c(105.75, 0.77, -1.26, -34.44),
    c(101.18, 1.58, -1.10, -8.29)
)
ILLUMINANCE__PEREZ_ZENITH <- rbind(
    c(40.86, 26.77, -29.59, -45.75),
    c(26.58, 14.73, 58.46, -21.25),
    c(19.34, 2.28, 100.00, 0.25),
    c(13.25, -1.39, 124.79, 15.66),
    c(14.47, -5.09, 160.09, 9.13),
    c(19.76, -3.88, 154.61, -19.21),
    c(28.39, -9.67, 151.58, -69.39),
    c(42.91, -19.62, 130.80, -164.08)
)

# Map Perez sky clearness to the eight published bins.
# illuminance__perez_bin {{{
illuminance__perez_bin <- function(clearness) {
    findInterval(
        as.numeric(clearness),
        c(1.065, 1.230, 1.500, 1.950, 2.800, 4.500, 6.200),
        left.open = FALSE
    ) +
        1L
}
# }}}

# Recalculate EPW N16-N19 with the Perez 1990 luminous-efficacy and zenith
# luminance equations. Nighttime values are zero; invalid daytime inputs remain
# NA so EpwFile can serialize the field-specific missing sentinel.
# illuminance__perez_1990 {{{
illuminance__perez_1990 <- function(ghi, dhi, dni, geometry, dew_point) {
    ghi <- as.numeric(ghi)
    dhi <- as.numeric(dhi)
    dni <- as.numeric(dni)
    zenith <- as.numeric(geometry$solar_zenith)
    ext_direct <- as.numeric(geometry$extraterrestrial_direct_normal_radiation)
    projection <- as.numeric(geometry$effective_solar_projection)
    daylight <- projection > .Machine$double.eps &
        ext_direct > .Machine$double.eps
    air_mass <- solar__relative_air_mass(zenith)
    brightness <- dhi * air_mass / pmax(ext_direct, .Machine$double.eps)
    brightness <- pmax(brightness, 0.01)
    clearness <- ((dhi + dni) /
        pmax(dhi, .Machine$double.eps) +
        1.041 * zenith^3) /
        (1 + 1.041 * zenith^3)
    clearness[!is.finite(clearness)] <- 6.201
    bin <- illuminance__perez_bin(clearness)
    water <- exp(0.07 * as.numeric(dew_point) - 0.075)
    coefficient <- function(table) table[bin, , drop = FALSE]
    global_coef <- coefficient(ILLUMINANCE__PEREZ_GLOBAL)
    diffuse_coef <- coefficient(ILLUMINANCE__PEREZ_DIFFUSE)
    direct_coef <- coefficient(ILLUMINANCE__PEREZ_DIRECT)
    zenith_coef <- coefficient(ILLUMINANCE__PEREZ_ZENITH)

    global_efficacy <- global_coef[, 1L] +
        global_coef[, 2L] * water +
        global_coef[, 3L] * cos(zenith) +
        global_coef[, 4L] * log(brightness)
    diffuse_efficacy <- diffuse_coef[, 1L] +
        diffuse_coef[, 2L] * water +
        diffuse_coef[, 3L] * cos(zenith) +
        diffuse_coef[, 4L] * log(brightness)
    direct_efficacy <- direct_coef[, 1L] +
        direct_coef[, 2L] * water +
        direct_coef[, 3L] * exp(5.73 * zenith - 5) +
        direct_coef[, 4L] * brightness
    zenith_for_model <- data.table::fifelse(
        bin == 1L,
        pmax(zenith, 0.6),
        zenith
    )
    zenith_efficacy <- zenith_coef[, 1L] +
        zenith_coef[, 2L] * cos(zenith_for_model) +
        zenith_coef[, 3L] * exp(-3 * zenith_for_model) +
        zenith_coef[, 4L] * brightness

    output <- data.table::data.table(
        global_horizontal_illuminance = pmax(0, ghi * global_efficacy),
        direct_normal_illuminance = pmax(0, dni * direct_efficacy),
        diffuse_horizontal_illuminance = pmax(0, dhi * diffuse_efficacy),
        zenith_luminance = pmax(0, dhi * zenith_efficacy)
    )
    night_idx <- collapse::whichv(daylight, FALSE)
    day_idx <- collapse::whichv(daylight, TRUE)
    for (field in names(output)) {
        if (length(night_idx)) {
            data.table::set(output, i = night_idx, j = field, value = 0)
        }
        if (length(day_idx)) {
            vals <- output[[field]][day_idx]
            bad_day <- day_idx[!is.finite(vals)]
            if (length(bad_day)) {
                data.table::set(
                    output,
                    i = bad_day,
                    j = field,
                    value = NA_real_
                )
            }
        }
    }
    output[]
}
# }}}

# Execute the enhanced radiation chain once so N10-N19 share the same integrated
# solar geometry and the GHI/DHI/DNI closure is exact by construction.
# radiation__enhanced_chain {{{
radiation__enhanced_chain <- function(
    data_epw,
    glob_rad,
    epw,
    tdew,
    diffuse_model = "rbl_2010",
    illuminance_model = "perez_1990"
) {
    if (!nrow(glob_rad)) {
        empty <- data.table::data.table()
        return(list(
            solar = empty,
            glob_rad = empty,
            diff_rad = empty,
            norm_rad = empty,
            illuminance = empty
        ))
    }
    loc <- morpher__epw_location(epw)
    geometry <- solar__epw_interval_geometry(
        glob_rad,
        latitude = loc$latitude,
        longitude = loc$longitude,
        timezone = loc$timezone
    )
    ghi <- pmax(0, as.numeric(glob_rad$global_horizontal_radiation))
    if (identical(diffuse_model, "rbl_2010")) {
        day_key <- collapse::get_vars(glob_rad, c("year", "month", "day"))
        case_columns <- intersect(
            c("source_id", "experiment_id", "member_id", "interval"),
            names(glob_rad)
        )
        case_key <- if (length(case_columns)) {
            collapse::get_vars(glob_rad, case_columns)
        } else {
            rep("case", nrow(glob_rad))
        }
        dhi <- radiation__rbl_2010_diffuse(ghi, geometry, day_key, case_key)
    } else {
        baseline_match <- collapse::join(
            collapse::get_vars(glob_rad, ORIGINAL_MORPHING_TIME_COLS),
            collapse::get_vars(
                data_epw,
                c(
                    ORIGINAL_MORPHING_TIME_COLS,
                    "global_horizontal_radiation",
                    "diffuse_horizontal_radiation"
                )
            ),
            on = ORIGINAL_MORPHING_TIME_COLS,
            how = "left",
            verbose = 0L,
            overid = 2L
        )
        dhi <- radiation__preserved_diffuse(baseline_match, ghi)
    }
    closed <- epwphys__close_shortwave(ghi, dhi, geometry)
    data.table::set(
        glob_rad,
        j = "global_horizontal_radiation",
        value = closed$ghi
    )

    base_cols <- intersect(
        c(ORIGINAL_MORPHING_OUTPUT_COLS, "delta", "alpha"),
        names(glob_rad)
    )
    base_dt <- collapse::get_vars(glob_rad, base_cols)
    clone_base <- function() {
        data.table::copy(base_dt) |> data.table::setDT()
    }
    solar <- clone_base()
    data.table::set(
        solar,
        j = "extraterrestrial_horizontal_radiation",
        value = geometry$extraterrestrial_horizontal_radiation
    )
    data.table::set(
        solar,
        j = "extraterrestrial_direct_normal_radiation",
        value = geometry$extraterrestrial_direct_normal_radiation
    )
    diff_rad <- clone_base()
    data.table::set(
        diff_rad,
        j = "diffuse_horizontal_radiation",
        value = closed$dhi
    )
    norm_rad <- clone_base()
    data.table::set(
        norm_rad,
        j = "direct_normal_radiation",
        value = closed$dni
    )

    illuminance <- data.table::data.table()
    if (identical(illuminance_model, "perez_1990")) {
        dew_point <- rep(NA_real_, nrow(glob_rad))
        if (nrow(tdew)) {
            join_cols <- intersect(
                c(
                    "source_id",
                    "experiment_id",
                    "member_id",
                    "interval",
                    ORIGINAL_MORPHING_TIME_COLS
                ),
                intersect(names(glob_rad), names(tdew))
            )
            dew_rows <- collapse::join(
                collapse::get_vars(glob_rad, join_cols),
                collapse::get_vars(tdew, c(join_cols, "dew_point_temperature")),
                on = join_cols,
                how = "left",
                verbose = 0L,
                overid = 2L
            )
            dew_point <- dew_rows$dew_point_temperature
        }
        missing_dew <- !is.finite(dew_point)
        if (any(missing_dew)) {
            baseline_match <- collapse::join(
                collapse::get_vars(glob_rad, ORIGINAL_MORPHING_TIME_COLS),
                collapse::get_vars(
                    data_epw,
                    c(ORIGINAL_MORPHING_TIME_COLS, "dew_point_temperature")
                ),
                on = ORIGINAL_MORPHING_TIME_COLS,
                how = "left",
                verbose = 0L,
                overid = 2L
            )
            dew_point[missing_dew] <- baseline_match$dew_point_temperature[
                missing_dew
            ]
        }
        values <- illuminance__perez_1990(
            closed$ghi,
            closed$dhi,
            closed$dni,
            geometry,
            dew_point
        )
        illuminance <- clone_base()
        for (field in names(values)) {
            data.table::set(illuminance, j = field, value = values[[field]])
        }
    }
    list(
        solar = solar,
        glob_rad = glob_rad,
        diff_rad = diff_rad,
        norm_rad = norm_rad,
        illuminance = illuminance
    )
}
# }}}

# original_morphing__opaque_sky_cover {{{
original_morphing__opaque_sky_cover <- function(data_epw, total_sky_cover) {
    if (!nrow(total_sky_cover)) {
        return(data.table::data.table())
    }
    data <- data.table::copy(total_sky_cover)[
        data_epw[,
            .SD,
            .SDcols = c(
                "month",
                "day",
                "hour",
                "opaque_sky_cover",
                "total_sky_cover"
            )
        ],
        on = c("month", "day", "hour"),
        `:=`(
            baseline_opaque_sky_cover = i.opaque_sky_cover,
            baseline_total_sky_cover = i.total_sky_cover
        )
    ]
    data[,
        opaque_sky_cover := epwphys__opaque_sky_cover(
            total_sky_cover,
            baseline_total_sky_cover,
            baseline_opaque_sky_cover
        )
    ]
    data[,
        c(
            "total_sky_cover",
            "baseline_opaque_sky_cover",
            "baseline_total_sky_cover"
        ) := NULL
    ]

    original_morphing__select_output(data, "opaque_sky_cover")
}
# }}}

# Format and emit the shared legacy missing-extrema fallback warning, returning
# the unique case-key table whose combined alpha must fall back to zero.
# original_morphing__extreme_fallback_cases {{{
original_morphing__extreme_fallback_cases <- function(
    missing_rows,
    var,
    label
) {
    if (!nrow(missing_rows)) {
        return(data.table::data.table())
    }
    cols <- c(
        "activity_drs",
        "institution_id",
        "source_id",
        "experiment_id",
        "member_id",
        "table_id"
    )
    case_fallback <- unique(missing_rows[, ..cols], by = cols)
    cases <- case_fallback[, unique(sprintf(
        "CMIP6.%s.%s.%s.%s.%s.%s",
        activity_drs,
        institution_id,
        source_id,
        experiment_id,
        member_id,
        table_id
    ))]
    cases <- sprintf("[%i] '%s'", seq_along(cases), sort(cases))
    warning(
        sprintf(
            "Case(s) below contains %s of '%s' data. ",
            label,
            gsub("_", " ", var)
        ),
        "'Shift' method will be used for it.\n",
        paste0(cases, collapse = "\n"),
        call. = FALSE
    )
    case_fallback
}
# }}}

# Apply legacy Belcher monthly morphing for either absolute targets (default)
# or explicit future-minus-reference change factors when `reference_mean` is
# supplied.
# original_morphing__from_monthly {{{
original_morphing__from_monthly <- function(
    var,
    data_epw,
    data_mean,
    data_max = NULL,
    data_min = NULL,
    type = c("shift", "stretch", "combined"),
    reference_mean = NULL,
    reference_max = NULL,
    reference_min = NULL,
    strict = TRUE
) {
    type <- match.arg(type)
    if (!nrow(data_mean)) {
        return(data.table::data.table())
    }
    has_ref <- !is.null(reference_mean)
    if (has_ref && !nrow(reference_mean)) {
        if (isTRUE(strict)) {
            cli::cli_abort(
                "Change-factor morphing requires reference climate data for {.val {var}}."
            )
        }
        return(data.table::data.table())
    }

    # Change-factor combined morphing uses average daily DTR (Belcher eq. 4);
    # legacy absolute mode retains the historical monthly-extrema summary.
    use_dtr <- has_ref && identical(type, "combined")
    monthly <- if (use_dtr) {
        original_morphing__epw_monthly_dtr(data_epw, var)
    } else {
        original_morphing__epw_monthly(data_epw, var)
    }
    u <- epw_file_unit(var)
    align_variable <- original_morphing__epw_field_variable(var)
    align <- function(x) {
        original_morphing__align_units(
            data.table::copy(x),
            u,
            variable = align_variable,
            step_seconds = 3600
        )
    }
    data_mean <- align(data_mean)
    if (has_ref) {
        reference_mean <- align(reference_mean)
        data_mean <- original_morphing__attach_reference(
            data_mean,
            reference_mean,
            "reference_value"
        )
        data_mean <- original_morphing__handle_missing_reference(
            data_mean,
            var,
            strict = strict
        )
    }

    case_fallback <- data.table::data.table()
    has_extrema <- identical(type, "combined") &&
        !is.null(data_max) &&
        !is.null(data_min) &&
        (!has_ref || (!is.null(reference_max) && !is.null(reference_min)))
    if (has_extrema) {
        data_max <- align(data_max)
        data_min <- align(data_min)
        if (has_ref) {
            data_mean <- morpher__attach_extreme_value(
                data_mean,
                data_max,
                "value_max"
            )
            data_mean <- morpher__attach_extreme_value(
                data_mean,
                data_min,
                "value_min"
            )
            data_mean <- morpher__attach_reference_extreme(
                data_mean,
                align(reference_max),
                "reference_max"
            )
            data_mean <- morpher__attach_reference_extreme(
                data_mean,
                align(reference_min),
                "reference_min"
            )
            missing_rows <- data_mean[
                is.na(value_max) |
                    is.na(value_min) |
                    is.na(reference_max) |
                    is.na(reference_min)
            ]
            case_fallback <- original_morphing__extreme_fallback_cases(
                missing_rows,
                var,
                "missing target or reference max/min values"
            )
        } else {
            join_cols <- c(
                "activity_drs",
                "institution_id",
                "source_id",
                "experiment_id",
                "member_id",
                "table_id",
                "lat",
                "lon",
                "units",
                "month",
                "interval"
            )
            data_mean[data_max, on = join_cols, value_max := i.value]
            data_mean[data_min, on = join_cols, value_min := i.value]
            missing_rows <- data_mean[is.na(value_max) | is.na(value_min)]
            case_fallback <- original_morphing__extreme_fallback_cases(
                missing_rows,
                var,
                "missing values of max or min"
            )
        }
    }

    if (use_dtr) {
        data_mean[
            monthly,
            on = "month",
            `:=`(epw_mean = i.val_mean, epw_dtr = i.val_dtr)
        ]
    } else {
        data_mean[
            monthly,
            on = "month",
            `:=`(
                epw_mean = i.val_mean,
                epw_max = i.val_max,
                epw_min = i.val_min
            )
        ]
    }
    if (has_ref) {
        data_mean[, delta := value - reference_value]
    } else {
        data_mean[, `:=`(delta = value - epw_mean, alpha = value / epw_mean)]
    }

    data <- data_epw[,
        .SD,
        .SDcols = c(ORIGINAL_MORPHING_TIME_COLS, var)
    ][data_mean, on = "month", allow.cartesian = TRUE]

    if (has_ref) {
        if (
            identical(type, "combined") &&
                all(
                    c(
                        "value_min",
                        "value_max",
                        "reference_min",
                        "reference_max"
                    ) %in%
                        names(data)
                )
        ) {
            data[,
                alpha := ((value_max - reference_max) -
                    (value_min - reference_min)) /
                    epw_dtr
            ]
            if (nrow(case_fallback)) {
                data[case_fallback, on = names(case_fallback), alpha := 0.0]
            }
            data[
                is.na(alpha) | !is.finite(as.numeric(alpha)),
                alpha := 0.0
            ]
        } else if (identical(type, "stretch")) {
            ref <- as.numeric(data$reference_value)
            val <- as.numeric(data$value)
            data.table::set(
                data,
                j = "alpha",
                value = data.table::fifelse(
                    is.finite(ref) & abs(ref) > .Machine$double.eps,
                    val / ref,
                    NA_real_
                )
            )
            missing_alpha <- data[is.na(alpha) | !is.finite(alpha)]
            if (nrow(missing_alpha)) {
                message <- sprintf(
                    "Reference climate data include zero values for %s; cannot compute stretch factors.",
                    var
                )
                if (isTRUE(strict)) {
                    cli::cli_abort(message)
                }
                warning(message, call. = FALSE)
                data[is.na(alpha) | !is.finite(alpha), alpha := 1.0]
            }
        } else {
            data[, alpha := 0.0]
        }
    } else if (
        identical(type, "combined") &&
            all(c("value_min", "value_max") %in% names(data))
    ) {
        data[,
            alpha := ((value_max - epw_max) - (value_min - epw_min)) /
                (epw_max - epw_min)
        ]
        if (nrow(case_fallback)) {
            data[case_fallback, on = names(case_fallback), alpha := 0.0]
        }
    } else {
        data[, alpha := value / epw_mean]
    }

    thres_alpha <- getOption("epwshiftr.threshold_alpha")
    if (!checkmate::test_number(thres_alpha, lower = 0)) {
        warning(paste0(
            "The threshold value for the monthly-mean fractional change (Alpha) ",
            "should be a positive number, but '",
            if (is.null(thres_alpha)) "NULL" else thres_alpha,
            "' is found."
        ))
    }
    alpha_source <- if (has_ref) data else data_mean
    if (
        type %in%
            c("stretch", "combined") &&
            nrow(
                abnorm_alpha <- alpha_source[
                    abs(as.numeric(alpha)) > thres_alpha
                ]
            )
    ) {
        detail_lines <- if (has_ref) {
            sprintf(
                "Month = %s | Future = %s, Reference = %s --> Alpha = %s",
                format(abnorm_alpha$month),
                format(abnorm_alpha$value, digits = 3),
                format(abnorm_alpha$reference_value, digits = 3),
                format(as.numeric(abnorm_alpha$alpha), digits = 3)
            )
        } else {
            sprintf(
                "Month = %s | Monthly-mean: EPW = %s, GCM = %s --> Alpha = %s",
                format(abnorm_alpha$month),
                format(abnorm_alpha$epw_mean, digits = 3),
                format(abnorm_alpha$value, digits = 3),
                format(as.numeric(abnorm_alpha$alpha), digits = 3)
            )
        }
        warning(sprintf(
            paste(
                "The absolute values of monthly-mean fractional change (Alpha) below",
                "for '%s' has exceeded the threshold (%s) set by the option",
                "'epwshiftr.threshold_alpha'. 'Shift' morphing method will be utilized",
                "instead of '%s' method to avoid unrealistic values. It is highly",
                "suggested to further investigate the input data.\n%s",
                collapse = " "
            ),
            gsub("_", " ", var, fixed = TRUE),
            thres_alpha,
            type,
            paste0(detail_lines, collapse = "\n")
        ))
        type <- "shift"
    }

    if (identical(type, "shift")) {
        data[, c(var) := get(var) + delta]
    } else if (identical(type, "stretch")) {
        data[, c(var) := get(var) * alpha]
    } else if (identical(type, "combined")) {
        if (has_ref || all(c("value_min", "value_max") %in% names(data))) {
            data[, c(var) := get(var) + delta + alpha * (get(var) - epw_mean)]
        } else {
            data[, c(var) := get(var) + delta + alpha * get(var)]
        }
    }

    original_morphing__select_output(data, var)
}
# }}}

# The cubic smoothstep has zero slope at both ends, so adjacent monthly factor
# plateaus meet without a value or first-derivative jump.
# morpher__smoothstep {{{
morpher__smoothstep <- function(x) {
    x <- pmin(1, pmax(0, as.numeric(x)))
    x * x * (3 - 2 * x)
}
# }}}

# Build twelve cyclic basis functions over the EPW year. Each boundary blends
# only its preceding and following month over a centered window; modulo row
# indexing makes the December-January boundary identical to the other eleven.
# morpher__cyclic_month_basis {{{
morpher__cyclic_month_basis <- function(month, transition_hours) {
    month <- as.integer(month)
    transition_hours <- as.integer(transition_hours)
    n <- length(month)
    basis <- matrix(0, nrow = n, ncol = 12L)
    basis[cbind(seq_len(n), month)] <- 1
    if (!n || transition_hours == 0L) {
        return(basis)
    }
    if (transition_hours < 0L || transition_hours > 336L) {
        cli::cli_abort("`transition_hours` must be between 0 and 336.")
    }
    missing_months <- setdiff(1:12, unique(month))
    if (length(missing_months)) {
        cli::cli_abort(
            "Cyclic monthly smoothing requires all twelve EPW months."
        )
    }

    left <- floor(transition_hours / 2)
    offsets <- seq.int(-left, length.out = transition_hours)
    blend <- morpher__smoothstep(
        (seq_len(transition_hours) - 0.5) / transition_hours
    )
    for (next_month in 1:12) {
        boundary <- which(month == next_month)[[1L]]
        rows <- ((boundary - 1L + offsets) %% n) + 1L
        previous_month <- if (next_month == 1L) 12L else next_month - 1L
        basis[rows, ] <- 0
        basis[cbind(rows, previous_month)] <- 1 - blend
        basis[cbind(rows, next_month)] <- blend
    }
    basis
}
# }}}

# Solve the 12 by 12 monthly-mean constraint system. The unknown plateau
# coefficients differ slightly from the requested factors near boundaries, but
# the resulting hourly series has the requested arithmetic mean in every month.
# morpher__constrained_month_series {{{
morpher__constrained_month_series <- function(month, target, transition_hours) {
    month <- as.integer(month)
    if (length(target) != 12L || any(!is.finite(target))) {
        cli::cli_abort(
            "Monthly smoothing targets must contain twelve finite values."
        )
    }
    if (!length(month)) {
        return(numeric())
    }
    basis <- morpher__cyclic_month_basis(month, transition_hours)
    constraint <- collapse::fmean(
        basis,
        factor(month, levels = 1:12),
        na.rm = FALSE,
        use.g.names = FALSE
    )
    coefficients <- tryCatch(
        solve(constraint, as.numeric(target)),
        error = function(e) {
            qr.solve(constraint, as.numeric(target), tol = 1e-12)
        }
    )
    as.numeric(basis %*% coefficients)
}
# }}}

# Read one value per month from rows in a single model/member/period case.
# morpher__monthly_target_vector {{{
morpher__monthly_target_vector <- function(data, column) {
    target <- rep(NA_real_, 12L)
    vals <- as.numeric(data[[column]])
    v_idx <- collapse::whichv(is.finite(vals), TRUE)
    if (length(v_idx)) {
        # Use fmatch(1:12) rather than as.integer() to match `== 1:12` semantics
        # without truncating fractions, coercing factor codes, or failing on NA/OOB.
        m_v <- collapse::fmatch(data[["month"]][v_idx], 1:12, overid = 2L)
        ok_idx <- collapse::whichNA(m_v, invert = TRUE)
        if (length(ok_idx)) {
            m_ok <- m_v[ok_idx]
            keep <- !collapse::fduplicated(m_ok)
            target[m_ok[keep]] <- vals[v_idx[ok_idx[keep]]]
        }
    }
    target
}
# }}}

# Identify only stable scientific case columns. Variable-specific table IDs and
# floating-point site coordinates are metadata: including either would split a
# single model/member/period into false monthly cases after spatial averaging.
ORIGINAL_MORPHING_PROJECTED_EXTREME_IDENTITY_COLUMNS <- c(
    "activity_drs",
    "institution_id",
    "source_id",
    "experiment_id",
    "member_id",
    "interval",
    "month"
)

# Historical experiments may be catalogued under a different institution than
# their projected counterpart, so only model, member, and month cross periods.
ORIGINAL_MORPHING_REFERENCE_EXTREME_IDENTITY_COLUMNS <- c(
    "source_id",
    "member_id",
    "month"
)

# Aggregate and attach one monthly-extreme field using an explicitly supplied
# scientific identity. Callers retain ownership of the projected-versus-
# historical identity and its user-facing alignment diagnostic.
# morpher__attach_monthly_extreme {{{
morpher__attach_monthly_extreme <- function(
    target,
    extreme,
    value_name,
    identity_columns,
    missing_month_message
) {
    target <- data.table::copy(target)
    if (is.null(extreme) || !nrow(extreme)) {
        target[, (value_name) := NA_real_]
        return(target)
    }

    # Restrict the join to identity columns represented by both inputs. Month
    # remains mandatory because the values are monthly extrema.
    join_cols <- intersect(
        identity_columns,
        intersect(names(target), names(extreme))
    )
    if (!"month" %in% join_cols) {
        cli::cli_abort(missing_month_message)
    }

    # Multiple table or spatial rows for one scientific case represent one
    # monthly value and retain the established all-missing behavior.
    g_ext <- collapse::GRP(
        collapse::get_vars(extreme, join_cols),
        sort = FALSE,
        return.groups = TRUE,
        return.order = FALSE
    )
    ext_mean <- collapse::fmean(
        as.numeric(extreme[["value"]]),
        g_ext,
        na.rm = TRUE,
        use.g.names = FALSE
    )
    idx <- collapse::fmatch(
        collapse::get_vars(target, join_cols),
        g_ext$groups,
        overid = 2L
    )
    data.table::set(target, j = value_name, value = ext_mean[idx])
    target[]
}
# }}}

# Attach monthly extrema using model/member/period identity rather than table
# identity. This supports tas in Amon and tasmax/tasmin in a different CMIP table.
# morpher__attach_extreme_value {{{
morpher__attach_extreme_value <- function(target, extreme, value_name) {
    morpher__attach_monthly_extreme(
        target,
        extreme,
        value_name,
        identity_columns = ORIGINAL_MORPHING_PROJECTED_EXTREME_IDENTITY_COLUMNS,
        missing_month_message = "Cannot align monthly extrema without a month column."
    )
}
# }}}

# Smooth delta and alpha independently, then compensate the combined method for
# mean(alpha * baseline anomaly). This covariance term is the only way a
# time-varying alpha can otherwise move the requested monthly mean temperature.
# morpher__smooth_enhanced_factors {{{
morpher__smooth_enhanced_factors <- function(
    data,
    var,
    transform,
    transition_hours
) {
    original_morphing__by_case(data, function(rows) {
        month <- rows$month
        # An additive fallback has no multiplicative target. Use the neutral
        # multiplier while blending adjacent valid stretch months, so a missing
        # denominator cannot pull their factors toward zero. The fallback rows
        # themselves are applied as shifts below and expose alpha = 0.
        if (identical(transform, "stretch")) {
            fallback <- which(rows[["method_applied"]] == "shift")
            if (length(fallback)) {
                data.table::set(
                    rows,
                    i = fallback,
                    j = "alpha_target",
                    value = 1
                )
            }
        }
        # Relaxed workflows may intentionally contain only a subset of months.
        # Without all twelve constraints, retain piecewise factors for the
        # available months instead of inventing values for missing climate.
        if (!all(1:12 %in% collapse::funique(month))) {
            data.table::set(
                rows,
                j = "delta",
                value = as.numeric(rows$delta_target)
            )
            data.table::set(
                rows,
                j = "alpha",
                value = if (identical(transform, "shift")) {
                    rep(0, nrow(rows))
                } else {
                    as.numeric(rows$alpha_target)
                }
            )
            return(rows)
        }
        delta_target <- morpher__monthly_target_vector(rows, "delta_target")
        alpha_target <- morpher__monthly_target_vector(rows, "alpha_target")
        alpha <- if (identical(transform, "shift")) {
            rep(0, nrow(rows))
        } else {
            morpher__constrained_month_series(
                month,
                alpha_target,
                transition_hours
            )
        }

        if (transform %in% c("combined", "auto")) {
            anomaly <- as.numeric(rows[[var]]) - as.numeric(rows$epw_mean)
            covariance <- collapse::fmean(
                alpha * anomaly,
                factor(month, levels = 1:12),
                na.rm = TRUE,
                use.g.names = FALSE
            )
            delta_target <- delta_target - covariance
        }
        delta <- if (identical(transform, "stretch")) {
            as.numeric(rows$delta_target)
        } else {
            morpher__constrained_month_series(
                month,
                delta_target,
                transition_hours
            )
        }
        # Assign via set() so any pre-existing `delta` or `alpha` column on
        # `rows` cannot shadow the newly smoothed local vectors.
        data.table::set(rows, j = "delta", value = delta)
        data.table::set(rows, j = "alpha", value = alpha)
        rows
    })
}
# }}}

# Apply enhanced stretch factors according to the recorded monthly decision.
# Both absolute targets and historical changes may fall back to an additive
# shift. Preserve that decision in the actual values and saved factors, rather
# than multiplying fallback rows by the old zero-valued placeholder.
# morpher__apply_enhanced_stretch {{{
morpher__apply_enhanced_stretch <- function(data, var) {
    data <- data.table::copy(data)
    baseline <- as.numeric(data[[var]])
    value <- baseline * data[["alpha"]]
    fallback <- which(data[["method_applied"]] == "shift")
    if (length(fallback)) {
        value[fallback] <- baseline[fallback] + data[["delta"]][fallback]
        data.table::set(data, i = fallback, j = "alpha", value = 0)
    }
    data.table::set(data, j = var, value = value)
    data[]
}
# }}}

# Resolve the stretch limit shared by the two enhanced morphing paths.
# An invalid option disables the limit, and classed non-numeric values such as
# Date must not become thresholds even if their underlying storage is numeric.
# morpher__enhanced_alpha_threshold {{{
morpher__enhanced_alpha_threshold <- function() {
    threshold <- getOption("epwshiftr.threshold_alpha", 3)
    if (
        is.numeric(threshold) &&
            checkmate::test_number(threshold, lower = 0, finite = TRUE)
    ) {
        return(threshold)
    }
    Inf
}
# }}}

# Enhanced monthly morphing uses mean daily extrema for the EPW DTR, guarded
# per-month shift fallbacks, and covariance-compensated cyclic smoothing.
# Supplying `reference_mean` switches from absolute targets to change factors.
# original_morphing__from_monthly_enhanced {{{
original_morphing__from_monthly_enhanced <- function(
    var,
    data_epw,
    data_mean,
    data_max = NULL,
    data_min = NULL,
    type = c("shift", "stretch", "combined", "auto"),
    transition_hours = 72L,
    reference_mean = NULL,
    reference_max = NULL,
    reference_min = NULL,
    strict = TRUE
) {
    type <- match.arg(type)
    if (!nrow(data_mean)) {
        return(data.table::data.table())
    }
    has_ref <- !is.null(reference_mean)
    if (has_ref && !nrow(reference_mean)) {
        if (isTRUE(strict)) {
            cli::cli_abort(
                "Change-factor morphing requires reference climate data for {.val {var}}."
            )
        }
        return(data.table::data.table())
    }

    units <- epw_file_unit(var)
    align_variable <- original_morphing__epw_field_variable(var)
    align_optional <- function(data) {
        if (is.null(data) || !nrow(data)) {
            return(NULL)
        }
        original_morphing__align_units(
            data.table::copy(data),
            units,
            variable = align_variable,
            step_seconds = 3600
        )
    }
    data_mean <- original_morphing__align_units(
        data.table::copy(data_mean),
        units,
        variable = align_variable,
        step_seconds = 3600
    )
    if (has_ref) {
        reference_mean <- original_morphing__align_units(
            data.table::copy(reference_mean),
            units,
            variable = align_variable,
            step_seconds = 3600
        )
        data_mean <- original_morphing__attach_reference(
            data_mean,
            reference_mean,
            "reference_value"
        )
        data_mean <- original_morphing__handle_missing_reference(
            data_mean,
            var,
            strict = strict
        )
    }
    data_mean <- morpher__attach_extreme_value(
        data_mean,
        align_optional(data_max),
        "value_max"
    )
    data_mean <- morpher__attach_extreme_value(
        data_mean,
        align_optional(data_min),
        "value_min"
    )
    if (has_ref) {
        data_mean <- morpher__attach_reference_extreme(
            data_mean,
            align_optional(reference_max),
            "reference_max"
        )
        data_mean <- morpher__attach_reference_extreme(
            data_mean,
            align_optional(reference_min),
            "reference_min"
        )
    }

    monthly <- original_morphing__epw_monthly_dtr(data_epw, var)
    data_mean[
        monthly,
        on = "month",
        `:=`(epw_mean = i.val_mean, epw_dtr = i.val_dtr)
    ]
    data_mean[, `:=`(
        delta_target = as.numeric(
            value - if (has_ref) reference_value else epw_mean
        ),
        alpha_target = 0,
        method_applied = "shift",
        factor_status = "ok"
    )]

    if (identical(type, "stretch")) {
        denom <- as.numeric(
            if (has_ref) data_mean$reference_value else data_mean$epw_mean
        )
        valid <- is.finite(denom) & abs(denom) > .Machine$double.eps
        data_mean[
            valid,
            `:=`(
                alpha_target = as.numeric(value / denom[valid]),
                method_applied = "stretch"
            )
        ]
        data_mean[
            !valid,
            factor_status := if (has_ref) {
                "fallback_shift_zero_reference"
            } else {
                "fallback_shift_zero_epw_mean"
            }
        ]
    } else if (type %in% c("combined", "auto")) {
        future_dtr <- as.numeric(data_mean$value_max - data_mean$value_min)
        if (has_ref) {
            baseline_dtr <- as.numeric(
                data_mean$reference_max - data_mean$reference_min
            )
            valid_extreme <- is.finite(future_dtr) & is.finite(baseline_dtr)
        } else {
            baseline_dtr <- as.numeric(data_mean$epw_dtr)
            valid_extreme <- is.finite(future_dtr)
        }
        valid_denominator <- is.finite(data_mean$epw_dtr) &
            data_mean$epw_dtr > 0.1
        valid <- valid_extreme & valid_denominator
        data_mean[
            valid,
            `:=`(
                alpha_target = (future_dtr[valid] - baseline_dtr[valid]) /
                    epw_dtr,
                method_applied = "combined"
            )
        ]
        data_mean[
            !valid_extreme,
            factor_status := "fallback_shift_missing_extremes"
        ]
        data_mean[
            valid_extreme & !valid_denominator,
            factor_status := "fallback_shift_flat_epw_dtr"
        ]
    }

    threshold <- morpher__enhanced_alpha_threshold()
    too_large <- abs(data_mean$alpha_target) > threshold
    data_mean[
        too_large,
        `:=`(
            alpha_target = 0,
            method_applied = "shift",
            factor_status = "fallback_shift_alpha_threshold"
        )
    ]

    hourly <- data_epw[,
        .SD,
        .SDcols = c(ORIGINAL_MORPHING_TIME_COLS, var)
    ][data_mean, on = "month", allow.cartesian = TRUE]
    hourly <- morpher__smooth_enhanced_factors(
        hourly,
        var,
        transform = type,
        transition_hours = transition_hours
    )
    if (identical(type, "stretch")) {
        hourly <- morpher__apply_enhanced_stretch(hourly, var)
    } else if (type %in% c("combined", "auto")) {
        hourly[,
            (var) := as.numeric(get(var)) +
                delta +
                alpha * (as.numeric(get(var)) - epw_mean)
        ]
    } else {
        hourly[, (var) := as.numeric(get(var)) + delta]
    }

    original_morphing__select_output(
        hourly,
        var,
        extra = c("method_applied", "factor_status"),
        intersect_cols = TRUE
    )
}
# }}}

# Select the stable identity shared by future and historical rows. Institution,
# activity, experiment, interval, table, grid, and coordinates may legitimately
# differ across periods or variables and therefore cannot identify a climate
# case.
# original_morphing__reference_join_cols {{{
original_morphing__reference_join_cols <- function(target, reference) {
    cols <- c("source_id", "member_id", "month")
    cols <- intersect(cols, intersect(names(target), names(reference)))
    if (
        !"month" %in% cols &&
            "month" %in% names(target) &&
            "month" %in% names(reference)
    ) {
        cols <- c(cols, "month")
    }
    cols
}
# }}}

# original_morphing__attach_reference {{{
original_morphing__attach_reference <- function(
    target,
    reference,
    value_name = "reference_value"
) {
    target <- data.table::copy(target)
    if (!nrow(target) || !nrow(reference)) {
        data.table::set(target, j = value_name, value = NA_real_)
        return(target)
    }
    join_cols <- original_morphing__reference_join_cols(target, reference)
    if (!length(join_cols)) {
        cli::cli_abort(
            "Cannot align target and reference climate data without shared identity columns."
        )
    }
    g_ref <- collapse::GRP(
        collapse::get_vars(reference, join_cols),
        sort = FALSE,
        return.groups = TRUE,
        return.order = FALSE
    )
    ref_mean <- collapse::fmean(
        as.numeric(reference[["value"]]),
        g_ref,
        na.rm = TRUE,
        use.g.names = FALSE
    )
    idx <- collapse::fmatch(
        collapse::get_vars(target, join_cols),
        g_ref$groups,
        overid = 2L
    )
    data.table::set(target, j = value_name, value = ref_mean[idx])
    target[]
}
# }}}

# original_morphing__handle_missing_reference {{{
original_morphing__handle_missing_reference <- function(
    data,
    var,
    strict = TRUE
) {
    missing <- data[is.na(reference_value)]
    if (!nrow(missing)) {
        return(data)
    }
    message <- sprintf(
        "Reference climate data are missing for %s in one or more morphing months.",
        var
    )
    if (isTRUE(strict)) {
        cli::cli_abort(message)
    }
    warning(message, call. = FALSE)
    data[is.na(reference_value), reference_value := value]
    data
}
# }}}

# original_morphing__from_monthly_change {{{
original_morphing__from_monthly_change <- function(
    var,
    data_epw,
    data_mean,
    reference_mean,
    data_max = NULL,
    data_min = NULL,
    reference_max = NULL,
    reference_min = NULL,
    type = c("shift", "stretch", "combined"),
    strict = TRUE
) {
    original_morphing__from_monthly(
        var = var,
        data_epw = data_epw,
        data_mean = data_mean,
        data_max = data_max,
        data_min = data_min,
        type = type,
        reference_mean = reference_mean,
        reference_max = reference_max,
        reference_min = reference_min,
        strict = strict
    )
}
# }}}

# Attach historical extrema across experiments and variable-specific tables,
# retaining model/member/month as the scientific case identity.
# morpher__attach_reference_extreme {{{
morpher__attach_reference_extreme <- function(target, reference, value_name) {
    morpher__attach_monthly_extreme(
        target,
        reference,
        value_name,
        identity_columns = ORIGINAL_MORPHING_REFERENCE_EXTREME_IDENTITY_COLUMNS,
        missing_month_message = "Cannot align historical monthly extrema without a month column."
    )
}
# }}}

# original_morphing__from_monthly_change_enhanced {{{
original_morphing__from_monthly_change_enhanced <- function(
    var,
    data_epw,
    data_mean,
    reference_mean,
    data_max = NULL,
    data_min = NULL,
    reference_max = NULL,
    reference_min = NULL,
    type = c("shift", "stretch", "combined", "auto"),
    strict = TRUE,
    transition_hours = 72L
) {
    original_morphing__from_monthly_enhanced(
        var = var,
        data_epw = data_epw,
        data_mean = data_mean,
        data_max = data_max,
        data_min = data_min,
        type = type,
        transition_hours = transition_hours,
        reference_mean = reference_mean,
        reference_max = reference_max,
        reference_min = reference_min,
        strict = strict
    )
}
# }}}

# Dispatch one original-morphing EPW field across absolute vs change-factor
# modes and legacy vs enhanced profiles, with optional extrema and bounds.
# original_morphing__field {{{
original_morphing__field <- function(
    data_epw,
    context,
    variable_id,
    epw_field,
    type,
    change_factor = FALSE,
    max_var = NULL,
    min_var = NULL,
    clamp = NULL
) {
    read_opt <- function(var, reference = FALSE) {
        if (is.null(var)) {
            return(NULL)
        }
        dt <- if (isTRUE(reference)) {
            original_morphing__monthly_reference_variable(context, var)
        } else {
            original_morphing__monthly_variable(context, var)
        }
        if (nrow(dt)) dt else NULL
    }
    data_mean <- original_morphing__monthly_variable(context, variable_id)
    if (!nrow(data_mean)) {
        return(data.table::data.table())
    }
    data_max <- read_opt(max_var)
    data_min <- read_opt(min_var)
    reference_mean <- if (isTRUE(change_factor)) {
        original_morphing__monthly_reference_variable(context, variable_id)
    } else {
        NULL
    }
    reference_max <- if (isTRUE(change_factor)) {
        read_opt(max_var, reference = TRUE)
    } else {
        NULL
    }
    reference_min <- if (isTRUE(change_factor)) {
        read_opt(min_var, reference = TRUE)
    } else {
        NULL
    }
    out <- if (identical(context$recipe$profile, "enhanced")) {
        original_morphing__from_monthly_enhanced(
            epw_field,
            data_epw,
            data_mean,
            data_max = data_max,
            data_min = data_min,
            type = type,
            transition_hours = context$recipe$options$transition_hours,
            reference_mean = reference_mean,
            reference_max = reference_max,
            reference_min = reference_min,
            strict = context$strict
        )
    } else {
        original_morphing__from_monthly(
            epw_field,
            data_epw,
            data_mean,
            data_max = data_max,
            data_min = data_min,
            type = type,
            reference_mean = reference_mean,
            reference_max = reference_max,
            reference_min = reference_min,
            strict = context$strict
        )
    }
    if (!is.null(clamp) && nrow(out)) {
        out[get(epw_field) > clamp[[2L]], (epw_field) := clamp[[2L]]]
        out[get(epw_field) < clamp[[1L]], (epw_field) := clamp[[1L]]]
    }
    out
}
# }}}

# original_morphing__monthly_change_variable {{{
original_morphing__monthly_change_variable <- function(
    context,
    variable_id,
    target_units = NULL
) {
    data <- original_morphing__monthly_variable(context, variable_id)
    reference <- original_morphing__monthly_reference_variable(
        context,
        variable_id
    )
    if (!nrow(data)) {
        return(data.table::data.table())
    }
    if (!nrow(reference)) {
        if (isTRUE(context$strict)) {
            cli::cli_abort(
                "Change-factor morphing requires reference climate data for {.val {variable_id}}."
            )
        }
        return(data.table::data.table())
    }
    if (!is.null(target_units)) {
        data <- original_morphing__align_units(
            data.table::copy(data),
            target_units,
            variable = variable_id,
            step_seconds = 3600
        )
        reference <- original_morphing__align_units(
            data.table::copy(reference),
            target_units,
            variable = variable_id,
            step_seconds = 3600
        )
    }
    data <- original_morphing__attach_reference(
        data,
        reference,
        "reference_value"
    )
    data <- original_morphing__handle_missing_reference(
        data,
        variable_id,
        strict = context$strict
    )
    data[, value := value - reference_value]
    data[, reference_value := NULL]
    data[]
}
# }}}

# Morph cloud cover as a smoothed additive factor while retaining the baseline
# hourly cloud sequence. Values are rounded only after the constrained factor
# series is applied because EPW stores sky cover in tenths.
# original_morphing__total_sky_cover_enhanced {{{
original_morphing__total_sky_cover_enhanced <- function(
    data_epw,
    context,
    data_mean,
    change_factor = FALSE
) {
    baseline_monthly <- data_epw[,
        .(
            epw_mean = mean(as.numeric(total_sky_cover), na.rm = TRUE)
        ),
        by = "month"
    ]
    data_mean <- data.table::copy(data_mean)
    data_mean[baseline_monthly, on = "month", epw_mean := i.epw_mean]
    data_mean[,
        target_mean := if (isTRUE(change_factor)) {
            epw_mean + as.numeric(value) / 10
        } else {
            as.numeric(value) / 10
        }
    ]
    data_mean[, `:=`(
        delta_target = target_mean - epw_mean,
        alpha_target = 0,
        method_applied = "shift",
        factor_status = "ok"
    )]
    hourly <- data_epw[,
        .SD,
        .SDcols = c(ORIGINAL_MORPHING_TIME_COLS, "total_sky_cover")
    ][data_mean, on = "month", allow.cartesian = TRUE]
    hourly <- morpher__smooth_enhanced_factors(
        hourly,
        "total_sky_cover",
        transform = "shift",
        transition_hours = context$recipe$options$transition_hours
    )
    hourly[,
        total_sky_cover := as.integer(round(pmax(
            0,
            pmin(10, as.numeric(total_sky_cover) + delta)
        )))
    ]
    hourly[, alpha := NA_real_]
    original_morphing__select_output(
        hourly,
        "total_sky_cover",
        extra = "factor_status",
        intersect_cols = TRUE
    )
}
# }}}

# original_morphing__total_sky_cover {{{
original_morphing__total_sky_cover <- function(
    data_epw,
    context,
    data_mean = NULL,
    change_factor = FALSE
) {
    var <- "total_sky_cover"
    if (is.null(data_mean)) {
        data_mean <- if (isTRUE(change_factor)) {
            original_morphing__monthly_change_variable(
                context,
                "clt",
                target_units = "%"
            )
        } else {
            original_morphing__align_units(
                original_morphing__monthly_variable(context, "clt"),
                "%",
                variable = "clt"
            )
        }
    }
    if (!nrow(data_mean)) {
        return(data.table::data.table())
    }
    if (!is.null(context) && identical(context$recipe$profile, "enhanced")) {
        return(original_morphing__total_sky_cover_enhanced(
            data_epw,
            context,
            data_mean,
            change_factor = change_factor
        ))
    }
    data_mean <- collapse::ss(
        data_mean,
        data_mean[["month"]] %iin% collapse::funique(data_epw[["month"]]),
        check = FALSE
    ) |>
        data.table::copy() |>
        data.table::setDT()
    data <- data_epw[,
        .SD,
        .SDcols = c(ORIGINAL_MORPHING_TIME_COLS, var)
    ][
        data_mean,
        on = "month",
        allow.cartesian = TRUE
    ]
    data.table::set(data, NULL, "value", as.numeric(data$value))
    if (isTRUE(change_factor)) {
        data[,
            target_total_sky_cover := as.integer(round(pmax(
                0,
                pmin(10, total_sky_cover + value / 10)
            )))
        ]
    } else {
        data[,
            target_total_sky_cover := as.integer(round(pmax(
                0,
                pmin(10, value / 10)
            )))
        ]
    }
    data.table::set(
        data,
        j = "delta",
        value = data$target_total_sky_cover - data$total_sky_cover
    )
    data.table::set(
        data,
        j = "alpha",
        value = data.table::fifelse(
            data$total_sky_cover == 0,
            NA_real_,
            data$target_total_sky_cover / data$total_sky_cover
        )
    )
    data.table::set(
        data,
        j = "total_sky_cover",
        value = data$target_total_sky_cover
    )
    data.table::set(data, j = "target_total_sky_cover", value = NULL)
    original_morphing__select_output(data, var)
}
# }}}

# Return a non-blocking diagnostic when optional snow data cannot form the
# required future/reference pair; the required policy promotes the same state
# to an error before any hourly values are changed.
# morpher__snow_unavailable {{{
morpher__snow_unavailable <- function(context, message) {
    if (identical(context$recipe$options$snow_depth, "required")) {
        cli::cli_abort(message, class = "epwshiftr_snow_required_error")
    }
    list(
        data = data.table::data.table(),
        diagnostics = morpher__diagnostic(
            stage = "runtime",
            severity = "warning",
            code = "optional_snd_unavailable",
            message = message,
            variable_id = "snd",
            epw_field = "snow_depth",
            action = "Provide matching future and historical snd from CMIP6 LImon, or set snow_depth = 'off'."
        )
    )
}
# }}}

# Scale existing EPW snow events by the monthly future/reference SND ratio.
# CMIP SND is converted from metres to EPW centimetres; zero reference or a
# snow-free EPW month never synthesizes new event timing.
# original_morphing__snow_depth {{{
original_morphing__snow_depth <- function(data_epw, context) {
    policy <- context$recipe$options$snow_depth
    if (
        !identical(context$recipe$profile, "enhanced") ||
            identical(policy, "off")
    ) {
        return(list(
            data = data.table::data.table(),
            diagnostics = morpher__empty_diagnostics()
        ))
    }
    if (is.null(context$reference_climate)) {
        return(morpher__snow_unavailable(
            context,
            "Snow-depth morphing requires an explicit historical climate reference containing snd."
        ))
    }
    future <- original_morphing__monthly_variable(context, "snd")
    reference <- original_morphing__monthly_reference_variable(context, "snd")
    future_complete <- nrow(future) &&
        all(1:12 %in% collapse::funique(future$month)) &&
        all(is.finite(as.numeric(future$value)))
    reference_complete <- nrow(reference) &&
        all(1:12 %in% collapse::funique(reference$month)) &&
        all(is.finite(as.numeric(reference$value)))
    if (!future_complete || !reference_complete) {
        return(morpher__snow_unavailable(
            context,
            "Snow-depth morphing was skipped because future and historical snd are not both complete."
        ))
    }
    future <- original_morphing__align_units(
        data.table::copy(future),
        "cm",
        variable = "snd"
    )
    reference <- original_morphing__align_units(
        data.table::copy(reference),
        "cm",
        variable = "snd"
    )
    future <- original_morphing__attach_reference(
        future,
        reference,
        "reference_value"
    )
    future <- original_morphing__handle_missing_reference(
        future,
        "snd",
        strict = identical(policy, "required")
    )
    data.table::set(
        future,
        j = "delta_target",
        value = as.numeric(future$value - future$reference_value)
    )
    data.table::set(
        future,
        j = "alpha_target",
        value = data.table::fifelse(
            is.finite(future$reference_value) &
                future$reference_value > .Machine$double.eps,
            as.numeric(future$value / future$reference_value),
            data.table::fifelse(
                is.finite(future$value) &
                    future$value <= .Machine$double.eps,
                0,
                1
            )
        )
    )
    data.table::set(
        future,
        j = "factor_status",
        value = data.table::fifelse(
            future$reference_value <= .Machine$double.eps &
                future$value > .Machine$double.eps,
            "zero_reference_snow_preserved",
            "ok"
        )
    )
    hourly <- data_epw[,
        .SD,
        .SDcols = c(ORIGINAL_MORPHING_TIME_COLS, "snow_depth")
    ][future, on = "month", allow.cartesian = TRUE]
    hourly <- original_morphing__by_case(hourly, function(rows) {
        alpha_target <- morpher__monthly_target_vector(rows, "alpha_target")
        alpha_vec <- morpher__constrained_month_series(
            rows$month,
            alpha_target,
            context$recipe$options$transition_hours
        )
        data.table::set(rows, j = "alpha", value = alpha_vec)
        rows
    })
    baseline_snow <- as.numeric(hourly$snow_depth)
    valid_baseline <- is.finite(baseline_snow) &
        baseline_snow >= 0 &
        baseline_snow < 999
    scaled <- baseline_snow
    scaled[valid_baseline] <- baseline_snow[valid_baseline] *
        pmax(0, hourly$alpha[valid_baseline])
    # Multiplication cannot create snow where the baseline event state is zero.
    scaled[valid_baseline & baseline_snow <= .Machine$double.eps] <- 0
    hourly[, `:=`(
        snow_depth = scaled,
        delta = delta_target,
        method_applied = "ratio"
    )]
    list(
        data = original_morphing__select_output(
            hourly,
            "snow_depth",
            extra = c("method_applied", "factor_status"),
            intersect_cols = TRUE
        ),
        diagnostics = morpher__empty_diagnostics()
    )
}
# }}}

# Return Gregorian month lengths for the period years used by morphing.
# morpher__precip_month_days {{{
morpher__precip_month_days <- function(year, month) {
    year <- as.integer(year)
    month <- as.integer(month)
    if (!length(year) || !length(month)) {
        return(integer())
    }
    n <- max(length(year), length(month))
    if (length(year) != n) {
        year <- rep_len(year, n)
    }
    if (length(month) != n) {
        month <- rep_len(month, n)
    }
    base_days <- c(31L, 28L, 31L, 30L, 31L, 30L, 31L, 31L, 30L, 31L, 30L, 31L)
    days <- base_days[month]
    leap <- (month == 2L) &
        ((year %% 4L == 0L & year %% 100L != 0L) | (year %% 400L == 0L))
    days[leap] <- 29L
    days
}
# }}}

# Convert a precipitation rate or monthly depth into water-equivalent millimetres.
# morpher__precip_depth_checked {{{
morpher__precip_depth_checked <- function(value, units, seconds) {
    num_value <- as.numeric(value)
    converted <- physical_units__convert_checked(
        value = if (length(num_value)) num_value[[1L]] else num_value,
        from = units,
        to = "mm",
        step_seconds = if (length(seconds)) as.numeric(seconds[[1L]]) else NULL,
        variable = "pr"
    )
    if (!isTRUE(converted$ok)) {
        return(list(
            value = num_value,
            ok = FALSE,
            message = "Unsupported precipitation units."
        ))
    }
    list(value = converted$value, ok = TRUE, message = NA_character_)
}
# }}}

# Convert climate summary rows for `pr` from monthly mean rate to monthly depth.
# morpher__precip_summary_depth_checked {{{
morpher__precip_summary_depth_checked <- function(
    value,
    units,
    years_json,
    month
) {
    years <- tryCatch(
        morpher__json_int_vector(years_json),
        error = function(e) integer()
    )
    if (!length(years)) {
        years <- 2001L
    }
    days <- morpher__precip_month_days(years, month)
    morpher__precip_depth_checked(
        value,
        units,
        mean(days, na.rm = TRUE) * 86400
    )
}
# }}}

# Convert a baseline EPW monthly mean precipitation depth into a monthly total.
# morpher__baseline_precip_depth_checked {{{
morpher__baseline_precip_depth_checked <- function(value, units, month) {
    if (is.na(units) || !nzchar(units)) {
        units <- "mm"
    }
    converted <- physical_units__convert_checked(
        value,
        units,
        "mm",
        variable = "pr"
    )
    converted$value <- converted$value *
        morpher__precip_month_days(2001L, month) *
        24
    converted
}
# }}}

# Summarise raw `pr` climate data to monthly water-equivalent depths.
# original_morphing__monthly_precip_variable {{{
original_morphing__monthly_precip_variable <- function(
    context,
    variable_id,
    reference = FALSE
) {
    data <- if (isTRUE(reference)) {
        morpher__context_reference_variable(context, variable_id)
    } else {
        morpher__context_variable(context, variable_id)
    }
    if (!nrow(data)) {
        return(data.table::data.table())
    }
    data <- data.table::as.data.table(data.table::copy(data))
    data <- morpher__resolve_calendar_columns(data, month = TRUE, day = TRUE)
    data[, year := as.integer(year)]
    data <- data[!(month == 2L & day == 29L)]
    if (!nrow(data)) {
        return(data.table::data.table(
            activity_drs = character(),
            institution_id = character(),
            source_id = character(),
            experiment_id = character(),
            member_id = character(),
            table_id = character(),
            lon = numeric(),
            lat = numeric(),
            units = character(),
            value = numeric(),
            month = integer(),
            interval = factor()
        ))
    }

    identity <- morpher__context_identity_rows(data)
    data <- data.table::data.table(
        identity,
        units = as.character(data$units),
        value = as.numeric(data$value),
        year = as.integer(data$year),
        month = as.integer(data$month),
        interval = as.factor(data$period)
    )
    group_cols <- c(
        "activity_drs",
        "institution_id",
        "source_id",
        "experiment_id",
        "member_id",
        "table_id",
        "units",
        "month",
        "interval"
    )
    g_out <- collapse::GRP(
        data,
        group_cols,
        sort = FALSE,
        return.groups = TRUE,
        return.order = FALSE
    )
    agg <- collapse::fmean(
        collapse::get_vars(data, c("lon", "lat", "value")),
        g_out,
        na.rm = TRUE,
        use.g.names = FALSE
    )
    out <- collapse::add_vars(g_out$groups, agg) |>
        data.table::copy() |>
        data.table::setDT()
    yr_splits <- collapse::gsplit(data[["year"]], g_out, use.g.names = FALSE)
    out_month <- out$month
    out_val <- out$value
    out_units <- out$units
    values <- vapply(
        seq_len(nrow(out)),
        function(i) {
            days <- morpher__precip_month_days(
                collapse::funique(yr_splits[[i]], sort = TRUE),
                out_month[[i]]
            )
            converted <- morpher__precip_depth_checked(
                out_val[[i]],
                out_units[[i]],
                mean(days, na.rm = TRUE) * 86400
            )
            if (!isTRUE(converted$ok)) {
                cli::cli_abort(
                    "Unsupported precipitation units for {.val {variable_id}}: {.val {out_units[[i]]}}."
                )
            }
            converted$value
        },
        numeric(1L)
    )
    data.table::set(out, j = "value", value = as.numeric(values))
    data.table::set(out, j = "units", value = "mm")
    data.table::setcolorder(
        out,
        c(
            "activity_drs",
            "institution_id",
            "source_id",
            "experiment_id",
            "member_id",
            "table_id",
            "lon",
            "lat",
            "units",
            "value",
            "month",
            "interval"
        )
    )
    out[]
}
# }}}

# Report conservative precipitation fallbacks consistently across strict modes.
# original_morphing__precip_guard {{{
original_morphing__precip_guard <- function(rows, message, strict = TRUE) {
    if (!nrow(rows)) {
        return(invisible(NULL))
    }
    months <- paste(sort(unique(rows$month)), collapse = ", ")
    message <- sprintf("%s Month(s): %s.", message, months)
    if (isTRUE(strict)) {
        cli::cli_abort(message)
    }
    warning(message, call. = FALSE)
    invisible(NULL)
}
# }}}

# Apply monthly precipitation targets while preserving baseline wet-hour timing.
# original_morphing__precip_from_monthly {{{
original_morphing__precip_from_monthly <- function(
    data_epw,
    data_mean,
    strict = TRUE,
    change_factor = FALSE
) {
    if (!nrow(data_mean) || !"liquid_precip_depth" %in% names(data_epw)) {
        return(data.table::data.table())
    }
    rate_col <- "liquid_precip_rate"
    keep <- c(ORIGINAL_MORPHING_TIME_COLS, "liquid_precip_depth")
    if (rate_col %in% names(data_epw)) {
        keep <- c(keep, rate_col)
    }
    baseline <- data_epw[, .SD, .SDcols = keep]
    if (!rate_col %in% names(baseline)) {
        baseline[, (rate_col) := 0]
    }
    # Direct callers and the shared runner receive the same calculation view;
    # 999 mm and 99 h remain missing rather than becoming rainfall magnitudes.
    baseline <- epw_file__calculation_weather(
        baseline,
        c("liquid_precip_depth", "liquid_precip_rate")
    )
    baseline[,
        .baseline_precip_depth := pmax(
            0,
            as.numeric(liquid_precip_depth)
        )
    ]
    g_m <- collapse::GRP(
        baseline[["month"]],
        sort = FALSE,
        return.groups = TRUE,
        return.order = FALSE
    )
    b_depth <- baseline[[".baseline_precip_depth"]]
    monthly <- list(
        month = g_m$groups[[1L]],
        baseline_total = collapse::fsum(
            b_depth,
            g_m,
            use.g.names = FALSE,
            na.rm = TRUE
        ),
        baseline_missing_hours = g_m$group.sizes -
            collapse::fnobs(b_depth, g_m, use.g.names = FALSE),
        baseline_hours = g_m$group.sizes
    )

    data_mean <- data.table::copy(data_mean)
    monthly_index <- collapse::fmatch(data_mean[["month"]], monthly[["month"]])
    # Assign join results explicitly so package checks do not depend on
    # data.table's generated `i.` symbols for the diagnostic count columns.
    for (field in c(
        "baseline_total",
        "baseline_missing_hours",
        "baseline_hours"
    )) {
        data.table::set(
            data_mean,
            j = field,
            value = monthly[[field]][monthly_index]
        )
    }
    data_mean[, future_total := as.numeric(value)]

    missing_baseline <- data_mean[!is.finite(baseline_total)]
    original_morphing__precip_guard(
        missing_baseline,
        paste(
            "Baseline EPW liquid precipitation depth is missing for every",
            "hour; preserving missing precipitation in relaxed mode."
        ),
        strict = strict
    )
    partial_baseline <- data_mean[
        is.finite(baseline_total) &
            data_mean[["baseline_missing_hours"]] > 0L &
            data_mean[["baseline_missing_hours"]] <
                data_mean[["baseline_hours"]]
    ]
    original_morphing__precip_guard(
        partial_baseline,
        paste(
            "Baseline EPW liquid precipitation depth contains missing hours;",
            "scaling observed hours and preserving missing rows in relaxed mode."
        ),
        strict = strict
    )

    if (isTRUE(change_factor)) {
        data_mean[, reference_total := as.numeric(reference_value)]
        zero_reference <- data_mean[
            is.finite(reference_total) &
                reference_total <= .Machine$double.eps &
                future_total > .Machine$double.eps
        ]
        original_morphing__precip_guard(
            zero_reference,
            "Reference climate precipitation is zero while future precipitation is positive; preserving baseline precipitation in relaxed mode.",
            strict = strict
        )
        # Relaxed mode cannot infer new storm frequency from zero reference rain,
        # so it keeps the baseline precipitation magnitude unchanged.
        data_mean[,
            alpha := data.table::fifelse(
                reference_total > .Machine$double.eps,
                future_total / reference_total,
                data.table::fifelse(future_total <= .Machine$double.eps, 0, 1)
            )
        ]
        data_mean[, target_total := baseline_total * alpha]
        data_mean[, delta := future_total - reference_total]
    } else {
        data_mean[, target_total := future_total]
        data_mean[,
            alpha := data.table::fifelse(
                baseline_total > .Machine$double.eps,
                target_total / baseline_total,
                NA_real_
            )
        ]
        data_mean[, delta := target_total - baseline_total]
    }

    dry_target <- data_mean[
        is.finite(baseline_total) &
            baseline_total <= .Machine$double.eps &
            future_total > .Machine$double.eps
    ]
    original_morphing__precip_guard(
        dry_target,
        "Baseline EPW has no wet hours for positive target precipitation; keeping the month dry in relaxed mode.",
        strict = strict
    )
    # Without baseline wet hours, v1 deliberately refuses to synthesize event
    # timing and therefore leaves precipitation at zero for that month.
    data_mean[
        is.finite(baseline_total) &
            baseline_total <= .Machine$double.eps,
        `:=`(
            target_total = 0,
            alpha = NA_real_
        )
    ]

    data <- baseline[data_mean, on = "month", allow.cartesian = TRUE]
    scale <- data.table::fifelse(
        is.finite(data$baseline_total),
        data.table::fifelse(is.na(data$alpha), 0, data$alpha),
        NA_real_
    )
    # CMIP6 `pr` only supplies precipitation amount after time integration; the
    # EPW accumulation-quantity field retains its baseline value and missing
    # state because a monthly amount does not provide a new accumulation period.
    depth <- data$.baseline_precip_depth * scale
    data[, liquid_precip_depth := as.numeric(depth)]
    data[, liquid_precip_rate := as.numeric(liquid_precip_rate)]
    data[, .baseline_precip_depth := NULL]
    original_morphing__select_output(
        data,
        c("liquid_precip_depth", "liquid_precip_rate")
    )
}
# }}}

# Build original-morphing precipitation from future (and optional reference)
# monthly water-equivalent totals.
# original_morphing__precip {{{
original_morphing__precip <- function(
    data_epw,
    context,
    change_factor = FALSE
) {
    pr <- original_morphing__monthly_precip_variable(context, "pr")
    if (!nrow(pr)) {
        return(data.table::data.table())
    }
    if (isTRUE(change_factor)) {
        pr_ref <- original_morphing__monthly_precip_variable(
            context,
            "pr",
            reference = TRUE
        )
        if (!nrow(pr_ref)) {
            if (isTRUE(context$strict)) {
                cli::cli_abort(
                    "Change-factor morphing requires reference climate data for {.val pr}."
                )
            }
            warning(
                "Reference climate data are missing for pr; precipitation is left unchanged.",
                call. = FALSE
            )
            return(data.table::data.table())
        }
        pr <- original_morphing__attach_reference(pr, pr_ref, "reference_value")
        pr <- original_morphing__handle_missing_reference(
            pr,
            "pr",
            strict = context$strict
        )
    }
    original_morphing__precip_from_monthly(
        data_epw,
        pr,
        strict = context$strict,
        change_factor = change_factor
    )
}
# }}}

# Summarise runtime fallback and clipping states into inspectable factor rows
# and compact diagnostics without emitting one message per EPW hour.
# morpher__enhanced_factor_metadata {{{
morpher__enhanced_factor_metadata <- function(parts) {
    rows <- list()
    for (part_name in names(parts)) {
        part <- parts[[part_name]]
        if (!nrow(part) || !"factor_status" %in% names(part)) {
            next
        }
        by <- intersect(
            c(
                "source_id",
                "experiment_id",
                "member_id",
                "interval",
                "month",
                "factor_status",
                "method_applied"
            ),
            names(part)
        )
        g_meta <- collapse::GRP(
            collapse::get_vars(part, by),
            sort = FALSE,
            return.groups = TRUE,
            return.order = FALSE
        )
        delta_val <- if ("delta" %in% names(part)) {
            delta_raw <- as.numeric(part[["delta"]])
            d_mean <- collapse::fmean(
                delta_raw,
                g_meta,
                na.rm = TRUE,
                use.g.names = FALSE
            )
            d_n <- collapse::fnobs(
                delta_raw,
                g_meta,
                use.g.names = FALSE
            )
            if (any(d_n == 0L)) {
                d_mean[d_n == 0L] <- NaN
            }
            d_mean
        } else {
            rep(NA_real_, g_meta$N.groups)
        }
        alpha_val <- if ("alpha" %in% names(part)) {
            alpha_raw <- as.numeric(part[["alpha"]])
            a_mean <- collapse::fmean(
                alpha_raw,
                g_meta,
                na.rm = TRUE,
                use.g.names = FALSE
            )
            a_n <- collapse::fnobs(
                alpha_raw,
                g_meta,
                use.g.names = FALSE
            )
            if (any(a_n == 0L)) {
                a_mean[a_n == 0L] <- NaN
            }
            a_mean
        } else {
            rep(NA_real_, g_meta$N.groups)
        }
        summary <- collapse::add_vars(
            g_meta$groups,
            list(
                delta = delta_val,
                alpha = alpha_val,
                step = rep(part_name, g_meta$N.groups)
            )
        ) |>
            data.table::copy() |>
            data.table::setDT()
        rows[[length(rows) + 1L]] <- summary
    }
    factors <- if (length(rows)) {
        data.table::rbindlist(rows, use.names = TRUE, fill = TRUE)
    } else {
        data.table::data.table()
    }
    bad <- if (nrow(factors)) factors[factor_status != "ok"] else factors
    diagnostics <- lapply(seq_len(nrow(bad)), function(i) {
        status <- bad$factor_status[[i]]
        message <- switch(
            status,
            fallback_shift_missing_extremes = "Combined morphing fell back to shift because monthly extrema were incomplete or non-finite.",
            fallback_shift_flat_epw_dtr = "Combined morphing fell back to shift because the EPW mean daily range was not greater than 0.1 C.",
            fallback_shift_alpha_threshold = "Morphing fell back to shift because alpha exceeded epwshiftr.threshold_alpha.",
            fallback_shift_zero_reference = "Stretch morphing fell back to shift because the reference value was zero or non-finite.",
            fallback_shift_zero_epw_mean = "Stretch morphing fell back to shift because the EPW monthly mean was zero or non-finite.",
            saturation_clipped = "Specific humidity was clipped to the saturation state before RH and dew point were calculated.",
            sprintf("Enhanced morphing reported factor state %s.", status)
        )
        morpher__diagnostic(
            stage = "runtime",
            severity = "warning",
            code = status,
            message = message,
            variable_id = if (identical(bad$step[[i]], "tdb")) {
                "tas"
            } else if (identical(bad$step[[i]], "rh")) {
                "huss"
            } else {
                NA_character_
            },
            epw_field = if (identical(bad$step[[i]], "tdb")) {
                "dry_bulb_temperature"
            } else if (identical(bad$step[[i]], "rh")) {
                "relative_humidity"
            } else {
                NA_character_
            },
            period = if ("interval" %in% names(bad)) {
                bad$interval[[i]]
            } else {
                NA_character_
            },
            month = if ("month" %in% names(bad)) {
                bad$month[[i]]
            } else {
                NA_integer_
            },
            action = "Inspect the persisted factor status and input coverage for this month."
        )
    })
    list(
        factors = factors,
        diagnostics = morpher__bind_diagnostics(diagnostics)
    )
}
# }}}

# Execute common original-morphing EPW assembly after the runner has chosen
# whether fields come from absolute targets or future-minus-reference changes.
# original_morphing__execute {{{
original_morphing__execute <- function(context, change_factor = FALSE) {
    methods <- context$recipe$methods
    epw <- context$epw$clone()
    # Belcher calculations use an NA-based view while the cloned EpwFile keeps
    # its original sentinels for fields that this method does not replace.
    data_epw <- epw_file__calculation_weather(
        suppressMessages(epw$add_unit()$data())
    )
    field <- function(
        variable_id,
        epw_field,
        type,
        max_var = NULL,
        min_var = NULL,
        clamp = NULL
    ) {
        original_morphing__field(
            data_epw,
            context,
            variable_id,
            epw_field,
            type,
            change_factor = change_factor,
            max_var = max_var,
            min_var = min_var,
            clamp = clamp
        )
    }

    tdb <- field(
        "tas",
        "dry_bulb_temperature",
        methods[["tdb"]],
        max_var = "tasmax",
        min_var = "tasmin"
    )
    p <- field("psl", "atmospheric_pressure", methods[["p"]])

    # Keep the profile-specific humidity source decision in the shared flow so
    # both execution modes apply identical thermodynamic closure behavior.
    humidity_source <- original_morphing__humidity_source(context)
    if (identical(humidity_source, "huss")) {
        humidity <- original_morphing__huss_state(data_epw, context, tdb, p)
        rh <- humidity$rh
        tdew <- humidity$tdew
    } else {
        rh <- field(
            "hurs",
            "relative_humidity",
            methods[["rh"]],
            max_var = "hursmax",
            min_var = "hursmin",
            clamp = c(0, 100)
        )
        tdew <- if (!nrow(tdb) || !nrow(rh)) {
            data.table::data.table()
        } else {
            original_morphing__tdew(tdb, rh)
        }
    }

    data_epw[,
        horizontal_infrared_radiation_intensity_from_sky := as.numeric(
            horizontal_infrared_radiation_intensity_from_sky
        )
    ]
    hor_ir <- field(
        "rlds",
        "horizontal_infrared_radiation_intensity_from_sky",
        methods[["hor_ir"]]
    )

    data_epw[,
        global_horizontal_radiation := as.numeric(global_horizontal_radiation)
    ]
    glob_rad <- field(
        "rsds",
        "global_horizontal_radiation",
        methods[["glob_rad"]]
    )

    # Preserve the enhanced closure and published legacy radiation paths as
    # separate definitions after their shared monthly field has been built.
    if (identical(context$recipe$profile, "enhanced")) {
        radiation <- radiation__enhanced_chain(
            data_epw,
            glob_rad,
            epw,
            tdew,
            diffuse_model = context$recipe$options$diffuse_model,
            illuminance_model = context$recipe$options$illuminance_model
        )
        solar <- radiation$solar
        glob_rad <- radiation$glob_rad
        diff_rad <- radiation$diff_rad
        norm_rad <- radiation$norm_rad
        illuminance <- radiation$illuminance
    } else {
        solar <- data.table::data.table()
        illuminance <- data.table::data.table()
        diff_rad <- if (!nrow(glob_rad)) {
            data.table::data.table()
        } else {
            original_morphing__diffuse_radiation(data_epw, glob_rad)
        }
        loc <- morpher__epw_location(epw)
        norm_rad <- if (!nrow(glob_rad) || !nrow(diff_rad)) {
            data.table::data.table()
        } else {
            original_morphing__direct_normal_radiation(
                glob_rad,
                diff_rad,
                latitude = loc$latitude,
                longitude = loc$longitude,
                timezone = loc$timezone
            )
        }
    }

    wind <- field("sfcWind", "wind_speed", methods[["wind"]])
    total_cover <- original_morphing__total_sky_cover(
        data_epw,
        context,
        change_factor = change_factor
    )
    opaque_cover <- if (!nrow(total_cover)) {
        data.table::data.table()
    } else {
        original_morphing__opaque_sky_cover(data_epw, total_cover)
    }
    # Preserve baseline precipitation when the recipe explicitly disables the
    # climate signal, avoiding an unnecessary CMIP `pr` dependency.
    precip <- if (
        identical(
            context$recipe$options$precipitation,
            "off"
        )
    ) {
        data.table::data.table()
    } else {
        original_morphing__precip(
            data_epw,
            context,
            change_factor = change_factor
        )
    }
    snow <- original_morphing__snow_depth(data_epw, context)

    # Keep the established part order because it controls both field overlay
    # precedence and the persisted result contract fixed by the snapshots.
    parts <- list(
        tdb = tdb,
        tdew = tdew,
        rh = rh,
        p = p,
        hor_ir = hor_ir,
        solar = solar,
        glob_rad = glob_rad,
        norm_rad = norm_rad,
        diff_rad = diff_rad,
        illuminance = illuminance,
        wind = wind,
        total_cover = total_cover,
        opaque_cover = opaque_cover,
        snow_depth = snow$data,
        precip = precip
    )
    suppressMessages(epw$drop_unit())
    for (name in names(parts)) {
        parts[[name]] <- original_morphing__drop_units(
            parts[[name]],
            intersect(names(parts[[name]]), names(data_epw))
        )
    }
    metadata <- morpher__enhanced_factor_metadata(parts)
    morpher__engine_output(
        context,
        epw,
        parts,
        diagnostics = morpher__bind_diagnostics(
            metadata$diagnostics,
            snow$diagnostics
        ),
        factors = metadata$factors
    )
}
# }}}

# Retain the registered absolute-target runner while delegating its common EPW
# assembly to the shared original-morphing executor.
# original_morphing__absolute_run {{{
original_morphing__absolute_run <- function(context, backend = NULL) {
    original_morphing__execute(context, change_factor = FALSE)
}
# }}}

# Retain the registered change-factor runner and its no-reference fallback while
# delegating identified change cases to the shared original-morphing executor.
# original_morphing__run {{{
original_morphing__run <- function(context, backend = NULL) {
    if (is.null(context$reference_climate)) {
        # Without external historical climate, the EPW monthly climatology is
        # the reference. Applying future-minus-EPW changes is equivalent to the
        # absolute-target implementation, including precipitation scaling.
        return(original_morphing__absolute_run(context, backend))
    }

    original_morphing__execute(context, change_factor = TRUE)
}
# }}}

# vim: fdm=marker :
