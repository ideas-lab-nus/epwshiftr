#' @include epw-file.R
NULL

# Unified checked physical-unit normalization and conversion module.
#
# All meteorology unit aliases, accumulation-to-flux conversions, and variable
# target contracts live here so callers never guess cloud-cover scale from data
# magnitudes, infer accumulation intervals from timestamp gaps, or conflate
# energy density (Wh/m^2, J/m^2) with irradiance (W/m^2).

# Canonical alias lookup keyed by tolower(gsub("[[:space:]_*^()]", "", raw)).
# Keep energy density ("Wh/m^2") strictly distinct from flux ("W/m^2").
PHYSICAL_UNITS_ALIASES <- c(
    "k" = "K",
    "kelvin" = "K",
    "\u00b0c" = "degC",
    "degc" = "degC",
    "degreecelsius" = "degC",
    "degreescelsius" = "degC",
    "c" = "degC",
    "celsius" = "degC",
    "pa" = "Pa",
    "pascal" = "Pa",
    "pascals" = "Pa",
    "hpa" = "hPa",
    "hectopascal" = "hPa",
    "hectopascals" = "hPa",
    "mbar" = "hPa",
    "mb" = "hPa",
    "millibar" = "hPa",
    "millibars" = "hPa",
    "m/s" = "m/s",
    "ms-1" = "m/s",
    "w/m2" = "W/m^2",
    "wm-2" = "W/m^2",
    "wh/m2" = "Wh/m^2",
    "whm-2" = "Wh/m^2",
    "j/m2" = "J/m^2",
    "jm-2" = "J/m^2",
    "%" = "%",
    "percent" = "%",
    "percentage" = "%",
    "1" = "1",
    "0-1" = "1",
    "fraction" = "1",
    "dimensionless" = "1",
    "kg/kg" = "kg/kg",
    "kgkg-1" = "kg/kg",
    "m" = "m",
    "meter" = "m",
    "meters" = "m",
    "metre" = "m",
    "metres" = "m",
    "cm" = "cm",
    "centimeter" = "cm",
    "centimeters" = "cm",
    "centimetre" = "cm",
    "centimetres" = "cm",
    "mm" = "mm",
    "millimeter" = "mm",
    "millimeters" = "mm",
    "millimetre" = "mm",
    "millimetres" = "mm",
    "kgm-2" = "kg m-2",
    "kg/m2" = "kg m-2",
    "kgm-2s-1" = "kg m-2 s-1",
    "kg/m2/s" = "kg m-2 s-1",
    "kgm-2sec-1" = "kg m-2 s-1",
    "mmd-1" = "mm d-1",
    "mmday-1" = "mm d-1",
    "mm/day" = "mm d-1",
    "mm/d" = "mm d-1",
    "km" = "km",
    "kilometer" = "km",
    "kilometers" = "km",
    "kilometre" = "km",
    "kilometres" = "km",
    "degree" = "degree",
    "degrees" = "degree",
    "deg" = "degree",
    "d" = "d",
    "day" = "d",
    "days" = "d",
    "h" = "h",
    "hr" = "h",
    "hrs" = "h",
    "hour" = "h",
    "hours" = "h",
    "lx" = "lx",
    "lux" = "lx",
    "cd/m2" = "cd/m^2",
    "cdm-2" = "cd/m^2",
    "thousandths" = "thousandths"
)

PHYSICAL_UNITS_QUANTITY_ALLOWED <- list(
    temperature = c("K", "degC"),
    pressure = c("Pa", "hPa"),
    wind_speed = c("m/s"),
    fraction = c("%", "1"),
    relative_humidity = c("%"),
    specific_humidity = c("1", "kg/kg"),
    radiation = c("W/m^2", "Wh/m^2", "J/m^2"),
    precipitation = c("m", "mm", "kg m-2", "kg m-2 s-1", "mm d-1"),
    length = c("m", "cm", "mm")
)

PHYSICAL_UNITS_VARIABLE_SPECS <- list(
    tas = list(
        quantity = "temperature",
        allowed = c("K", "degC"),
        default_target = "K",
        error_prefix = "Unknown temperature units"
    ),
    tasmin = list(
        quantity = "temperature",
        allowed = c("K", "degC"),
        default_target = "K",
        error_prefix = "Unknown temperature units"
    ),
    tasmax = list(
        quantity = "temperature",
        allowed = c("K", "degC"),
        default_target = "K",
        error_prefix = "Unknown temperature units"
    ),
    tdps = list(
        quantity = "temperature",
        allowed = c("K", "degC"),
        default_target = "K",
        error_prefix = "Unknown temperature units"
    ),
    skt = list(
        quantity = "temperature",
        allowed = c("K", "degC"),
        default_target = "K",
        error_prefix = "Unknown temperature units"
    ),
    ps = list(
        quantity = "pressure",
        allowed = c("Pa", "hPa"),
        default_target = "Pa",
        error_prefix = "Unknown pressure units"
    ),
    psl = list(
        quantity = "pressure",
        allowed = c("Pa", "hPa"),
        default_target = "Pa",
        error_prefix = "Unknown pressure units"
    ),
    uas = list(
        quantity = "wind_speed",
        allowed = "m/s",
        default_target = "m s-1",
        error_prefix = "Unknown wind units"
    ),
    vas = list(
        quantity = "wind_speed",
        allowed = "m/s",
        default_target = "m s-1",
        error_prefix = "Unknown wind units"
    ),
    sfcWind = list(
        quantity = "wind_speed",
        allowed = "m/s",
        default_target = "m s-1",
        error_prefix = "Unknown wind units"
    ),
    clt = list(
        quantity = "fraction",
        allowed = c("%", "1"),
        default_target = "%",
        error_prefix = "Unknown cloud-cover units"
    ),
    rsds = list(
        quantity = "radiation",
        allowed = c("W/m^2", "Wh/m^2", "J/m^2"),
        default_target = "W m-2",
        error_prefix = "Unknown radiation units"
    ),
    rsdsdiff = list(
        quantity = "radiation",
        allowed = c("W/m^2", "Wh/m^2", "J/m^2"),
        default_target = "W m-2",
        error_prefix = "Unknown radiation units"
    ),
    fdir = list(
        quantity = "radiation",
        allowed = c("W/m^2", "Wh/m^2", "J/m^2"),
        default_target = "W m-2",
        error_prefix = "Unknown radiation units"
    ),
    rlds = list(
        quantity = "radiation",
        allowed = c("W/m^2", "Wh/m^2", "J/m^2"),
        default_target = "W m-2",
        error_prefix = "Unknown radiation units"
    ),
    pr = list(
        quantity = "precipitation",
        allowed = c("m", "mm", "kg m-2", "kg m-2 s-1", "mm d-1"),
        default_target = "kg m-2 s-1",
        error_prefix = "Unknown precipitation units"
    ),
    hurs = list(
        quantity = "relative_humidity",
        allowed = "%",
        default_target = "%",
        error_prefix = "Unknown relative-humidity units"
    ),
    hursmin = list(
        quantity = "relative_humidity",
        allowed = "%",
        default_target = "%",
        error_prefix = "Unknown relative-humidity units"
    ),
    hursmax = list(
        quantity = "relative_humidity",
        allowed = "%",
        default_target = "%",
        error_prefix = "Unknown relative-humidity units"
    ),
    huss = list(
        quantity = "specific_humidity",
        allowed = c("1", "kg/kg"),
        default_target = "1",
        error_prefix = "Unknown specific-humidity units"
    ),
    snd = list(
        quantity = "length",
        allowed = c("m", "cm", "mm"),
        default_target = "m",
        error_prefix = "Unknown snow-depth units"
    )
)

# Extract a scalar character string without depending on R/store.R.
# physical_units__chr1 {{{
physical_units__chr1 <- function(x) {
    if (is.null(x) || length(x) != 1L) {
        return(NA_character_)
    }
    if (is.factor(x)) {
        x <- as.character(x)
    }
    if (!is.character(x) || is.na(x)) {
        return(NA_character_)
    }
    x
}
# }}}

# Format missing or empty unit strings for diagnostic messages.
# physical_units__label {{{
physical_units__label <- function(x) {
    if (is.null(x) || length(x) != 1L) {
        return("<missing>")
    }
    if (is.factor(x)) {
        x <- as.character(x)
    }
    if (!is.character(x) || is.na(x) || !nzchar(x)) {
        return("<missing>")
    }
    x
}
# }}}

# Normalize one or more unit strings to canonical package unit labels.
# Unrecognized, missing, or empty strings always return NA_character_.
# physical_units__alias {{{
physical_units__alias <- function(units) {
    if (is.null(units) || !length(units)) {
        return(character())
    }
    if (is.factor(units)) {
        units <- as.character(units)
    }
    if (!is.character(units)) {
        return(rep(NA_character_, length(units)))
    }
    out <- rep(NA_character_, length(units))
    valid <- !is.na(units) & nzchar(units)
    if (!any(valid)) {
        return(out)
    }
    keys <- tolower(gsub("[[:space:]_*^()]", "", units[valid]))
    non_empty <- nzchar(keys)
    if (any(non_empty)) {
        matched <- unname(PHYSICAL_UNITS_ALIASES[keys[non_empty]])
        idx <- which(valid)[non_empty]
        out[idx] <- matched
    }
    out
}
# }}}

# Validate an explicit finite positive accumulation interval in seconds.
# Never defaults to 3600 inside R/physical-units.R.
# physical_units__validate_step {{{
physical_units__validate_step <- function(
    step_seconds,
    context = "accumulation conversion"
) {
    if (
        length(step_seconds) != 1L ||
            !is.numeric(step_seconds) ||
            !is.finite(step_seconds) ||
            step_seconds <= 0
    ) {
        return(list(
            ok = FALSE,
            value = NA_real_,
            message = sprintf(
                "Explicit finite positive `step_seconds` is required for %s.",
                context
            )
        ))
    }
    list(ok = TRUE, value = as.numeric(step_seconds), message = NA_character_)
}
# }}}

# Look up the physical-unit contract for one meteorological variable.
# physical_units__variable_spec {{{
physical_units__variable_spec <- function(variable, error = TRUE) {
    key <- physical_units__chr1(variable)
    if (
        is.na(key) ||
            !nzchar(key) ||
            !key %in% names(PHYSICAL_UNITS_VARIABLE_SPECS)
    ) {
        if (isTRUE(error)) {
            cli::cli_abort("Unsupported raw variable {.val {variable}}.")
        }
        return(NULL)
    }
    PHYSICAL_UNITS_VARIABLE_SPECS[[key]]
}
# }}}

# Determine the temporal kind ("instantaneous", "accumulation", "interval_mean")
# implied by one variable and canonical unit.
# physical_units__temporal_kind {{{
physical_units__temporal_kind <- function(quantity, unit_canon) {
    if (identical(quantity, "radiation")) {
        if (unit_canon %in% c("J/m^2", "Wh/m^2")) {
            return("accumulation")
        }
        return("interval_mean")
    }
    if (identical(quantity, "precipitation")) {
        if (unit_canon %in% c("m", "mm", "kg m-2")) {
            return("accumulation")
        }
        return("interval_mean")
    }
    "instantaneous"
}
# }}}

# Convert a numeric vector between checked physical units without guessing
# cloud-cover scale or accumulation intervals. Unit validation always runs
# before empty or all-NA value checks.
# physical_units__convert_checked {{{
physical_units__convert_checked <- function(
    value,
    from,
    to,
    step_seconds = NULL,
    quantity = NULL,
    variable = NULL
) {
    out_value <- as.numeric(value)
    from_raw <- physical_units__chr1(from)
    to_raw <- physical_units__chr1(to)
    from_canon <- physical_units__alias(from_raw)
    to_canon <- physical_units__alias(to_raw)

    if (is.na(from_canon) || is.na(to_canon)) {
        return(list(
            value = out_value,
            ok = FALSE,
            from = from_canon,
            to = to_canon,
            message = sprintf(
                "Unsupported physical unit (%s -> %s).",
                physical_units__label(from),
                physical_units__label(to)
            )
        ))
    }

    resolved_quantity <- quantity
    if (!is.null(variable)) {
        spec <- physical_units__variable_spec(variable, error = FALSE)
        if (is.null(spec)) {
            return(list(
                value = out_value,
                ok = FALSE,
                from = from_canon,
                to = to_canon,
                message = sprintf(
                    "Unsupported raw variable '%s'.",
                    physical_units__label(variable)
                )
            ))
        }
        if (!from_canon %in% spec$allowed || !to_canon %in% spec$allowed) {
            return(list(
                value = out_value,
                ok = FALSE,
                from = from_canon,
                to = to_canon,
                message = sprintf(
                    "Unsupported unit conversion for variable '%s' from %s to %s.",
                    variable,
                    physical_units__label(from),
                    physical_units__label(to)
                )
            ))
        }
        if (is.null(resolved_quantity)) {
            resolved_quantity <- spec$quantity
        } else if (!identical(resolved_quantity, spec$quantity)) {
            return(list(
                value = out_value,
                ok = FALSE,
                from = from_canon,
                to = to_canon,
                message = sprintf(
                    "Variable '%s' uses quantity '%s', not '%s'.",
                    variable,
                    spec$quantity,
                    physical_units__label(resolved_quantity)
                )
            ))
        }
    } else if (!is.null(resolved_quantity)) {
        q_key <- physical_units__chr1(resolved_quantity)
        if (
            is.na(q_key) || !q_key %in% names(PHYSICAL_UNITS_QUANTITY_ALLOWED)
        ) {
            return(list(
                value = out_value,
                ok = FALSE,
                from = from_canon,
                to = to_canon,
                message = sprintf(
                    "Unsupported physical quantity '%s'.",
                    physical_units__label(resolved_quantity)
                )
            ))
        }
        allowed_q <- PHYSICAL_UNITS_QUANTITY_ALLOWED[[q_key]]
        if (!from_canon %in% allowed_q || !to_canon %in% allowed_q) {
            return(list(
                value = out_value,
                ok = FALSE,
                from = from_canon,
                to = to_canon,
                message = sprintf(
                    "Unsupported unit conversion for quantity '%s' from %s to %s.",
                    q_key,
                    physical_units__label(from),
                    physical_units__label(to)
                )
            ))
        }
        resolved_quantity <- q_key
    }

    if (identical(from_canon, to_canon)) {
        return(list(
            value = out_value,
            ok = TRUE,
            from = from_canon,
            to = to_canon,
            message = NA_character_
        ))
    }

    # Temperature
    if (identical(from_canon, "K") && identical(to_canon, "degC")) {
        return(list(
            value = out_value - 273.15,
            ok = TRUE,
            from = from_canon,
            to = to_canon,
            message = NA_character_
        ))
    }
    if (identical(from_canon, "degC") && identical(to_canon, "K")) {
        return(list(
            value = out_value + 273.15,
            ok = TRUE,
            from = from_canon,
            to = to_canon,
            message = NA_character_
        ))
    }

    # Pressure
    if (identical(from_canon, "hPa") && identical(to_canon, "Pa")) {
        return(list(
            value = out_value * 100,
            ok = TRUE,
            from = from_canon,
            to = to_canon,
            message = NA_character_
        ))
    }
    if (identical(from_canon, "Pa") && identical(to_canon, "hPa")) {
        return(list(
            value = out_value / 100,
            ok = TRUE,
            from = from_canon,
            to = to_canon,
            message = NA_character_
        ))
    }

    # Dimensionless "1" disambiguation:
    # - Fraction/cloud cover: "1" <-> "%" (* 100 / 100)
    # - Specific humidity: "1" <-> "kg/kg" (identity)
    if (
        (identical(from_canon, "1") && identical(to_canon, "%")) ||
            (identical(from_canon, "%") && identical(to_canon, "1"))
    ) {
        if (!identical(resolved_quantity, "fraction")) {
            return(list(
                value = out_value,
                ok = FALSE,
                from = from_canon,
                to = to_canon,
                message = sprintf(
                    "Conversion between %s and %s requires fraction/cloud-cover context.",
                    from_canon,
                    to_canon
                )
            ))
        }
        converted <- if (identical(from_canon, "1")) {
            out_value * 100
        } else {
            out_value / 100
        }
        return(list(
            value = converted,
            ok = TRUE,
            from = from_canon,
            to = to_canon,
            message = NA_character_
        ))
    }

    if (
        (identical(from_canon, "1") && identical(to_canon, "kg/kg")) ||
            (identical(from_canon, "kg/kg") && identical(to_canon, "1"))
    ) {
        if (
            !is.null(resolved_quantity) &&
                !identical(resolved_quantity, "specific_humidity")
        ) {
            return(list(
                value = out_value,
                ok = FALSE,
                from = from_canon,
                to = to_canon,
                message = sprintf(
                    "Unsupported unit conversion from %s to %s for quantity '%s'.",
                    from_canon,
                    to_canon,
                    resolved_quantity
                )
            ))
        }
        return(list(
            value = out_value,
            ok = TRUE,
            from = from_canon,
            to = to_canon,
            message = NA_character_
        ))
    }

    # Radiation: pure energy ("J/m^2" <-> "Wh/m^2") vs flux ("W/m^2")
    rad_units <- c("W/m^2", "Wh/m^2", "J/m^2")
    if (from_canon %in% rad_units && to_canon %in% rad_units) {
        if (identical(from_canon, "J/m^2") && identical(to_canon, "Wh/m^2")) {
            return(list(
                value = out_value / 3600,
                ok = TRUE,
                from = from_canon,
                to = to_canon,
                message = NA_character_
            ))
        }
        if (identical(from_canon, "Wh/m^2") && identical(to_canon, "J/m^2")) {
            return(list(
                value = out_value * 3600,
                ok = TRUE,
                from = from_canon,
                to = to_canon,
                message = NA_character_
            ))
        }
        step <- physical_units__validate_step(
            step_seconds,
            context = sprintf(
                "%s to %s radiation conversion",
                from_canon,
                to_canon
            )
        )
        if (!isTRUE(step$ok)) {
            return(list(
                value = out_value,
                ok = FALSE,
                from = from_canon,
                to = to_canon,
                message = step$message
            ))
        }
        s <- step$value
        converted <- if (
            identical(from_canon, "J/m^2") && identical(to_canon, "W/m^2")
        ) {
            out_value / s
        } else if (
            identical(from_canon, "W/m^2") && identical(to_canon, "J/m^2")
        ) {
            out_value * s
        } else if (
            identical(from_canon, "Wh/m^2") && identical(to_canon, "W/m^2")
        ) {
            out_value * 3600 / s
        } else {
            out_value * s / 3600
        }
        return(list(
            value = converted,
            ok = TRUE,
            from = from_canon,
            to = to_canon,
            message = NA_character_
        ))
    }

    # Length / water-equivalent depth (1 mm == 1 kg m-2 at 1000 kg m-3)
    depth_to_mm <- c("m" = 1000, "cm" = 10, "mm" = 1, "kg m-2" = 1)
    if (
        from_canon %in% names(depth_to_mm) && to_canon %in% names(depth_to_mm)
    ) {
        if (
            (identical(from_canon, "cm") || identical(to_canon, "cm")) &&
                (identical(from_canon, "kg m-2") ||
                    identical(to_canon, "kg m-2"))
        ) {
            return(list(
                value = out_value,
                ok = FALSE,
                from = from_canon,
                to = to_canon,
                message = sprintf(
                    "Unsupported unit conversion from %s to %s.",
                    from_canon,
                    to_canon
                )
            ))
        }
        converted <- out_value *
            (unname(depth_to_mm[from_canon]) / unname(depth_to_mm[to_canon]))
        return(list(
            value = converted,
            ok = TRUE,
            from = from_canon,
            to = to_canon,
            message = NA_character_
        ))
    }

    # Precipitation rate / depth
    pr_accum <- c("m", "mm", "kg m-2")
    pr_rate <- c("kg m-2 s-1", "mm d-1")
    if (
        from_canon %in%
            c(pr_accum, pr_rate) &&
            to_canon %in% c(pr_accum, pr_rate)
    ) {
        if (from_canon %in% pr_rate && to_canon %in% pr_rate) {
            converted <- if (identical(from_canon, "kg m-2 s-1")) {
                out_value * 86400
            } else {
                out_value / 86400
            }
            return(list(
                value = converted,
                ok = TRUE,
                from = from_canon,
                to = to_canon,
                message = NA_character_
            ))
        }
        step <- physical_units__validate_step(
            step_seconds,
            context = sprintf(
                "%s to %s precipitation conversion",
                from_canon,
                to_canon
            )
        )
        if (!isTRUE(step$ok)) {
            return(list(
                value = out_value,
                ok = FALSE,
                from = from_canon,
                to = to_canon,
                message = step$message
            ))
        }
        s <- step$value
        depth_mm <- if (from_canon %in% pr_accum) {
            out_value * unname(depth_to_mm[from_canon])
        } else if (identical(from_canon, "kg m-2 s-1")) {
            out_value * s
        } else {
            out_value * s / 86400
        }
        converted <- if (to_canon %in% pr_accum) {
            depth_mm / unname(depth_to_mm[to_canon])
        } else if (identical(to_canon, "kg m-2 s-1")) {
            depth_mm / s
        } else {
            depth_mm * 86400 / s
        }
        return(list(
            value = converted,
            ok = TRUE,
            from = from_canon,
            to = to_canon,
            message = NA_character_
        ))
    }

    list(
        value = out_value,
        ok = FALSE,
        from = from_canon,
        to = to_canon,
        message = sprintf(
            "Unsupported unit conversion from %s to %s.",
            from_canon,
            to_canon
        )
    )
}
# }}}

# Convert one meteorological variable through its variable contract, returning
# a checked result with value, target unit string, and temporal kinds.
# physical_units__convert_variable_checked {{{
physical_units__convert_variable_checked <- function(
    value,
    units,
    variable,
    to = NULL,
    step_seconds = NULL,
    allowed_from = NULL
) {
    spec <- physical_units__variable_spec(variable, error = FALSE)
    if (is.null(spec)) {
        return(list(
            value = as.numeric(value),
            units = NA_character_,
            raw_units = NA_character_,
            temporal_kind = NA_character_,
            raw_temporal_kind = NA_character_,
            ok = FALSE,
            message = sprintf(
                "Unsupported raw variable '%s'.",
                physical_units__label(variable)
            )
        ))
    }
    raw_label <- physical_units__label(units)
    from_canon <- physical_units__alias(physical_units__chr1(units))
    allowed_canon <- if (is.null(allowed_from)) {
        spec$allowed
    } else {
        physical_units__alias(allowed_from)
    }
    if (is.na(from_canon) || !from_canon %in% allowed_canon) {
        return(list(
            value = as.numeric(value),
            units = NA_character_,
            raw_units = from_canon,
            temporal_kind = NA_character_,
            raw_temporal_kind = NA_character_,
            ok = FALSE,
            message = sprintf("%s '%s'.", spec$error_prefix, raw_label)
        ))
    }
    target_label <- if (is.null(to)) {
        spec$default_target
    } else {
        physical_units__chr1(to)
    }
    converted <- physical_units__convert_checked(
        value = value,
        from = from_canon,
        to = target_label,
        step_seconds = step_seconds,
        variable = variable
    )
    if (!isTRUE(converted$ok)) {
        return(list(
            value = converted$value,
            units = target_label,
            raw_units = from_canon,
            temporal_kind = NA_character_,
            raw_temporal_kind = NA_character_,
            ok = FALSE,
            message = converted$message
        ))
    }
    list(
        value = converted$value,
        units = target_label,
        raw_units = from_canon,
        temporal_kind = physical_units__temporal_kind(
            spec$quantity,
            converted$to
        ),
        raw_temporal_kind = physical_units__temporal_kind(
            spec$quantity,
            from_canon
        ),
        ok = TRUE,
        message = NA_character_
    )
}
# }}}

# Convert one meteorological variable and abort on any unit, step-duration, or
# variable contract failure.
# physical_units__convert_variable {{{
physical_units__convert_variable <- function(
    value,
    units,
    variable,
    to = NULL,
    step_seconds = NULL,
    allowed_from = NULL
) {
    res <- physical_units__convert_variable_checked(
        value = value,
        units = units,
        variable = variable,
        to = to,
        step_seconds = step_seconds,
        allowed_from = allowed_from
    )
    if (!isTRUE(res$ok)) {
        cli::cli_abort("{res$message}")
    }
    list(
        value = res$value,
        units = res$units,
        temporal_kind = res$temporal_kind,
        raw_temporal_kind = res$raw_temporal_kind
    )
}
# }}}

# vim: fdm=marker :
