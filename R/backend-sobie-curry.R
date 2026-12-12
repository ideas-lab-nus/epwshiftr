#' @include weather-temperature.R
NULL

# Sobie-Curry daily backend
# The backend adjusts only the four thermodynamic EPW fields described by Sobie
# and Curry (2025). Each rule declares the daily CMIP variables needed by both
# the paper-faithful transformation and the harmonized humidity closure.
EPW_MORPH_SOBIE_CURRY_METHODS <- c(
    tdb = "mean_dtr_anomaly",
    tdew = "mean_sd_anomaly",
    rh = "multiplicative",
    pressure = "additive"
)

EPW_MORPH_SOBIE_CURRY_RULES <- data.table::data.table(
    step = c("tdb", "tdew", "rh", "pressure"),
    epw_field = c(
        "dry_bulb_temperature",
        "dew_point_temperature",
        "relative_humidity",
        "atmospheric_pressure"
    ),
    variable_id = c(
        "tasmin,tasmax",
        "tas,huss,ps",
        "tas,huss,ps",
        "ps"
    ),
    optional_variable_id = NA_character_,
    method = unname(EPW_MORPH_SOBIE_CURRY_METHODS),
    required = TRUE,
    derived = FALSE,
    method_choices = as.list(unname(EPW_MORPH_SOBIE_CURRY_METHODS))
)

# The published method uses a 21-day moving window. The tolerance controls only
# explicit zero-denominator fallbacks and never changes the method equations.
EPW_MORPH_SOBIE_CURRY_OPTIONS <- list(
    window_days = 21L,
    tolerance = 1e-8
)

# Validate JSON-safe Sobie-Curry settings before either recipe persistence or
# pipeline execution so resumed workflows cannot reinterpret their options.
# sobie__backend_options {{{
sobie__backend_options <- function(options = NULL) {
    temperature__backend_options(
        options,
        defaults = EPW_MORPH_SOBIE_CURRY_OPTIONS,
        label = "Sobie-Curry"
    )
}
# }}}

# Resolve one consistent humidity and pressure variable pair shared by both
# future and historical daily climate data using the canonical priority list
# `SOBIE_CURRY_THERMO_PAIRS`. Rejects pairing `huss` with `psl` because
# sea-level pressure is physically invalid when deriving surface RH from HUSS.
# sobie__resolve_inputs {{{
sobie__resolve_inputs <- function(future_data, historical_data) {
    extract_vars <- function(x, label) {
        if (!is.data.frame(x) || !"variable_id" %in% names(x)) {
            cli::cli_abort(
                "{.arg {label}} must be a climate table with a {.field variable_id} column."
            )
        }
        collapse::funique(as.character(x[["variable_id"]]))
    }
    fut_vars <- extract_vars(future_data, "future climate")
    hist_vars <- extract_vars(historical_data, "historical climate")
    both_vars <- intersect(fut_vars, hist_vars)
    core <- SOBIE_CURRY_CORE_VARIABLES
    missing_core <- setdiff(core, both_vars)
    if (length(missing_core)) {
        cli::cli_abort(
            "Sobie-Curry requires aligned daily {.val {core}} in both future and historical climate data (missing: {.val {missing_core}})."
        )
    }

    for (pair in SOBIE_CURRY_THERMO_PAIRS) {
        if (all(c(pair$humidity, pair$pressure) %in% both_vars)) {
            return(list(
                humidity_source = pair$humidity,
                pressure_source = pair$pressure,
                required_variables = c(core, pair$humidity, pair$pressure),
                optional_huss = identical(pair$humidity, "hurs") &&
                    identical(pair$pressure, "psl") &&
                    "huss" %in% both_vars
            ))
        }
    }
    if (all(c("huss", "psl") %in% both_vars)) {
        cli::cli_abort(c(
            "Sobie-Curry cannot pair daily {.val huss} with sea-level pressure {.val psl}.",
            "i" = "Deriving surface relative humidity from {.val huss} requires surface pressure {.val ps}; otherwise provide native daily {.val hurs} with {.val psl} or {.val ps}."
        ))
    }
    cli::cli_abort(
        paste(
            "Sobie-Curry requires aligned daily tas, tasmin, tasmax paired with",
            "(huss, ps), (hurs, ps), or (hurs, psl) in both future and historical climate data."
        )
    )
}
# }}}

# Align optional daily `huss` onto an already-validated (time, annual_phase)
# grid without risking failures or NAs in required variables when `huss` has
# extra, shifted, or invalid rows. Returns NULL whenever complete alignment is
# not achieved so callers can fall back symmetrically to derived HUSS.
# sobie__align_optional_huss {{{
sobie__align_optional_huss <- function(data, target_time, target_phase, name) {
    raw_dt <- data.table::as.data.table(data)
    huss_idx <- collapse::whichv(raw_dt[["variable_id"]], "huss")
    if (!length(huss_idx)) {
        return(NULL)
    }
    huss_raw <- collapse::ss(raw_dt, huss_idx, check = FALSE)
    huss_norm <- tryCatch(
        weather__normalize_climate_units(
            huss_raw,
            name = name,
            expected_frequency = "day",
            target_units = c(huss = "1"),
            required_cols = c(
                "variable_id",
                "time",
                "annual_phase",
                "value",
                "units",
                "frequency"
            ),
            required_variables = "huss"
        ),
        error = function(e) NULL
    )
    if (is.null(huss_norm) || !nrow(huss_norm)) {
        return(NULL)
    }
    key_cols <- c("time", "annual_phase")
    dup_mask <- collapse::fduplicated(
        collapse::ss(huss_norm, j = key_cols, check = FALSE),
        all = TRUE
    )
    if (any(dup_mask)) {
        dup_rows <- collapse::ss(
            huss_norm,
            collapse::whichv(dup_mask, TRUE),
            c(key_cols, "value"),
            check = FALSE
        )
        conflicts <- dup_rows[,
            .(values = collapse::fnunique(.SD[["value"]])),
            by = key_cols
        ]
        if (any(conflicts[["values"]] > 1L)) {
            return(NULL)
        }
        keep_idx <- collapse::whichv(
            collapse::fduplicated(collapse::ss(
                huss_norm,
                j = key_cols,
                check = FALSE
            )),
            FALSE
        )
        huss_norm <- collapse::ss(huss_norm, keep_idx, check = FALSE)
    }
    pos <- collapse::fmatch(
        list(target_time, target_phase),
        list(huss_norm[["time"]], huss_norm[["annual_phase"]]),
        nomatch = NA_integer_,
        overid = 2L
    )
    if (anyNA(pos)) {
        return(NULL)
    }
    vals <- as.numeric(huss_norm[["value"]][pos])
    if (any(!is.finite(vals) | vals < 0 | vals >= 1)) {
        return(NULL)
    }
    vals
}
# }}}

# Normalize daily CMIP rows and derive daily relative humidity and dew point
# from either (tas, huss, ps) or native (tas, hurs) plus surface/sea-level
# pressure before factor estimation.
# sobie__climate {{{
sobie__climate <- function(
    data,
    name,
    input_spec = NULL
) {
    if (is.null(input_spec)) {
        input_spec <- list(
            humidity_source = "huss",
            pressure_source = "ps",
            required_variables = c("tas", "tasmin", "tasmax", "huss", "ps"),
            optional_huss = FALSE
        )
    }
    variables <- input_spec$required_variables
    humidity_source <- input_spec$humidity_source
    pressure_source <- input_spec$pressure_source
    all_target_units <- c(
        tas = "K",
        tasmin = "K",
        tasmax = "K",
        huss = "1",
        hurs = "%",
        ps = "Pa",
        psl = "Pa"
    )
    target_units <- all_target_units[variables]

    # Restrict rows strictly to the required variable set before normalization
    # and pivoting so optional or unused variables can never inject NAs or
    # timestamp mismatches into required columns.
    raw_dt <- data.table::as.data.table(data)
    keep_rows <- raw_dt[["variable_id"]] %iin% variables
    if (length(keep_rows) < nrow(raw_dt)) {
        raw_dt <- collapse::ss(raw_dt, keep_rows, check = FALSE)
    }

    normalized <- weather__normalize_climate_units(
        raw_dt,
        name = name,
        expected_frequency = "day",
        target_units = target_units,
        required_cols = c(
            "variable_id",
            "time",
            "annual_phase",
            "value",
            "units",
            "frequency"
        ),
        required_variables = variables
    )
    daily__check_phase(
        normalized[["annual_phase"]],
        sprintf("%s[['annual_phase']]", name)
    )

    # Fast-path duplicate check avoids grouping 54k+ rows when timestamps are
    # already unique per variable (the standard CMIP6 case).
    key_cols <- c("variable_id", "time", "annual_phase")
    dup_mask <- collapse::fduplicated(
        collapse::ss(normalized, j = key_cols, check = FALSE),
        all = TRUE
    )
    if (any(dup_mask)) {
        dup_rows <- collapse::ss(
            normalized,
            collapse::whichv(dup_mask, TRUE),
            c(key_cols, "value"),
            check = FALSE
        )
        conflicts <- dup_rows[,
            .(values = collapse::fnunique(.SD[["value"]])),
            by = key_cols
        ]
        bad_idx <- which(conflicts[["values"]] > 1L)
        if (length(bad_idx)) {
            bad_var <- conflicts[["variable_id"]][[bad_idx[[1L]]]]
            cli::cli_abort(
                "Sobie-Curry variable {.val {bad_var}} has conflicting values at aligned timestamps."
            )
        }
        keep_idx <- collapse::whichv(
            collapse::fduplicated(collapse::ss(
                normalized,
                j = key_cols,
                check = FALSE
            )),
            FALSE
        )
        normalized <- collapse::ss(normalized, keep_idx, check = FALSE)
    }

    wide <- collapse::pivot(
        normalized,
        ids = c("time", "annual_phase"),
        values = "value",
        names = "variable_id",
        how = "wider",
        FUN = "first",
        sort = FALSE
    )
    incomplete <- any(vapply(
        variables,
        function(v) !v %in% names(wide) || anyNA(wide[[v]]),
        logical(1L)
    ))
    if (incomplete) {
        cli::cli_abort(
            "{.arg {name}} requires aligned daily {.val {variables}} values."
        )
    }
    if (any(wide[["tasmax"]] < wide[["tasmin"]])) {
        cli::cli_abort(
            "{.arg {name}} contains daily tasmax values below tasmin."
        )
    }

    pressure_vals <- as.numeric(wide[[pressure_source]])
    if (any(!is.finite(pressure_vals) | pressure_vals <= 0)) {
        cli::cli_abort(
            "{.arg {name}} contains non-positive or non-finite {.val {pressure_source}} values."
        )
    }

    to_celsius <- function(x) {
        converted <- physical_units__convert_checked(
            x,
            "K",
            "degC",
            quantity = "temperature"
        )
        if (!isTRUE(converted$ok)) {
            cli::cli_abort("{converted$message}")
        }
        converted$value
    }
    dry_mean <- to_celsius((wide[["tasmin"]] + wide[["tasmax"]]) / 2)
    dry_minimum <- to_celsius(wide[["tasmin"]])
    dry_maximum <- to_celsius(wide[["tasmax"]])
    dry_temperature <- to_celsius(wide[["tas"]])

    if (identical(humidity_source, "huss")) {
        relative_humidity <- epwphys__hurs_from_huss_si(
            wide[["huss"]],
            wide[["tas"]],
            pressure_vals
        )
        direct_huss <- as.numeric(wide[["huss"]])
        has_direct_huss <- TRUE
    } else {
        relative_humidity <- as.numeric(wide[["hurs"]])
        if (any(!is.finite(relative_humidity) | relative_humidity < 0)) {
            cli::cli_abort(
                "{.arg {name}} contains negative or non-finite daily {.val hurs} values."
            )
        }
        aligned_huss <- if (isTRUE(input_spec$optional_huss)) {
            sobie__align_optional_huss(
                data = data,
                target_time = wide[["time"]],
                target_phase = wide[["annual_phase"]],
                name = name
            )
        } else {
            NULL
        }
        has_direct_huss <- !is.null(aligned_huss)
        # Defer derived specific humidity computation to
        # sobie__populate_specific_humidity() so (hurs, ps) and (hurs, psl)
        # share one symmetric calculation path without duplicated work.
        direct_huss <- if (has_direct_huss) {
            aligned_huss
        } else {
            rep.int(NA_real_, nrow(wide))
        }
    }

    dew_point <- epwphys__dew_point_from_rh(
        dry_temperature,
        relative_humidity / 100
    )
    norm_years <- climate_agg__resolve_years(normalized)
    years_col <- if (!is.null(norm_years)) {
        m_yr <- collapse::fmatch(
            wide[["time"]],
            normalized[["time"]],
            overid = 2L
        )
        as.integer(norm_years[m_yr])
    } else {
        as.integer(format(wide[["time"]], "%Y", tz = "UTC"))
    }
    out <- data.table::data.table(
        time = wide[["time"]],
        year = years_col,
        annual_phase = wide[["annual_phase"]],
        dry_temperature = dry_temperature,
        dry_mean = dry_mean,
        dry_minimum = dry_minimum,
        dry_maximum = dry_maximum,
        specific_humidity = direct_huss,
        dew_point = dew_point,
        relative_humidity = relative_humidity,
        pressure = pressure_vals
    )
    attr(out, "sobie_has_direct_huss") <- has_direct_huss
    out
}
# }}}

# Estimate one unsmoothed statistic for every calendar-neutral target day.
# Native 360-, 365-, and 366-day phases are mapped to their nearest containing
# interval on the shared 365-day grid before interannual statistics are taken.
# sobie__daily_statistics {{{
sobie__daily_statistics <- function(
    data,
    value,
    target_year_days = 365L,
    climate_aggregate = NULL
) {
    agg_spec <- climate_agg__normalize(climate_aggregate)
    use_default <- climate_agg__is_default_mean(agg_spec)
    checkmate::assert_data_frame(data)
    checkmate::assert_string(value, min.chars = 1L)
    if (!value %in% names(data)) {
        cli::cli_abort(
            "Sobie-Curry climate input lacks statistic column {.val {value}}."
        )
    }
    phase <- daily__check_phase(data[["annual_phase"]])
    values <- as.numeric(data[[value]])
    target_day <- daily__target_day(phase, target_year_days)
    years_vec <- climate_agg__resolve_years(data)
    if (is.null(years_vec)) {
        years_vec <- rep.int(NA_integer_, length(values))
    }
    working <- data.table::data.table(
        target_day = as.integer(target_day),
        value = values,
        year = years_vec
    )
    statistics <- working[,
        {
            valid <- is.finite(.SD[["value"]])
            count <- sum(valid)
            list(
                mean = if (count) {
                    if (use_default) {
                        mean(.SD[["value"]][valid])
                    } else {
                        climate_agg__apply_vector(
                            .SD[["value"]][valid],
                            years = .SD[["year"]][valid],
                            spec = agg_spec
                        )
                    }
                } else {
                    NA_real_
                },
                standard_deviation = if (count >= 2L) {
                    stats::sd(.SD[["value"]][valid])
                } else {
                    NA_real_
                },
                n = count
            )
        },
        by = "target_day",
        .SDcols = c("value", "year")
    ]
    grid <- data.table::data.table(
        target_day = seq_len(target_year_days),
        annual_phase = daily__phase_grid(target_year_days)
    )
    out <- collapse::join(
        grid,
        statistics,
        on = "target_day",
        how = "left",
        multiple = FALSE,
        sort = FALSE,
        verbose = 0L
    )
    out[]
}
# }}}

# Calculate every unsmoothed, calendar-aligned thermodynamic statistic consumed
# by the Sobie-Curry signal equations.
# sobie__daily_statistics_set {{{
sobie__daily_statistics_set <- function(data, climate_aggregate = NULL) {
    agg_spec <- climate_agg__normalize(climate_aggregate)
    variables <- c(
        "dry_mean",
        "dry_minimum",
        "dry_maximum",
        "specific_humidity",
        "dew_point",
        "relative_humidity",
        "pressure"
    )
    out <- stats::setNames(
        lapply(variables, function(variable) {
            sobie__daily_statistics(
                data,
                value = variable,
                climate_aggregate = agg_spec
            )
        }),
        variables
    )
    if (!climate_agg__is_default_mean(agg_spec)) {
        repaired <- climate_agg__repair_temp_order(
            out$dry_mean[["mean"]],
            out$dry_minimum[["mean"]],
            out$dry_maximum[["mean"]]
        )
        if (repaired$n_repaired > 0L) {
            cli::cli_warn(
                sprintf(
                    "Non-linear climate aggregation (%s) inverted dry_minimum <= dry_mean <= dry_maximum on %d Sobie-Curry day(s); clamped inverted extrema to dry_mean.",
                    agg_spec@id,
                    repaired$n_repaired
                ),
                class = "epwshiftr_climate_aggregate_temp_order_repaired"
            )
            data.table::set(
                out$dry_minimum,
                j = "mean",
                value = repaired$tasmin
            )
            data.table::set(
                out$dry_maximum,
                j = "mean",
                value = repaired$tasmax
            )
        }
    }
    out
}
# }}}

# Precompute the 21 target-day indices belonging to every circular smoothing
# window so the signal kernel receives alignment, not calendar semantics.
# sobie__smoothing_windows {{{
sobie__smoothing_windows <- function(
    window_days,
    target_year_days = 365L
) {
    phase <- daily__phase_grid(target_year_days)
    spec <- daily__window_spec(window_days, target_year_days)
    lapply(phase, function(center) {
        which(
            daily__phase_distance(phase, center) <=
                spec$half_width + 8 * .Machine$double.eps
        )
    })
}
# }}}

# Apply pre-aligned circular moving averages to one raw factor vector and fail
# explicitly if a target window contains no estimable daily factor.
# sobie__smooth_factor {{{
sobie__smooth_factor <- function(value, windows, name) {
    checkmate::assert_numeric(value, any.missing = TRUE)
    checkmate::assert_list(windows, min.len = 1L)
    checkmate::assert_string(name, min.chars = 1L)
    out <- vapply(
        windows,
        function(index) {
            values <- value[index]
            values <- values[is.finite(values)]
            if (!length(values)) {
                return(NA_real_)
            }
            mean(values)
        },
        numeric(1L)
    )
    if (any(!is.finite(out))) {
        cli::cli_abort(
            "Sobie-Curry factor {.val {name}} cannot be estimated for every 21-day window."
        )
    }
    out
}
# }}}

# Reduce raw zero-denominator states over each circular smoothing window while
# keeping a fallback visible whenever any contributing daily factor used it.
# sobie__smooth_status {{{
sobie__smooth_status <- function(status, windows) {
    vapply(
        windows,
        function(index) {
            values <- collapse::na_rm(status[index])
            values <- values[collapse::whichv(
                values,
                "missing_alignment",
                invert = TRUE
            )]
            if (!length(values)) {
                return("missing_alignment")
            }
            inherited <- values[grepl("^inherited_", values)]
            if (length(inherited)) {
                return(inherited[[1L]])
            }
            if (all(grepl("^identity_", values))) {
                return(values[[1L]])
            }
            "ok"
        },
        character(1L)
    )
}
# }}}

# Form a multiplicative ratio with an explicit identity fallback when the
# historical denominator is zero and the published equation is undefined.
# sobie__ratio {{{
sobie__ratio <- function(future, historical, tolerance) {
    future <- as.numeric(future)
    historical <- as.numeric(historical)
    ratio <- rep.int(NA_real_, length(historical))
    status <- rep.int("missing_alignment", length(historical))
    finite <- is.finite(future) & is.finite(historical)
    regular <- finite & abs(historical) > tolerance
    ratio[regular] <- future[regular] / historical[regular]
    both_zero <- finite & !regular & abs(future) <= tolerance
    ratio[both_zero] <- 1
    status[both_zero] <- "identity_zero_historical"
    inherited <- finite & !regular & !both_zero
    ratio[inherited] <- 1
    status[inherited] <- "inherited_zero_historical"
    status[regular] <- "ok"
    list(value = ratio, status = status)
}
# }}}

# Apply the published daily mean, DTR, humidity, pressure, and dew-point signal
# definitions after both climate periods share one 365-day phase grid.
# sobie__signal_factors {{{
sobie__signal_factors <- function(
    future,
    historical,
    windows,
    tolerance
) {
    metrics <- names(future)
    if (!identical(metrics, names(historical))) {
        cli::cli_abort(
            "Sobie-Curry future and historical climatologies are not aligned."
        )
    }
    target_day <- future$dry_mean[["target_day"]]
    annual_phase <- future$dry_mean[["annual_phase"]]
    aligned <- vapply(
        metrics,
        function(metric) {
            identical(future[[metric]][["target_day"]], target_day) &&
                identical(historical[[metric]][["target_day"]], target_day)
        },
        logical(1L)
    )
    if (!all(aligned)) {
        cli::cli_abort(
            "Sobie-Curry climatology statistics do not share one target grid."
        )
    }

    raw_humidity_ratio <- sobie__ratio(
        future$relative_humidity[["mean"]],
        historical$relative_humidity[["mean"]],
        tolerance
    )
    raw_dew_sd_ratio <- sobie__ratio(
        future$dew_point[["standard_deviation"]],
        historical$dew_point[["standard_deviation"]],
        tolerance
    )

    # Equation (3) uses the future-minus-historical DTR change. The hourly
    # denominator remains EPW-day-specific and is therefore applied later.
    future_dtr <- future$dry_maximum[["mean"]] -
        future$dry_minimum[["mean"]]
    historical_dtr <- historical$dry_maximum[["mean"]] -
        historical$dry_minimum[["mean"]]

    raw_temperature_mean_delta <- future$dry_mean[["mean"]] -
        historical$dry_mean[["mean"]]
    raw_temperature_dtr_delta <- future_dtr - historical_dtr
    raw_dew_point_mean_delta <- future$dew_point[["mean"]] -
        historical$dew_point[["mean"]]
    raw_specific_humidity_delta <- future$specific_humidity[["mean"]] -
        historical$specific_humidity[["mean"]]
    raw_pressure_delta <- future$pressure[["mean"]] -
        historical$pressure[["mean"]]

    # The paper calculates daily factors first and then smooths those factors;
    # applying the window to source variables first would change the nonlinear
    # humidity and standard-deviation ratios.
    data.table::data.table(
        target_day = target_day,
        annual_phase = annual_phase,
        temperature_mean_delta = sobie__smooth_factor(
            raw_temperature_mean_delta,
            windows,
            "temperature_mean_delta"
        ),
        temperature_dtr_delta = sobie__smooth_factor(
            raw_temperature_dtr_delta,
            windows,
            "temperature_dtr_delta"
        ),
        dew_point_mean_delta = sobie__smooth_factor(
            raw_dew_point_mean_delta,
            windows,
            "dew_point_mean_delta"
        ),
        # Equations (5)-(6) are interpreted as a relative *change* in standard
        # deviation. Subtracting one makes zero climate change an identity
        # transform and matches the paper's past-future difference wording.
        dew_point_sd_relative_change = sobie__smooth_factor(
            raw_dew_sd_ratio$value - 1,
            windows,
            "dew_point_sd_relative_change"
        ),
        dew_point_sd_status = sobie__smooth_status(
            raw_dew_sd_ratio$status,
            windows
        ),
        relative_humidity_ratio = sobie__smooth_factor(
            raw_humidity_ratio$value,
            windows,
            "relative_humidity_ratio"
        ),
        relative_humidity_status = sobie__smooth_status(
            raw_humidity_ratio$status,
            windows
        ),
        # Harmonized execution uses the same additive HUSS state-change
        # convention as epwshiftr's shared humidity closure.
        specific_humidity_delta = sobie__smooth_factor(
            raw_specific_humidity_delta,
            windows,
            "specific_humidity_delta"
        ),
        pressure_delta = sobie__smooth_factor(
            raw_pressure_delta,
            windows,
            "pressure_delta"
        ),
        n_future = vapply(
            windows,
            function(index) {
                sum(future$dry_mean[["n"]][index], na.rm = TRUE)
            },
            integer(1L)
        ),
        n_historical = vapply(
            windows,
            function(index) {
                sum(historical$dry_mean[["n"]][index], na.rm = TRUE)
            },
            integer(1L)
        )
    )
}
# }}}

# Resolve an EPW daily-range denominator with a traceable identity fallback for
# a flat baseline day, where the published temperature equation is undefined.
# sobie__temperature_alpha {{{
sobie__temperature_alpha <- function(dtr_delta, baseline_dtr, tolerance) {
    dtr_delta <- as.numeric(dtr_delta)
    baseline_dtr <- as.numeric(baseline_dtr)
    alpha <- numeric(length(baseline_dtr))
    status <- rep.int("ok", length(baseline_dtr))
    regular <- baseline_dtr > tolerance
    alpha[regular] <- dtr_delta[regular] / baseline_dtr[regular]
    unchanged <- !regular & abs(dtr_delta) <= tolerance
    status[unchanged] <- "identity_flat_baseline"
    status[!regular & !unchanged] <- "inherited_flat_baseline"
    list(value = alpha, status = status)
}
# }}}

# Apply equations (1)-(6) independently to each preserved EPW day. Temperature
# and dew-point anomaly changes are centered on their own baseline daily means.
# sobie__hourly_reconstruct {{{
sobie__hourly_reconstruct <- function(data) {
    baseline <- data$baseline
    factors <- data.table::copy(data$factors)
    tolerance <- data$options$tolerance
    template <- data.table::copy(baseline$template)
    weather <- data.table::copy(baseline$weather)
    data.table::set(template, j = ".sobie_row", value = seq_len(nrow(template)))
    data.table::set(
        template,
        j = "dew_point_temperature",
        value = as.numeric(weather[["dew_point_temperature"]])
    )
    data.table::set(
        template,
        j = "relative_humidity",
        value = as.numeric(weather[["relative_humidity"]])
    )
    data.table::set(
        template,
        j = "atmospheric_pressure",
        value = as.numeric(weather[["atmospheric_pressure"]])
    )

    baseline_days <- template[,
        .(
            baseline_temperature_mean = mean(
                .SD[["dry_bulb_temperature"]]
            ),
            baseline_temperature_minimum = min(
                .SD[["dry_bulb_temperature"]]
            ),
            baseline_temperature_maximum = max(
                .SD[["dry_bulb_temperature"]]
            ),
            baseline_dew_point_mean = mean(
                .SD[["dew_point_temperature"]]
            )
        ),
        by = "target_day"
    ]
    data.table::set(
        baseline_days,
        j = "baseline_temperature_dtr",
        value = baseline_days[["baseline_temperature_maximum"]] -
            baseline_days[["baseline_temperature_minimum"]]
    )
    factors <- collapse::join(
        factors,
        baseline_days,
        on = "target_day",
        how = "left",
        multiple = FALSE,
        sort = FALSE,
        verbose = 0L
    )
    temperature_alpha <- sobie__temperature_alpha(
        factors[["temperature_dtr_delta"]],
        factors[["baseline_temperature_dtr"]],
        tolerance
    )
    data.table::set(
        factors,
        j = "temperature_anomaly_relative_change",
        value = temperature_alpha$value
    )
    data.table::set(
        factors,
        j = "temperature_dtr_status",
        value = temperature_alpha$status
    )

    hourly <- collapse::join(
        template,
        factors,
        on = "target_day",
        how = "left",
        multiple = FALSE,
        sort = FALSE,
        verbose = 0L
    )

    # Equations (3)-(4): add the daily-mean change, then change each anomaly by
    # the projected DTR change divided by the observed EPW daily range.
    temperature_projected <- hourly[["dry_bulb_temperature"]] +
        hourly[["temperature_mean_delta"]] +
        hourly[["temperature_anomaly_relative_change"]] *
            (hourly[["dry_bulb_temperature"]] -
                hourly[["baseline_temperature_mean"]])

    # Equations (5)-(6): the implemented alpha is sigma_f / sigma_o - 1 so an
    # unchanged modeled standard deviation leaves the EPW anomalies unchanged.
    dew_point_projected <- hourly[["dew_point_temperature"]] +
        hourly[["dew_point_mean_delta"]] +
        hourly[["dew_point_sd_relative_change"]] *
            (hourly[["dew_point_temperature"]] -
                hourly[["baseline_dew_point_mean"]])
    relative_humidity_projected <- hourly[["relative_humidity"]] *
        hourly[["relative_humidity_ratio"]]
    pressure_projected <- hourly[["atmospheric_pressure"]] +
        hourly[["pressure_delta"]]

    data.table::set(
        hourly,
        j = "temperature_projected",
        value = temperature_projected
    )
    data.table::set(
        hourly,
        j = "dew_point_projected",
        value = dew_point_projected
    )
    data.table::set(
        hourly,
        j = "relative_humidity_projected",
        value = relative_humidity_projected
    )
    data.table::set(
        hourly,
        j = "pressure_projected",
        value = pressure_projected
    )

    achieved <- hourly[,
        .(
            projected_temperature_mean = mean(
                .SD[["temperature_projected"]]
            ),
            projected_temperature_minimum = min(
                .SD[["temperature_projected"]]
            ),
            projected_temperature_maximum = max(
                .SD[["temperature_projected"]]
            ),
            projected_dew_point_mean = mean(
                .SD[["dew_point_projected"]]
            )
        ),
        by = "target_day"
    ]
    factors <- collapse::join(
        factors,
        achieved,
        on = "target_day",
        how = "left",
        multiple = FALSE,
        sort = FALSE,
        verbose = 0L
    )
    data.table::set(
        factors,
        j = "temperature_mean_closure_error",
        value = factors[["projected_temperature_mean"]] -
            (factors[["baseline_temperature_mean"]] +
                factors[["temperature_mean_delta"]])
    )
    data.table::set(
        factors,
        j = "temperature_dtr_closure_error",
        value = (factors[["projected_temperature_maximum"]] -
            factors[["projected_temperature_minimum"]]) -
            (factors[["baseline_temperature_dtr"]] +
                factors[["temperature_dtr_delta"]])
    )
    data.table::set(
        factors,
        j = "dew_point_mean_closure_error",
        value = factors[["projected_dew_point_mean"]] -
            (factors[["baseline_dew_point_mean"]] +
                factors[["dew_point_mean_delta"]])
    )
    data.table::setorderv(factors, "target_day")

    list(
        baseline = baseline,
        hourly = hourly,
        factors = factors,
        options = data$options,
        input_provenance = data$input_provenance
    )
}
# }}}

# Calculate the Sobie-Curry target HUSS independently of its physical closure
# so the published climate signal remains owned by the method adapter.
# sobie__specific_humidity_target {{{
sobie__specific_humidity_target <- function(hourly) {
    temperature <- as.numeric(hourly[["temperature_projected"]])
    pressure <- as.numeric(hourly[["pressure_projected"]])
    baseline_temperature <- as.numeric(hourly[["dry_bulb_temperature"]])
    baseline_humidity <- as.numeric(hourly[["relative_humidity"]])
    baseline_pressure <- as.numeric(hourly[["atmospheric_pressure"]])
    delta <- as.numeric(hourly[["specific_humidity_delta"]])
    valid <- is.finite(temperature) &
        is.finite(pressure) &
        pressure > 0 &
        is.finite(baseline_temperature) &
        is.finite(baseline_humidity) &
        baseline_humidity >= 0 &
        baseline_humidity <= 100 &
        is.finite(baseline_pressure) &
        baseline_pressure > 0 &
        is.finite(delta)
    if (!all(valid)) {
        cli::cli_abort(
            paste(
                "Sobie-Curry harmonized humidity closure requires finite",
                "temperature, pressure, humidity, and HUSS-delta values."
            )
        )
    }

    baseline_huss <- epwphys__huss_from_rh_si(
        baseline_temperature,
        baseline_humidity,
        baseline_pressure
    )
    list(
        baseline_specific_humidity = baseline_huss,
        target_specific_humidity = baseline_huss + delta
    )
}
# }}}

# Select the paper-faithful independent thermodynamic transforms or the
# harmonized HUSS-state closure without changing the preceding Sobie-Curry
# climate signal, sequence, or hourly temperature stages.
# sobie__physics_apply {{{
sobie__physics_apply <- function(data, context) {
    baseline <- data$baseline
    hourly <- data$hourly
    factors <- data$factors
    policy <- context$recipe$policy
    checkmate::assert_choice(
        policy,
        c("paper_faithful", "harmonized")
    )
    fields <- list(
        dry_bulb_temperature = hourly[["temperature_projected"]],
        atmospheric_pressure = hourly[["pressure_projected"]]
    )
    humidity <- NULL
    if (identical(policy, "paper_faithful")) {
        fields$dew_point_temperature <- hourly[["dew_point_projected"]]
        fields$relative_humidity <- hourly[["relative_humidity_projected"]]
        humidity_request <- list()
    } else {
        target <- sobie__specific_humidity_target(hourly)
        humidity_request <- list(
            target_specific_humidity = target$target_specific_humidity
        )
    }
    # Both policy variants use the common executor; the faithful policy overlays
    # independent published fields and the harmonized policy closes target HUSS.
    physical <- epwphys__apply(
        EpwPhysicalRequest(
            template = baseline$weather,
            fields = fields,
            humidity = humidity_request,
            provenance = list(adapter = "sobie_curry")
        ),
        epwphys__recipe_policy(context$recipe)
    )
    weather <- data.table::copy(physical@weather)
    if (identical(policy, "harmonized")) {
        humidity <- physical@state$humidity
        humidity$baseline_specific_humidity <-
            target$baseline_specific_humidity
        humidity$target_specific_humidity <-
            target$target_specific_humidity
    }

    diagnostic_values <- list(
        sobie_curry_target_day = hourly[["target_day"]],
        sobie_curry_annual_phase = hourly[["annual_phase"]],
        sobie_curry_temperature_mean_delta = hourly[["temperature_mean_delta"]],
        sobie_curry_temperature_dtr_delta = hourly[["temperature_dtr_delta"]],
        sobie_curry_temperature_anomaly_relative_change = hourly[[
            "temperature_anomaly_relative_change"
        ]],
        sobie_curry_temperature_dtr_status = hourly[["temperature_dtr_status"]],
        sobie_curry_dew_point_mean_delta = hourly[["dew_point_mean_delta"]],
        sobie_curry_dew_point_sd_relative_change = hourly[[
            "dew_point_sd_relative_change"
        ]],
        sobie_curry_dew_point_sd_status = hourly[["dew_point_sd_status"]],
        sobie_curry_relative_humidity_ratio = hourly[[
            "relative_humidity_ratio"
        ]],
        sobie_curry_relative_humidity_status = hourly[[
            "relative_humidity_status"
        ]],
        sobie_curry_pressure_delta = hourly[["pressure_delta"]]
    )
    if (identical(policy, "harmonized")) {
        diagnostic_values <- c(
            diagnostic_values,
            list(
                sobie_curry_specific_humidity_delta = hourly[[
                    "specific_humidity_delta"
                ]],
                sobie_curry_baseline_specific_humidity = humidity$baseline_specific_humidity,
                sobie_curry_target_specific_humidity = humidity$target_specific_humidity,
                sobie_curry_specific_humidity = humidity$specific_humidity,
                sobie_curry_saturation_specific_humidity = humidity$saturation_specific_humidity,
                sobie_curry_humidity_closure_status = humidity$status
            )
        )
    }
    data.table::set(
        weather,
        j = names(diagnostic_values),
        value = diagnostic_values
    )

    diagnostics <- list()
    fallback <- factors[["temperature_dtr_status"]] == "inherited_flat_baseline"
    if (any(fallback)) {
        diagnostics[[length(diagnostics) + 1L]] <- morpher__diagnostic(
            stage = "runtime",
            severity = "warning",
            code = "sobie_curry_flat_temperature_day",
            message = sprintf(
                "Temperature DTR change was inherited for %d flat EPW day(s).",
                sum(fallback)
            ),
            variable_id = "tasmin,tasmax",
            epw_field = "dry_bulb_temperature",
            action = "Inspect sobie_curry_temperature_dtr_status."
        )
    }
    if (identical(policy, "paper_faithful")) {
        dew_fallback <- factors[["dew_point_sd_status"]] ==
            "inherited_zero_historical"
        if (any(dew_fallback)) {
            dew_vars <- if (
                identical(data$input_provenance$humidity_source, "hurs")
            ) {
                "tas,hurs"
            } else {
                "tas,huss,ps"
            }
            diagnostics[[length(diagnostics) + 1L]] <- morpher__diagnostic(
                stage = "runtime",
                severity = "warning",
                code = "sobie_curry_zero_historical_dew_sd",
                message = sprintf(
                    "Dew-point anomaly change was inherited for %d target day(s) with zero historical variability.",
                    sum(dew_fallback)
                ),
                variable_id = dew_vars,
                epw_field = "dew_point_temperature",
                action = "Inspect sobie_curry_dew_point_sd_status."
            )
        }

        # The shared executor owns the row-level thermodynamic checks. Sobie-
        # Curry keeps its paper-specific warning while consuming their union.
        invalid <- sum(
            physical@state$inconsistency$thermodynamic
        )
        if (invalid > 0L) {
            diagnostics[[length(diagnostics) + 1L]] <- morpher__diagnostic(
                stage = "runtime",
                severity = "warning",
                code = "sobie_curry_independent_state_not_closed",
                message = sprintf(
                    "Published independent transforms produced %d hourly row(s) outside shared thermodynamic closure.",
                    invalid
                ),
                epw_field = paste(
                    "dry_bulb_temperature,dew_point_temperature,",
                    "relative_humidity,atmospheric_pressure",
                    sep = ""
                ),
                action = paste(
                    "Treat this result as paper-faithful output;",
                    "a harmonized closure policy is not applied."
                )
            )
        }
    } else {
        clipped <- physical@corrections$specific_humidity_clipped
        if (clipped > 0L) {
            huss_var_id <- if (
                identical(
                    data$input_provenance$specific_humidity_source,
                    "derived_from_hurs_ps"
                )
            ) {
                "tas,hurs,ps"
            } else if (
                identical(
                    data$input_provenance$specific_humidity_source,
                    "derived_from_hurs_station_pressure"
                )
            ) {
                "tas,hurs,psl"
            } else {
                "huss"
            }
            diagnostics[[length(diagnostics) + 1L]] <- morpher__diagnostic(
                stage = "runtime",
                severity = "warning",
                code = "sobie_curry_humidity_clipped",
                message = sprintf(
                    "Harmonized HUSS closure clipped %d hourly target(s) to a physical bound.",
                    clipped
                ),
                variable_id = huss_var_id,
                epw_field = "dew_point_temperature,relative_humidity",
                action = "Inspect sobie_curry_humidity_closure_status."
            )
        }
    }

    settings <- list(
        window_days = data$options$window_days,
        dew_point_sd_factor = "sigma_future / sigma_historical - 1",
        physical_policy = if (identical(policy, "paper_faithful")) {
            "independent_paper_transforms"
        } else {
            "specific_humidity_delta_closure"
        },
        humidity_source = data$input_provenance$humidity_source,
        pressure_source = data$input_provenance$pressure_source,
        specific_humidity_source = data$input_provenance$specific_humidity_source
    )
    if (identical(policy, "harmonized")) {
        settings$humidity_signal <-
            "smoothed future - historical daily specific humidity"
    }

    list(
        epw = baseline$epw,
        weather = weather,
        factors = factors,
        diagnostics = morpher__bind_diagnostics(diagnostics),
        settings = settings
    )
}
# }}}

# Ensure both historical and future daily climate tables carry symmetric
# specific-humidity series when native `hurs` is paired with `ps` or `psl`.
# When neither `huss` nor `ps` is available, center daily effective pressure on
# the baseline EPW's station atmospheric pressure shifted by daily sea-level
# pressure anomalies so high-elevation stations avoid sea-level moisture bias.
# sobie__populate_specific_humidity {{{
sobie__populate_specific_humidity <- function(
    future_clim,
    historical_clim,
    baseline,
    input_spec
) {
    if (identical(input_spec$humidity_source, "huss")) {
        return(list(
            future = future_clim,
            historical = historical_clim,
            specific_humidity_source = "huss"
        ))
    }
    direct_ok <- isTRUE(attr(future_clim, "sobie_has_direct_huss")) &&
        isTRUE(attr(historical_clim, "sobie_has_direct_huss"))
    if (direct_ok) {
        return(list(
            future = future_clim,
            historical = historical_clim,
            specific_humidity_source = "huss"
        ))
    }

    future_out <- data.table::copy(future_clim)
    hist_out <- data.table::copy(historical_clim)
    if (identical(input_spec$pressure_source, "ps")) {
        data.table::set(
            future_out,
            j = "specific_humidity",
            value = epwphys__huss_from_rh_si(
                future_out[["dry_temperature"]],
                future_out[["relative_humidity"]],
                future_out[["pressure"]]
            )
        )
        data.table::set(
            hist_out,
            j = "specific_humidity",
            value = epwphys__huss_from_rh_si(
                hist_out[["dry_temperature"]],
                hist_out[["relative_humidity"]],
                hist_out[["pressure"]]
            )
        )
        return(list(
            future = future_out,
            historical = hist_out,
            specific_humidity_source = "derived_from_hurs_ps"
        ))
    }

    base_p <- as.numeric(baseline$weather[["atmospheric_pressure"]])
    base_p_valid <- base_p[is.finite(base_p) & base_p > 0]
    if (!length(base_p_valid)) {
        cli::cli_abort(
            "Baseline EPW must provide positive atmospheric pressure to derive specific humidity from daily `hurs` and `psl`."
        )
    }
    station_p_mean <- mean(base_p_valid)
    hist_psl_mean <- mean(hist_out[["pressure"]])
    hist_eff_p <- station_p_mean + (hist_out[["pressure"]] - hist_psl_mean)
    fut_eff_p <- station_p_mean + (future_out[["pressure"]] - hist_psl_mean)
    if (
        any(!is.finite(hist_eff_p) | hist_eff_p <= 0) ||
            any(!is.finite(fut_eff_p) | fut_eff_p <= 0)
    ) {
        cli::cli_abort(
            "Effective station pressure derived from baseline EPW pressure and daily `psl` anomalies must remain positive."
        )
    }
    data.table::set(
        hist_out,
        j = "specific_humidity",
        value = epwphys__huss_from_rh_si(
            hist_out[["dry_temperature"]],
            hist_out[["relative_humidity"]],
            hist_eff_p
        )
    )
    data.table::set(
        future_out,
        j = "specific_humidity",
        value = epwphys__huss_from_rh_si(
            future_out[["dry_temperature"]],
            future_out[["relative_humidity"]],
            fut_eff_p
        )
    )
    list(
        future = future_out,
        historical = hist_out,
        specific_humidity_source = "derived_from_hurs_station_pressure"
    )
}
# }}}

# Execute the Sobie-Curry daily thermodynamic workflow directly on a canonical
# morphing context and return a standard epw_morph_result.
# sobie__run {{{
sobie__run <- function(context, backend = NULL) {
    morpher__validate_context(context)
    options <- sobie__backend_options(context$recipe$options)
    inputs <- context$inputs
    baseline <- temperature__epw_template(
        weather__get_input(inputs, "weather_template")@source
    )
    future_source <- weather__get_input(inputs, "model_future")@source
    historical_source <- weather__get_input(inputs, "model_historical")@source
    input_spec <- sobie__resolve_inputs(future_source, historical_source)

    future_clim_raw <- sobie__climate(
        future_source,
        "future climate",
        input_spec = input_spec
    )
    historical_clim_raw <- sobie__climate(
        historical_source,
        "historical climate",
        input_spec = input_spec
    )
    hydrated <- sobie__populate_specific_humidity(
        future_clim = future_clim_raw,
        historical_clim = historical_clim_raw,
        baseline = baseline,
        input_spec = input_spec
    )
    future_clim <- hydrated$future
    historical_clim <- hydrated$historical
    input_provenance <- list(
        humidity_source = input_spec$humidity_source,
        pressure_source = input_spec$pressure_source,
        specific_humidity_source = hydrated$specific_humidity_source
    )

    future <- sobie__daily_statistics_set(
        future_clim,
        climate_aggregate = climate_agg__for_role(
            options$climate_aggregate,
            role = "model_future",
            available_years = climate_agg__resolve_years(future_clim)
        )
    )
    historical <- sobie__daily_statistics_set(
        historical_clim,
        climate_aggregate = climate_agg__for_role(
            options$climate_aggregate,
            role = "model_historical",
            available_years = climate_agg__resolve_years(historical_clim)
        )
    )
    factors <- sobie__signal_factors(
        future,
        historical,
        sobie__smoothing_windows(options$window_days),
        options$tolerance
    )
    hourly <- sobie__hourly_reconstruct(
        list(
            baseline = baseline,
            factors = factors,
            options = options,
            input_provenance = input_provenance
        )
    )
    closed <- sobie__physics_apply(hourly, context = context)
    epw_morph_result(
        context,
        epw = closed$epw,
        data = closed$weather,
        parts = list(
            factors = closed$factors,
            settings = closed$settings
        ),
        diagnostics = closed$diagnostics,
        factors = closed$factors
    )
}
# }}}

# vim: fdm=marker :
