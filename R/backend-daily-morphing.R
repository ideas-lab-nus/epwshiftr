#' @include weather-temperature.R component-temperature-epw.R epw-physics.R
NULL

# Full-Variable Daily Morphing Engine
#
# Extends `daily_transform("epwshiftr", reconstruction = c("power", "btws"))`
# with full-variable EPW morphing (`variables = "all"`, default) alongside the
# lightweight temperature-only mode (`variables = "temperature"`).
#
# All daily variables are mapped onto the calendar-neutral 365-day annual phase
# grid using circular moving windows (`window_days`) and configurable
# `climate_aggregate()` strategies, then applied with full ASHRAE thermodynamic
# and radiative closure (specific/relative humidity, atmospheric pressure,
# horizontal sky infrared radiation, solar GHI/DHI/DNI + Perez illuminance,
# wind speed, total/opaque sky cover, and liquid precipitation).

EPW_MORPH_DAILY_FULL_ONLY_OPTIONS <- c(
    "humidity_source",
    "diffuse_model",
    "illuminance_model",
    "precipitation"
)

EPW_MORPH_DAILY_FULL_OPTION_CHOICES <- list(
    variables = c("all", "temperature"),
    humidity_source = c("auto", "huss", "hurs"),
    diffuse_model = c("rbl_2010", "preserve_fraction"),
    illuminance_model = c("perez_1990", "preserve"),
    precipitation = c("required", "off")
)

EPW_MORPH_DAILY_FULL_OPTIONS <- c(
    list(
        variables = "all",
        window_days = 31L,
        humidity_source = "auto",
        diffuse_model = "rbl_2010",
        illuminance_model = "perez_1990",
        precipitation = "required"
    ),
    EPW_MORPH_TEMPERATURE_OPTIONS
)

EPW_MORPH_DAILY_FULL_TARGET_UNITS <- c(
    tas = "degC",
    tasmin = "degC",
    tasmax = "degC",
    huss = "kg/kg",
    hurs = "%",
    psl = "Pa",
    ps = "Pa",
    rlds = "W/m2",
    rsds = "W/m2",
    sfcWind = "m/s",
    clt = "%",
    pr = "mm"
)

# Physically grounded zero-reference denominator floors for daily multiplicative
# variables, decoupled from temperature root-finder tolerance so polar twilight
# and arid-climate CMIP6 numerical drizzle never produce extreme scale factors.
EPW_MORPH_DAILY_REF_FLOORS <- c(
    rlds = 1.0,
    rsds = 1.0,
    sfcWind = 0.05,
    pr = 0.01
)

# Full-variable daily morphing rule table for POWER reconstruction (tasmin and
# tasmax remain optional, activating constrained DTR projection when paired).
EPW_MORPH_DAILY_FULL_RULES <- data.table::data.table(
    step = c(
        "tdb",
        "rh",
        "p",
        "hor_ir",
        "glob_rad",
        "wind",
        "total_cover",
        "precip",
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
        rep(NA_character_, 5L)
    ),
    optional_variable_id = c(
        "tasmin,tasmax",
        rep(NA_character_, 12L)
    ),
    method = c(
        "constrained",
        "shift",
        "shift",
        "stretch",
        "stretch",
        "stretch",
        "sky_cover",
        "precipitation",
        rep("derived", 5L)
    ),
    required = c(rep(TRUE, 8L), rep(FALSE, 5L)),
    derived = c(rep(FALSE, 8L), rep(TRUE, 5L)),
    method_choices = c(
        list("constrained"),
        as.list(c(
            "shift",
            "shift",
            "stretch",
            "stretch",
            "stretch",
            "sky_cover",
            "precipitation",
            rep("derived", 5L)
        ))
    )
)

# Full-variable daily morphing rule table for BTWS reconstruction (requires
# paired tas, tasmin, and tasmax alongside all non-temperature EPW drivers).
EPW_MORPH_DAILY_FULL_BTWS_RULES <- data.table::copy(EPW_MORPH_DAILY_FULL_RULES)
data.table::set(
    EPW_MORPH_DAILY_FULL_BTWS_RULES,
    i = 1L,
    j = "variable_id",
    value = "tas,tasmin,tasmax"
)
data.table::set(
    EPW_MORPH_DAILY_FULL_BTWS_RULES,
    i = 1L,
    j = "optional_variable_id",
    value = NA_character_
)
data.table::set(
    EPW_MORPH_DAILY_FULL_BTWS_RULES,
    i = 1L,
    j = "method",
    value = "btws"
)
data.table::set(
    EPW_MORPH_DAILY_FULL_BTWS_RULES,
    i = 1L,
    j = "method_choices",
    value = list("btws")
)

# Validate and normalize options for `daily_transform("epwshiftr", ...)`.
# Defaults to full-variable morphing (`variables = "all"`). When callers select
# `variables = "temperature"`, rejects full-variable-only options explicitly so
# settings are never silently ignored.
# daily_morph__options {{{
daily_morph__options <- function(options = NULL) {
    if (is.null(options)) {
        raw <- list()
    } else {
        if (
            !is.list(options) ||
                (length(options) &&
                    (is.null(names(options)) || any(!nzchar(names(options)))))
        ) {
            cli::cli_abort("Daily morphing `options` must be a named list.")
        }
        raw <- unclass(options)
    }

    allowed_all <- collapse::funique(c(
        names(EPW_MORPH_DAILY_FULL_OPTIONS),
        "climate_aggregate"
    ))
    unknown <- setdiff(names(raw), allowed_all)
    if (length(unknown)) {
        cli::cli_abort("Unknown transformation option(s): {.val {unknown}}.")
    }

    variables <- if ("variables" %in% names(raw)) {
        raw[["variables"]]
    } else {
        EPW_MORPH_DAILY_FULL_OPTIONS$variables
    }
    checkmate::assert_string(variables, min.chars = 1L)
    variables <- tolower(variables)
    if (!variables %in% EPW_MORPH_DAILY_FULL_OPTION_CHOICES$variables) {
        cli::cli_abort(
            "Unsupported daily morphing option value {.val {variables}} for {.field variables}. Allowed value(s): {.val {EPW_MORPH_DAILY_FULL_OPTION_CHOICES$variables}}."
        )
    }

    if (identical(variables, "temperature")) {
        bad_full <- intersect(names(raw), EPW_MORPH_DAILY_FULL_ONLY_OPTIONS)
        if (length(bad_full)) {
            cli::cli_abort(c(
                "Option(s) {.val {bad_full}} require `variables = \"all\"`.",
                "i" = "Remove {.val {bad_full}} for temperature-only mode, or use `variables = \"all\"`."
            ))
        }
        temp_raw <- raw[setdiff(names(raw), "variables")]
        validated <- temperature__backend_options(
            if (length(temp_raw)) temp_raw else NULL,
            defaults = EPW_MORPH_DAILY_TEMPERATURE_OPTIONS,
            label = "Daily morphing",
            unknown_label = "daily morphing"
        )
        return(c(list(variables = "temperature"), validated))
    }

    full_raw <- raw[intersect(names(raw), EPW_MORPH_DAILY_FULL_ONLY_OPTIONS)]
    base_raw <- raw[setdiff(
        names(raw),
        c("variables", EPW_MORPH_DAILY_FULL_ONLY_OPTIONS)
    )]
    validated_base <- temperature__backend_options(
        if (length(base_raw)) base_raw else NULL,
        defaults = EPW_MORPH_DAILY_TEMPERATURE_OPTIONS,
        label = "Daily morphing",
        unknown_label = "daily morphing"
    )
    resolved_full <- utils::modifyList(
        EPW_MORPH_DAILY_FULL_OPTIONS[EPW_MORPH_DAILY_FULL_ONLY_OPTIONS],
        full_raw
    )
    for (name in EPW_MORPH_DAILY_FULL_ONLY_OPTIONS) {
        value <- resolved_full[[name]]
        checkmate::assert_string(value, min.chars = 1L)
        value <- tolower(value)
        allowed <- EPW_MORPH_DAILY_FULL_OPTION_CHOICES[[name]]
        if (!value %in% allowed) {
            cli::cli_abort(
                "Unsupported daily morphing option value {.val {value}} for {.field {name}}. Allowed value(s): {.val {allowed}}."
            )
        }
        resolved_full[[name]] <- value
    }

    out <- c(
        list(variables = "all"),
        list(window_days = validated_base$window_days),
        resolved_full,
        validated_base[setdiff(names(validated_base), "window_days")]
    )
    out
}
# }}}

# Normalize extracted daily CMIP6 variables into canonical SI/EPW units for
# full-variable daily morphing. Daily precipitation rates are converted to
# daily water-equivalent depth (mm) using an 86,400-second day step.
# daily_morph__normalize_climate {{{
daily_morph__normalize_climate <- function(data, name) {
    weather__normalize_climate_units(
        data,
        name = name,
        expected_frequency = "day",
        target_units = EPW_MORPH_DAILY_FULL_TARGET_UNITS,
        required_cols = c(
            "variable_id",
            "annual_phase",
            "value",
            "units",
            "frequency"
        ),
        step_seconds = c(pr = 86400, rlds = 86400, rsds = 86400)
    )
}
# }}}

# Resolve the concrete humidity (`huss` vs `hurs`), pressure (`psl` vs `ps`),
# and precipitation inputs present in both future and historical daily series.
# daily_morph__resolve_sources {{{
daily_morph__resolve_sources <- function(future, historical, options) {
    fut_vars <- collapse::funique(as.character(future[["variable_id"]]))
    hist_vars <- collapse::funique(as.character(historical[["variable_id"]]))
    both_vars <- intersect(fut_vars, hist_vars)

    if (!"tas" %in% both_vars) {
        cli::cli_abort(
            "Full-variable daily morphing requires daily {.val tas} in both future and historical climate data."
        )
    }

    hum_opt <- options$humidity_source
    has_huss <- "huss" %in% both_vars
    has_hurs <- "hurs" %in% both_vars
    humidity_source <- if (identical(hum_opt, "huss")) {
        if (!has_huss) {
            cli::cli_abort(
                "Option `humidity_source = \"huss\"` requires daily {.val huss} in both future and historical climate data."
            )
        }
        "huss"
    } else if (identical(hum_opt, "hurs")) {
        if (!has_hurs) {
            cli::cli_abort(
                "Option `humidity_source = \"hurs\"` requires daily {.val hurs} in both future and historical climate data."
            )
        }
        "hurs"
    } else if (has_huss) {
        "huss"
    } else if (has_hurs) {
        "hurs"
    } else {
        cli::cli_abort(
            "Full-variable daily morphing requires either daily {.val huss} or {.val hurs} in both future and historical climate data."
        )
    }

    pressure_var <- if ("psl" %in% both_vars) {
        "psl"
    } else if ("ps" %in% both_vars) {
        "ps"
    } else {
        cli::cli_abort(
            "Full-variable daily morphing requires daily {.val psl} or {.val ps} in both future and historical climate data."
        )
    }

    required_non_temp <- c("rlds", "rsds", "sfcWind", "clt")
    if (identical(options$precipitation, "required")) {
        required_non_temp <- c(required_non_temp, "pr")
    }
    missing_fut <- setdiff(required_non_temp, fut_vars)
    if (length(missing_fut)) {
        cli::cli_abort(
            "Future daily climate data are missing required variable(s): {.val {missing_fut}}."
        )
    }
    missing_hist <- setdiff(required_non_temp, hist_vars)
    if (length(missing_hist)) {
        cli::cli_abort(
            "Historical daily climate data are missing required variable(s): {.val {missing_hist}}."
        )
    }

    list(
        humidity_source = humidity_source,
        humidity_var = humidity_source,
        pressure_var = pressure_var,
        precipitation = options$precipitation,
        active_variables = c(
            humidity_source,
            pressure_var,
            required_non_temp
        )
    )
}
# }}}

# Normalize weather template and daily CMIP6 inputs for full-variable daily
# morphing while verifying all required variables exist in both roles.
# daily_morph__preprocess_inputs {{{
daily_morph__preprocess_inputs <- function(inputs, options) {
    if (!S7::S7_inherits(inputs, WeatherInputs)) {
        cli::cli_abort("{.arg inputs} must be a WeatherInputs object.")
    }
    future <- weather__get_input(inputs, "model_future")
    historical <- weather__get_input(inputs, "model_historical")
    template <- weather__get_input(inputs, "weather_template")

    future_norm <- daily_morph__normalize_climate(
        future@source,
        "future climate"
    )
    historical_norm <- daily_morph__normalize_climate(
        historical@source,
        "historical climate"
    )
    resolved_sources <- daily_morph__resolve_sources(
        future_norm,
        historical_norm,
        options
    )

    list(
        baseline = temperature__epw_template(template@source),
        future = future_norm,
        historical = historical_norm,
        options = options,
        resolved_sources = resolved_sources
    )
}
# }}}

# Estimate 365-day calendar-neutral circular climatologies for all active
# non-temperature variables using the same circular window and climate
# aggregation specification as the temperature signal.
# daily_morph__climatology {{{
daily_morph__climatology <- function(
    data,
    variables,
    window_days,
    target_year_days = 365L,
    climate_aggregate = NULL
) {
    keep_idx <- data[["variable_id"]] %iin% variables
    extra_cols <- intersect(c("cf_year", "year", "time"), names(data))
    sub <- data.table::as.data.table(collapse::ss(
        data,
        keep_idx,
        collapse::funique(c(
            "variable_id",
            "annual_phase",
            "value",
            extra_cols
        )),
        check = FALSE
    ))
    data.table::set(
        sub,
        j = "annual_phase",
        value = daily__check_phase(sub[["annual_phase"]])
    )
    data.table::set(sub, j = "value", value = as.numeric(sub[["value"]]))
    daily__climatology(
        sub,
        value = "value",
        by = "variable_id",
        window_days = window_days,
        target_year_days = target_year_days,
        climate_aggregate = climate_aggregate
    )
}
# }}}

# Compute one 365-day table of guarded future-vs-historical change factors for
# every active non-temperature variable (pressure, humidity, longwave, solar,
# wind, cloud cover, and optional precipitation).
# daily_morph__variable_targets {{{
daily_morph__variable_targets <- function(
    future_clim,
    historical_clim,
    resolved_sources
) {
    extract_var <- function(clim, var, role_label) {
        idx <- collapse::whichv(clim[["variable_id"]], var)
        sub <- collapse::ss(
            clim,
            idx,
            c("target_day", "climatology"),
            check = FALSE
        )
        ord <- order(as.integer(sub[["target_day"]]))
        vals <- as.numeric(sub[["climatology"]][ord])
        if (length(vals) != 365L) {
            cli::cli_abort(
                "{role_label} daily climatology for {.val {var}} must span all 365 target days."
            )
        }
        if (any(!is.finite(vals))) {
            cli::cli_abort(
                "{role_label} daily climatology for {.val {var}} contains missing or non-finite values."
            )
        }
        vals
    }

    max_alpha <- as.numeric(getOption("epwshiftr.morph.threshold_alpha", 3.0))
    if (!is.finite(max_alpha) || max_alpha <= 0) {
        max_alpha <- 3.0
    }
    max_pr_scale <- max(10.0, max_alpha)

    safe_ratio <- function(
        fut,
        hist,
        floor_val,
        max_scale,
        zero_both = 1,
        zero_ref_pos = 1
    ) {
        pos_ref <- hist > floor_val
        both_zero <- hist <= floor_val & fut <= floor_val
        zero_ref <- hist <= floor_val & fut > floor_val
        ratio <- rep.int(1, length(fut))
        n_capped <- 0L
        if (any(pos_ref)) {
            raw_r <- pmax(0, fut[pos_ref] / hist[pos_ref])
            capped <- raw_r > max_scale
            if (any(capped)) {
                n_capped <- as.integer(sum(capped))
                raw_r[capped] <- max_scale
            }
            ratio[pos_ref] <- raw_r
        }
        if (any(both_zero)) {
            ratio[both_zero] <- zero_both
        }
        if (any(zero_ref)) {
            ratio[zero_ref] <- zero_ref_pos
        }
        list(
            scale = ratio,
            n_zero_ref = as.integer(sum(zero_ref)),
            n_scale_capped = n_capped
        )
    }

    p_var <- resolved_sources$pressure_var
    h_var <- resolved_sources$humidity_var

    p_fut <- extract_var(future_clim, p_var, "Future")
    p_hist <- extract_var(historical_clim, p_var, "Historical")
    p_delta <- p_fut - p_hist

    h_fut <- extract_var(future_clim, h_var, "Future")
    h_hist <- extract_var(historical_clim, h_var, "Historical")
    h_delta <- h_fut - h_hist

    rlds_fut <- extract_var(future_clim, "rlds", "Future")
    rlds_hist <- extract_var(historical_clim, "rlds", "Historical")
    rlds_res <- safe_ratio(
        rlds_fut,
        rlds_hist,
        EPW_MORPH_DAILY_REF_FLOORS[["rlds"]],
        max_alpha
    )

    rsds_fut <- extract_var(future_clim, "rsds", "Future")
    rsds_hist <- extract_var(historical_clim, "rsds", "Historical")
    rsds_res <- safe_ratio(
        rsds_fut,
        rsds_hist,
        EPW_MORPH_DAILY_REF_FLOORS[["rsds"]],
        max_alpha
    )

    wind_fut <- extract_var(future_clim, "sfcWind", "Future")
    wind_hist <- extract_var(historical_clim, "sfcWind", "Historical")
    wind_res <- safe_ratio(
        wind_fut,
        wind_hist,
        EPW_MORPH_DAILY_REF_FLOORS[["sfcWind"]],
        max_alpha
    )

    clt_fut <- extract_var(future_clim, "clt", "Future")
    clt_hist <- extract_var(historical_clim, "clt", "Historical")
    clt_delta_tenths <- (clt_fut - clt_hist) / 10

    targets <- data.table::data.table(
        target_day = seq_len(365L),
        pressure_delta = p_delta,
        humidity_delta = h_delta,
        rlds_scale = rlds_res$scale,
        rsds_scale = rsds_res$scale,
        wind_scale = wind_res$scale,
        clt_delta_tenths = clt_delta_tenths
    )

    fallbacks <- list(
        rlds_zero_ref = rlds_res$n_zero_ref,
        rsds_zero_ref = rsds_res$n_zero_ref,
        wind_zero_ref = wind_res$n_zero_ref,
        pr_zero_ref = 0L,
        rlds_scale_capped = rlds_res$n_scale_capped,
        rsds_scale_capped = rsds_res$n_scale_capped,
        wind_scale_capped = wind_res$n_scale_capped,
        pr_scale_capped = 0L
    )

    if (identical(resolved_sources$precipitation, "required")) {
        pr_fut <- extract_var(future_clim, "pr", "Future")
        pr_hist <- extract_var(historical_clim, "pr", "Historical")
        pr_res <- safe_ratio(
            pr_fut,
            pr_hist,
            EPW_MORPH_DAILY_REF_FLOORS[["pr"]],
            max_pr_scale,
            zero_both = 0,
            zero_ref_pos = 1
        )
        data.table::set(targets, j = "pr_scale", value = pr_res$scale)
        fallbacks$pr_zero_ref <- pr_res$n_zero_ref
        fallbacks$pr_scale_capped <- pr_res$n_scale_capped
    }

    list(
        table = targets,
        fallbacks = fallbacks
    )
}
# }}}

# Apply full-variable daily morphing factors onto the hourly EPW weather table
# with strict physical ordering: dry-bulb -> pressure -> ASHRAE humidity
# closure -> sky IR -> shortwave & Perez illuminance chain -> wind -> sky cover
# -> precipitation -> canonical EPW missing-sentinel restoration.
# daily_morph__physics_apply {{{
daily_morph__physics_apply <- function(data, options, context) {
    baseline <- data$baseline
    hourly <- data$hourly
    factors <- data$factors
    fv <- data$full_variable_targets
    targets <- fv$table
    fallbacks <- fv$fallbacks
    sources <- data$resolved_sources
    strict <- isTRUE(context$strict)

    day_idx <- as.integer(hourly[["target_day"]])
    # temperature__epw_template() already converted EPW missing sentinels into NA.
    calc <- baseline$weather
    weather <- data.table::copy(baseline$weather)

    # 1. Dry-bulb temperature (bounded to EPW valid range)
    tdb_bound <- epwphys__bound_field(
        hourly[["temperature_projected"]],
        "dry_bulb_temperature"
    )
    tdb <- tdb_bound$value

    # 2. Atmospheric pressure (additive shift in Pa)
    p_base <- as.numeric(calc[["atmospheric_pressure"]])
    p_delta_h <- targets[["pressure_delta"]][day_idx]
    p_bound <- epwphys__bound_field(
        p_base + p_delta_h,
        "atmospheric_pressure"
    )
    p_fut <- p_bound$value

    # 3. Humidity (ASHRAE thermodynamic closure via huss or hurs)
    tdb_base <- as.numeric(calc[["dry_bulb_temperature"]])
    rh_base <- as.numeric(calc[["relative_humidity"]])
    baseline_huss <- epwphys__huss_from_rh_si(tdb_base, rh_base, p_base)
    hum_delta_h <- targets[["humidity_delta"]][day_idx]
    sat_clipped <- 0L
    zero_clipped <- 0L
    tdp_clipped <- 0L
    rh_clipped <- 0L

    if (identical(sources$humidity_source, "huss")) {
        hum <- epwphys__close_specific_humidity(
            tdb,
            p_fut,
            baseline_huss + hum_delta_h,
            bound_dew_point = TRUE
        )
        rh_fut <- hum$relative_humidity
        tdp_fut <- hum$dew_point_temperature
        huss_fut <- hum$specific_humidity
        hum_status <- hum$status
        sat_clipped <- length(collapse::whichv(
            hum_status,
            "saturation_clipped"
        ))
        zero_clipped <- as.integer(hum$zero_clipped)
        tdp_clipped <- as.integer(hum$dew_point_clipped)
    } else {
        rh_raw <- rh_base + hum_delta_h
        rh_clipped_mask <- is.finite(rh_raw) & (rh_raw < 0 | rh_raw > 100)
        rh_clipped <- as.integer(sum(rh_clipped_mask))
        rh_clamped <- pmin(100, pmax(0, rh_raw))
        hum <- epwphys__close_relative_humidity(
            tdb,
            rh_clamped,
            bound_dew_point = TRUE
        )
        rh_fut <- hum$relative_humidity
        tdp_fut <- hum$dew_point_temperature
        huss_fut <- epwphys__huss_from_rh_si(tdb, rh_fut, p_fut)
        tdp_clipped <- as.integer(hum$dew_point_clipped)
        hum_status <- data.table::fcase(
            is.na(rh_fut)   ,
            "missing"       ,
            rh_clipped_mask ,
            "rh_clipped"    ,
            default = "ok"
        )
    }

    # 4. Horizontal infrared radiation intensity from sky (multiplicative)
    ir_base <- as.numeric(
        calc[["horizontal_infrared_radiation_intensity_from_sky"]]
    )
    rlds_scale_h <- targets[["rlds_scale"]][day_idx]
    ir_bound <- epwphys__bound_field(
        pmax(0, ir_base * rlds_scale_h),
        "horizontal_infrared_radiation_intensity_from_sky"
    )
    ir_fut <- ir_bound$value

    # 5. Global horizontal radiation + integrated solar geometry, diffuse split,
    #    direct normal closure, extraterrestrial fields, and Perez illuminance
    ghi_base <- as.numeric(calc[["global_horizontal_radiation"]])
    rsds_scale_h <- targets[["rsds_scale"]][day_idx]
    ghi_scaled <- pmax(0, ghi_base * rsds_scale_h)

    glob_rad_in <- data.table::copy(collapse::get_vars(
        weather,
        c("year", "month", "day", "hour", "minute", "datetime")
    ))
    tdew_in <- data.table::copy(glob_rad_in)
    data.table::set(
        glob_rad_in,
        j = "global_horizontal_radiation",
        value = ghi_scaled
    )
    data.table::set(tdew_in, j = "dew_point_temperature", value = tdp_fut)

    rad <- radiation__enhanced_chain(
        data_epw = calc,
        glob_rad = glob_rad_in,
        epw = baseline$epw,
        tdew = tdew_in,
        diffuse_model = options$diffuse_model,
        illuminance_model = options$illuminance_model,
        zero_night = TRUE,
        cap_etr = TRUE
    )

    # 6. Wind speed (multiplicative, non-negative)
    wind_base <- as.numeric(calc[["wind_speed"]])
    wind_scale_h <- targets[["wind_scale"]][day_idx]
    wind_bound <- epwphys__bound_field(
        pmax(0, wind_base * wind_scale_h),
        "wind_speed"
    )
    wind_fut <- wind_bound$value

    # 7. Total and opaque sky cover (additive in tenths, opaque <= total <= 10)
    tsc_base <- as.numeric(calc[["total_sky_cover"]])
    osc_base <- as.numeric(calc[["opaque_sky_cover"]])
    clt_delta_h <- targets[["clt_delta_tenths"]][day_idx]
    tsc_fut <- as.integer(round(pmin(10, pmax(0, tsc_base + clt_delta_h))))
    osc_fut <- epwphys__opaque_sky_cover(tsc_fut, tsc_base, osc_base)

    # 8. Liquid precipitation depth (multiplicative, preserving baseline wet
    #    hours and missing-sentinel rows)
    precip_missing_all <- FALSE
    precip_missing_partial <- FALSE
    pr_fut <- NULL
    pr_bound <- list(clipped = 0L)
    if (identical(sources$precipitation, "required")) {
        pr_base <- as.numeric(calc[["liquid_precip_depth"]])
        if (collapse::allNA(pr_base)) {
            if (isTRUE(strict)) {
                cli::cli_abort(c(
                    "Baseline EPW liquid precipitation depth is missing for every hour.",
                    "i" = "Provide an EPW with observed precipitation, set `precipitation = \"off\"`, or run with `strict = FALSE`."
                ))
            }
            precip_missing_all <- TRUE
            pr_fut <- pr_base
        } else {
            if (fallbacks$pr_zero_ref > 0L && isTRUE(strict)) {
                cli::cli_abort(c(
                    "Historical daily precipitation climatology is zero while future precipitation is positive on {fallbacks$pr_zero_ref} target day(s).",
                    "i" = "Set `precipitation = \"off\"` or run with `strict = FALSE` to preserve baseline precipitation on those days."
                ))
            }
            if (anyNA(pr_base)) {
                precip_missing_partial <- TRUE
            }
            pr_scale_h <- targets[["pr_scale"]][day_idx]
            pr_bound <- epwphys__bound_field(
                pmax(0, pr_base * pr_scale_h),
                "liquid_precip_depth"
            )
            pr_fut <- pr_bound$value
        }
    }

    # Overlay physical fields onto weather BEFORE restoring canonical EPW
    # missing sentinels and numeric formatting.
    updates <- list(
        dry_bulb_temperature = tdb,
        dew_point_temperature = tdp_fut,
        relative_humidity = rh_fut,
        atmospheric_pressure = p_fut,
        horizontal_infrared_radiation_intensity_from_sky = ir_fut,
        extraterrestrial_horizontal_radiation = rad$solar[[
            "extraterrestrial_horizontal_radiation"
        ]],
        extraterrestrial_direct_normal_radiation = rad$solar[[
            "extraterrestrial_direct_normal_radiation"
        ]],
        global_horizontal_radiation = rad$glob_rad[[
            "global_horizontal_radiation"
        ]],
        direct_normal_radiation = rad$norm_rad[["direct_normal_radiation"]],
        diffuse_horizontal_radiation = rad$diff_rad[[
            "diffuse_horizontal_radiation"
        ]],
        wind_speed = wind_fut,
        total_sky_cover = tsc_fut,
        opaque_sky_cover = osc_fut
    )
    if (nrow(rad$illuminance)) {
        illum_cols <- intersect(
            EPW_FILE_COLUMNS,
            setdiff(
                names(rad$illuminance),
                c("year", "month", "day", "hour", "minute", "datetime")
            )
        )
        for (col in illum_cols) {
            updates[[col]] <- rad$illuminance[[col]]
        }
    }
    if (!is.null(pr_fut)) {
        updates[["liquid_precip_depth"]] <- pr_fut
    }
    for (field in names(updates)) {
        data.table::set(weather, j = field, value = updates[[field]])
    }

    # Restore canonical EPW missing sentinels on the morphed result table so
    # direct backend outputs remain EPW-valid. Write-time QA compares sentinels
    # against the baseline EPW, so any sentinel introduced on a baseline-valid
    # row is still flagged as a write-time abnormal replacement warning.
    weather <- epw_file_fill_abnormal(
        weather,
        missing = TRUE,
        out_of_range = TRUE,
        special = TRUE,
        copy = FALSE
    )
    weather <- epw_file_normalize_weather(weather, copy = FALSE)

    # Attach auditable hourly diagnostics matching the established daily
    # temperature contract plus full-variable morphing factors.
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
            daily_temperature_baseline_specific_humidity = baseline_huss,
            daily_temperature_specific_humidity = huss_fut,
            daily_temperature_moisture_status = hum_status,
            daily_morph_humidity_source = rep.int(
                sources$humidity_source,
                nrow(weather)
            ),
            daily_morph_pressure_source = rep.int(
                sources$pressure_var,
                nrow(weather)
            ),
            daily_morph_pressure_delta = p_delta_h,
            daily_morph_rlds_scale = rlds_scale_h,
            daily_morph_rsds_scale = rsds_scale_h,
            daily_morph_wind_scale = wind_scale_h,
            daily_morph_clt_delta_tenths = clt_delta_h
        )
    )
    if (identical(sources$precipitation, "required")) {
        diagnostic_values[["daily_morph_pr_scale"]] <-
            targets[["pr_scale"]][day_idx]
    }
    data.table::set(
        weather,
        j = names(diagnostic_values),
        value = diagnostic_values
    )

    # Combine temperature and non-temperature daily factors into one 365-row table.
    combined_factors <- collapse::join(
        factors,
        targets,
        on = "target_day",
        how = "left",
        multiple = TRUE,
        suffix = c(".x", ".y"),
        keep.col.order = FALSE,
        verbose = 0L
    )
    data.table::setorderv(combined_factors, "target_day")

    # Collect runtime diagnostics.
    diagnostics <- list()
    add_diag <- function(...) {
        diagnostics[[length(diagnostics) + 1L]] <<- morpher__diagnostic(...)
    }
    if (collapse::anyv(factors[["dtr_status"]], "inherited_missing_extremes")) {
        add_diag(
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
            reasons <- collapse::funique(
                factors[["btws_fallback_reason"]][fallback],
                sort = TRUE
            )
            add_diag(
                stage = "runtime",
                severity = "warning",
                code = "btws_mean_shift_fallback",
                message = sprintf(
                    "BTWS used the additive mean-shift fallback for %d target day(s): %s.",
                    sum(fallback),
                    paste(reasons, collapse = ", ")
                ),
                variable_id = "tas,tasmin,tasmax",
                epw_field = "dry_bulb_temperature",
                action = "Inspect btws_fallback_reason in the morphed data artifact."
            )
        }
    }
    if (sat_clipped > 0L) {
        add_diag(
            stage = "runtime",
            severity = "info",
            code = "daily_temperature_moisture_saturation_clipped",
            message = sprintf(
                "Projected specific humidity was clipped to saturation for %d hourly row(s).",
                sat_clipped
            ),
            epw_field = "relative_humidity",
            action = "Inspect daily_temperature_moisture_status in the morphed data artifact."
        )
    }
    if (zero_clipped > 0L) {
        add_diag(
            stage = "runtime",
            severity = "info",
            code = "daily_morph_moisture_zero_clipped",
            message = sprintf(
                "Projected specific humidity fell below zero and was clipped to 0 kg/kg for %d hourly row(s).",
                zero_clipped
            ),
            epw_field = "relative_humidity,dew_point_temperature",
            action = "Inspect daily_temperature_moisture_status in the morphed data artifact."
        )
    }
    if (tdp_clipped > 0L) {
        add_diag(
            stage = "runtime",
            severity = "info",
            code = "daily_morph_dew_point_clipped",
            message = sprintf(
                "Derived dew-point temperature was bounded to the valid EPW range for %d hourly row(s).",
                tdp_clipped
            ),
            epw_field = "dew_point_temperature",
            action = "Inspect dew_point_temperature in the morphed EPW."
        )
    }
    if (rh_clipped > 0L) {
        add_diag(
            stage = "runtime",
            severity = "info",
            code = "daily_morph_rh_clipped",
            message = sprintf(
                "Shifted relative humidity was clamped to [0, 100]%% for %d hourly row(s).",
                rh_clipped
            ),
            epw_field = "relative_humidity",
            action = "Inspect daily_temperature_moisture_status in the morphed data artifact."
        )
    }
    for (bound_item in list(
        list(
            count = tdb_bound$clipped,
            field = "dry_bulb_temperature"
        ),
        list(
            count = p_bound$clipped,
            field = "atmospheric_pressure"
        ),
        list(
            count = ir_bound$clipped,
            field = "horizontal_infrared_radiation_intensity_from_sky"
        ),
        list(
            count = wind_bound$clipped,
            field = "wind_speed"
        ),
        list(
            count = pr_bound$clipped,
            field = "liquid_precip_depth"
        )
    )) {
        if (isTRUE(bound_item$count > 0L)) {
            add_diag(
                stage = "runtime",
                severity = "info",
                code = "daily_morph_field_bounded",
                message = sprintf(
                    "Morphed %s was bounded to EPW physical limits for %d hourly row(s).",
                    bound_item$field,
                    bound_item$count
                ),
                epw_field = bound_item$field,
                action = sprintf(
                    "Inspect %s in the morphed EPW.",
                    bound_item$field
                )
            )
        }
    }
    for (cap_item in list(
        list(
            count = fallbacks$rlds_scale_capped,
            var = "rlds",
            field = "horizontal_infrared_radiation_intensity_from_sky"
        ),
        list(
            count = fallbacks$rsds_scale_capped,
            var = "rsds",
            field = "global_horizontal_radiation"
        ),
        list(
            count = fallbacks$wind_scale_capped,
            var = "sfcWind",
            field = "wind_speed"
        ),
        list(
            count = fallbacks$pr_scale_capped,
            var = "pr",
            field = "liquid_precip_depth"
        )
    )) {
        if (isTRUE(cap_item$count > 0L)) {
            add_diag(
                stage = "runtime",
                severity = "warning",
                code = "daily_morph_scale_capped",
                message = sprintf(
                    "Daily %s multiplicative scale factor exceeded upper bound on %d target day(s) and was capped.",
                    cap_item$var,
                    cap_item$count
                ),
                variable_id = cap_item$var,
                epw_field = cap_item$field,
                action = "Inspect daily factors for affected target days."
            )
        }
    }
    for (fb_item in list(
        list(
            count = fallbacks$rlds_zero_ref,
            code = "daily_morph_rlds_zero_reference",
            var = "rlds",
            field = "horizontal_infrared_radiation_intensity_from_sky"
        ),
        list(
            count = fallbacks$rsds_zero_ref,
            code = "daily_morph_rsds_zero_reference",
            var = "rsds",
            field = "global_horizontal_radiation"
        ),
        list(
            count = fallbacks$wind_zero_ref,
            code = "daily_morph_wind_zero_reference",
            var = "sfcWind",
            field = "wind_speed"
        ),
        list(
            count = fallbacks$pr_zero_ref,
            code = "daily_morph_precip_zero_reference",
            var = "pr",
            field = "liquid_precip_depth"
        )
    )) {
        if (fb_item$count > 0L) {
            add_diag(
                stage = "runtime",
                severity = "warning",
                code = fb_item$code,
                message = sprintf(
                    "Historical daily %s climatology was zero while future was positive on %d target day(s); retained unit scale factor.",
                    fb_item$var,
                    fb_item$count
                ),
                variable_id = fb_item$var,
                epw_field = fb_item$field,
                action = "Inspect daily factors for affected target days."
            )
        }
    }
    if (isTRUE(precip_missing_all)) {
        add_diag(
            stage = "runtime",
            severity = "warning",
            code = "daily_morph_precip_baseline_missing",
            message = "Baseline EPW liquid precipitation depth is missing for every hour; preserved canonical missing codes.",
            variable_id = "pr",
            epw_field = "liquid_precip_depth",
            action = "Use an EPW with observed precipitation or set `precipitation = \"off\"`."
        )
    } else if (isTRUE(precip_missing_partial)) {
        add_diag(
            stage = "runtime",
            severity = "info",
            code = "daily_morph_precip_baseline_partial",
            message = "Baseline EPW liquid precipitation depth contains missing hours; scaled observed hours and preserved missing rows.",
            variable_id = "pr",
            epw_field = "liquid_precip_depth",
            action = "Inspect liquid_precip_depth in the morphed EPW."
        )
    }

    result <- list(
        epw = baseline$epw,
        weather = weather,
        projected = data$projected,
        factors = combined_factors,
        diagnostics = morpher__bind_diagnostics(diagnostics)
    )
    if (!is.null(data$method_parts)) {
        result$method_parts <- data$method_parts
    }
    result
}
# }}}

# vim: fdm=marker :
