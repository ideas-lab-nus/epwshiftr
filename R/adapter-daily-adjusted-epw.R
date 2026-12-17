#' @include component-temperature-epw.R signal-adjustment.R
NULL

# The eight daily bias-adjustment kernels share one temperature-to-EPW
# adapter. Each backend selects its signal component while the surrounding
# calendar, reconstruction, physical, and output stages remain reusable.
DAILY_ADJUSTMENT_METHOD_COMPONENTS <- c(
    linear_scaling = "linear_scaling_daily",
    delta_change = "delta_change_daily",
    quantile_mapping = "quantile_mapping_daily",
    quantile_delta_mapping = "quantile_delta_mapping_daily",
    scaled_distribution_mapping = "scaled_distribution_mapping_daily",
    cdf_transform = "cdf_transform_daily",
    equidistant_cdf_matching = "equidistant_cdf_matching_daily",
    isimip3basd = "isimip3basd_daily"
)

# Backend identifiers remain stable execution adapters and do not redefine the
# statistical methods named by DAILY_ADJUSTMENT_METHOD_COMPONENTS.
DAILY_ADJUSTMENT_BACKENDS <- stats::setNames(
    paste0("daily_adjustment_", names(DAILY_ADJUSTMENT_METHOD_COMPONENTS)),
    names(DAILY_ADJUSTMENT_METHOD_COMPONENTS)
)

# All daily adjustment methods require the same three climate roles and
# preserve humidity through the shared physical layer.
EPW_MORPH_DAILY_ADJUSTMENT_RULES <- data.table::data.table(
    step = c("tdb", "rh", "tdew"),
    epw_field = c(
        "dry_bulb_temperature",
        "relative_humidity",
        "dew_point_temperature"
    ),
    variable_id = c("tas", NA_character_, NA_character_),
    optional_variable_id = NA_character_,
    method = c("daily_adjustment", "derived", "derived"),
    required = c(TRUE, FALSE, FALSE),
    derived = c(FALSE, TRUE, TRUE),
    method_choices = list(
        unname(DAILY_ADJUSTMENT_METHOD_COMPONENTS),
        "derived",
        "derived"
    )
)

# Adapter options are limited to representative-year climatology and hourly
# projection controls. Method settings remain in variable-specific
# signal_overrides.
DAILY_ADJUSTMENT_OPTIONS <- list(
    climatology_window_days = 31L,
    tolerance = 1e-8,
    signal_overrides = list()
)

# Validate daily adjustment adapter options without accepting source selection,
# study periods, or physical policy overrides. `output = "multi_year"` unlocks
# per-year WeatherSequenceResult outputs for all eight bias-adjustment methods.
# daily_adjustment__options {{{
daily_adjustment__options <- function(options = NULL) {
    if (is.null(options)) {
        return(DAILY_ADJUSTMENT_OPTIONS)
    }
    checkmate::assert_list(options, names = "unique")
    allowed <- unique(c(
        names(DAILY_ADJUSTMENT_OPTIONS),
        "output",
        "climate_aggregate"
    ))
    unknown <- setdiff(names(options), allowed)
    if (length(unknown)) {
        cli::cli_abort(
            "Unknown daily adjustment option(s): {.val {unknown}}."
        )
    }
    raw_output <- options[["output"]]
    raw_agg <- options[["climate_aggregate"]]
    core <- options[setdiff(names(options), c("output", "climate_aggregate"))]
    resolved <- utils::modifyList(DAILY_ADJUSTMENT_OPTIONS, core)
    checkmate::assert_count(
        resolved$climatology_window_days,
        positive = TRUE
    )
    resolved$climatology_window_days <- as.integer(
        resolved$climatology_window_days
    )
    checkmate::assert_number(
        resolved$tolerance,
        lower = 0,
        finite = TRUE
    )
    output_mode <- if (is.null(raw_output)) {
        "representative_year"
    } else {
        checkmate::assert_choice(
            as.character(raw_output)[[1L]],
            c("representative_year", "multi_year")
        )
        as.character(raw_output)[[1L]]
    }
    agg_val <- climate_agg__option_value(raw_agg)
    if (identical(output_mode, "multi_year") && !is.null(agg_val)) {
        cli::cli_abort(c(
            "Daily bias adjustment with `output = \"multi_year\"` outputs every adjusted year without climatological collapsing.",
            "i" = "Omit `climate_aggregate` (or use `climate_aggregate(\"mean\")`), and aggregate the generated annual EPW outputs with {.fn epw_aggregate} and {.fn shift_epw_aggregate}."
        ))
    }
    if (identical(output_mode, "multi_year")) {
        resolved$output <- "multi_year"
    }
    if (!is.null(agg_val)) {
        resolved$climate_aggregate <- agg_val
    }
    resolved$signal_overrides <- pipeline__signal_overrides(resolved)
    resolved
}
# }}}

# Normalize one role's daily temperature source onto the canonical signal
# table and a common degrees-Celsius unit before any statistical method runs.
# daily_adjustment__temperature_table {{{
daily_adjustment__temperature_table <- function(data, name) {
    climate <- temperature__daily_climate(data, name)
    climate <- climate[climate[["variable_id"]] == "tas"]
    bias__daily_table(climate, name)
}
# }}}

# Prepare the same observed, historical-model, and future-model inputs for all
# eight signal methods without interpreting their method-owned settings.
# daily_adjustment__preprocess_apply {{{
daily_adjustment__preprocess_apply <- function(
    inputs,
    context,
    options
) {
    morpher__validate_context(context)
    options <- daily_adjustment__options(options)
    sources <- lapply(SIGNAL_THREE_INPUT_ROLES, function(role) {
        input <- weather__get_input(inputs, role)
        daily_adjustment__temperature_table(input@source, role)
    })
    names(sources) <- SIGNAL_THREE_INPUT_ROLES
    list(sources = sources, options = options)
}
# }}}

# Preserve native CF dates and form the one aligned univariate signal group
# consumed identically by every daily bias-adjustment component.
# daily_adjustment__calendar_apply {{{
daily_adjustment__calendar_apply <- function(
    data,
    inputs,
    context,
    options
) {
    list(signal__group(
        key = list(),
        inputs = data$sources,
        variables = "tas"
    ))
}
# }}}

# Convert an absolute adjusted daily temperature series into a common 365-day
# representative climatology and express it as targets relative to the same
# baseline EPW daily means.
# daily_adjustment__temperature_targets {{{
daily_adjustment__temperature_targets <- function(
    adjusted,
    baseline,
    window_days,
    climate_aggregate = NULL
) {
    if (!S7::S7_inherits(adjusted, DailyAdjustedSeries)) {
        cli::cli_abort(
            "Daily temperature generation requires a DailyAdjustedSeries object."
        )
    }
    if (!identical(unique(adjusted@data[["variable_id"]]), "tas")) {
        cli::cli_abort(
            "Daily temperature generation currently supports only {.val tas}."
        )
    }
    climatology <- daily__climatology(
        data.table::as.data.table(adjusted@data),
        value = "value",
        by = "variable_id",
        window_days = window_days,
        target_year_days = 365L,
        climate_aggregate = climate_aggregate
    )
    if (
        nrow(climatology) != 365L ||
            !identical(as.integer(climatology[["target_day"]]), 1:365)
    ) {
        cli::cli_abort(
            "Adjusted daily temperature must produce one complete 365-day climatology."
        )
    }
    baseline_daily <- baseline$template[,
        list(
            baseline_mean = mean(.SD[["dry_bulb_temperature"]])
        ),
        by = "target_day",
        .SDcols = "dry_bulb_temperature"
    ]
    targets <- collapse::join(
        climatology,
        baseline_daily,
        on = "target_day",
        how = "left",
        multiple = TRUE,
        suffix = c(".x", ".y"),
        keep.col.order = FALSE,
        verbose = 0L
    )
    data.table::setnames(targets, "climatology", "adjusted_mean")
    data.table::set(
        targets,
        j = "mean_delta",
        value = targets[["adjusted_mean"]] - targets[["baseline_mean"]]
    )
    data.table::set(targets, j = "minimum_delta", value = NA_real_)
    data.table::set(targets, j = "maximum_delta", value = NA_real_)
    data.table::set(targets, j = "dtr_delta", value = NA_real_)
    data.table::set(
        targets,
        j = "dtr_status",
        value = rep.int("inherited_missing_extremes", nrow(targets))
    )
    data.table::set(
        targets,
        j = "signal_output_role",
        value = rep.int(adjusted@output_role, nrow(targets))
    )
    data.table::set(
        targets,
        j = "signal_transformation",
        value = rep.int(adjusted@transformation, nrow(targets))
    )
    data.table::setorderv(targets, "target_day")
    targets[]
}
# }}}

# Convert a multi-year DailyAdjustedSeries into one 365-day daily target table
# per complete future calendar year without climatological collapsing so each
# future year retains its exact day-to-day sequence and event persistence.
# daily_adjustment__multi_year_targets {{{
daily_adjustment__multi_year_targets <- function(adjusted, baseline) {
    if (!S7::S7_inherits(adjusted, DailyAdjustedSeries)) {
        cli::cli_abort(
            "Daily temperature generation requires a DailyAdjustedSeries object."
        )
    }
    if (!identical(unique(adjusted@data[["variable_id"]]), "tas")) {
        cli::cli_abort(
            "Daily temperature generation currently supports only {.val tas}."
        )
    }
    dt <- data.table::as.data.table(data.table::copy(adjusted@data))
    dt <- morpher__resolve_calendar_columns(dt, month = TRUE, day = TRUE)
    yr_vec <- climate_agg__resolve_years(dt)
    if (is.null(yr_vec) || anyNA(yr_vec)) {
        cli::cli_abort(
            "Multi-year daily bias-adjustment output requires a calendar year for every adjusted day."
        )
    }
    g_yr <- collapse::GRP(
        yr_vec,
        sort = TRUE,
        return.groups = TRUE,
        return.order = FALSE
    )
    years <- as.integer(g_yr$groups[[1L]])
    if (length(years) < 2L) {
        cli::cli_abort(
            "Daily bias adjustment with `output = \"multi_year\"` requires at least two complete weather years."
        )
    }
    target_phase <- daily__phase_grid(365L)
    baseline_daily <- baseline$template[,
        list(
            baseline_mean = mean(.SD[["dry_bulb_temperature"]])
        ),
        by = "target_day",
        .SDcols = "dry_bulb_temperature"
    ]
    data.table::setorderv(baseline_daily, "target_day")

    has_md <- all(c("month", "day") %in% names(dt))
    cal_col <- intersect(c("cf_calendar", "calendar"), names(dt))
    idx_list <- collapse::gsplit(seq_len(nrow(dt)), g_yr, use.g.names = FALSE)
    items <- vector("list", length(years))
    for (yi in seq_along(years)) {
        yr <- years[[yi]]
        sub <- collapse::ss(dt, idx_list[[yi]], check = FALSE)
        n_raw <- nrow(sub)
        cal_name <- if (length(cal_col)) {
            cals <- collapse::funique(tolower(as.character(sub[[cal_col[[
                1L
            ]]]])))
            cals <- cals[!is.na(cals) & nzchar(cals)]
            if (length(cals) == 1L) cals[[1L]] else ""
        } else {
            ""
        }
        expected_days <- switch(
            cal_name,
            `360_day` = 360L,
            `365_day` = 365L,
            noleap = 365L,
            `366_day` = 366L,
            all_leap = 366L,
            gregorian = ,
            standard = ,
            proleptic_gregorian = if (
                (yr %% 4L == 0L && yr %% 100L != 0L) || yr %% 400L == 0L
            ) {
                366L
            } else {
                365L
            },
            c(360L, 365L, 366L)
        )
        if (!n_raw %in% expected_days) {
            cli::cli_abort(
                "Adjusted daily temperature for year {yr} is incomplete ({n_raw} day(s); expected a complete year of {paste(expected_days, collapse = '/')} days)."
            )
        }
        if (anyDuplicated(sub[["annual_phase"]])) {
            cli::cli_abort(
                "Adjusted daily temperature for year {yr} contains duplicate `annual_phase` values."
            )
        }
        if (
            n_raw == 366L &&
                has_md &&
                any(sub[["month"]] == 2L & sub[["day"]] == 29L)
        ) {
            keep_noleap <- which(!(sub[["month"]] == 2L & sub[["day"]] == 29L))
            sub <- collapse::ss(sub, keep_noleap, check = FALSE)
        }
        ord <- order(sub[["annual_phase"]])
        sub <- collapse::ss(sub, ord, check = FALSE)
        vals <- as.numeric(sub[["value"]])
        if (!length(vals) || any(!is.finite(vals))) {
            cli::cli_abort(
                "Adjusted daily temperature for year {yr} contains missing or non-finite values."
            )
        }
        adj_365 <- if (length(vals) == 365L) {
            vals
        } else {
            ek__interpolate_calendar_year(
                sub[["annual_phase"]],
                vals,
                target_phase
            )
        }
        targets <- data.table::data.table(
            target_day = seq_len(365L),
            variable_id = rep.int("tas", 365L),
            annual_phase = target_phase,
            adjusted_mean = adj_365,
            n = rep.int(1L, 365L),
            baseline_mean = baseline_daily[["baseline_mean"]],
            mean_delta = adj_365 - baseline_daily[["baseline_mean"]],
            minimum_delta = rep.int(NA_real_, 365L),
            maximum_delta = rep.int(NA_real_, 365L),
            dtr_delta = rep.int(NA_real_, 365L),
            dtr_status = rep.int("inherited_missing_extremes", 365L),
            signal_output_role = rep.int(adjusted@output_role, 365L),
            signal_transformation = rep.int(adjusted@transformation, 365L)
        )
        items[[yi]] <- list(
            weather_year = as.integer(yr),
            baseline = baseline,
            targets = targets
        )
    }
    list(years = as.integer(years), items = items)
}
# }}}

# Adapt a successful method result to the established daily temperature
# sequence contract while carrying adjusted-series provenance via method_parts
# so shared hourly, physics, and output components can be reused directly.
# daily_adjustment__sequence_generate {{{
daily_adjustment__sequence_generate <- function(
    data,
    inputs,
    context,
    options
) {
    adjusted <- signal__single_value(data, "Daily bias adjustment")
    options <- daily_adjustment__options(options)
    template <- weather__get_input(inputs, "weather_template")
    baseline <- temperature__epw_template(template@source)
    method_parts <- list(
        adjusted_series = adjusted@data,
        adjusted_series_metadata = list(
            output_role = adjusted@output_role,
            transformation = adjusted@transformation,
            settings = adjusted@settings,
            provenance = adjusted@provenance
        )
    )
    if (identical(options$output, "multi_year")) {
        multi <- daily_adjustment__multi_year_targets(adjusted, baseline)
        return(list(
            multi_year = TRUE,
            years = multi$years,
            items = multi$items,
            baseline = baseline,
            method_parts = method_parts
        ))
    }
    list(
        baseline = baseline,
        targets = daily_adjustment__temperature_targets(
            adjusted,
            baseline,
            options$climatology_window_days,
            climate_aggregate = options$climate_aggregate
        ),
        method_parts = method_parts
    )
}
# }}}

# Declare the method-neutral components surrounding all daily adjustment
# signals so complete recipes differ at the signal stage only.
# daily_adjustment__component_specs {{{
daily_adjustment__component_specs <- function() {
    template <- component__input_requirement(
        "weather_template",
        representations = "epw",
        frequencies = "hour",
        calendars = "gregorian"
    )
    climate <- signal__three_role_requirements(
        "tas",
        frequencies = "day",
        calendars = CF_TIME_CALENDARS
    )
    complete_inputs <- c(
        list(weather_template = template),
        climate
    )
    list(
        preprocess = component__spec(
            name = "daily_adjustment_inputs",
            stage = "preprocess",
            label = "Daily adjustment input normalization",
            required_inputs = complete_inputs,
            input_kinds = "role_inputs",
            output_kinds = "daily_adjustment_preprocessed",
            scopes = "univariate",
            operations = list(apply = daily_adjustment__preprocess_apply)
        ),
        calendar = component__spec(
            name = "daily_adjustment_calendar_grouping",
            stage = "calendar",
            label = "Daily adjustment calendar grouping",
            required_inputs = complete_inputs,
            input_kinds = "daily_adjustment_preprocessed",
            output_kinds = "calendar_indexed_daily_series",
            scopes = "univariate",
            operations = list(apply = daily_adjustment__calendar_apply)
        ),
        sequence = component__spec(
            name = "daily_adjusted_temperature_sequence",
            stage = "sequence",
            label = "Adjusted daily temperature sequence",
            required_inputs = list(weather_template = template),
            input_kinds = "daily_adjusted_series",
            output_kinds = "daily_temperature_sequence",
            scopes = "univariate",
            operations = list(
                generate = daily_adjustment__sequence_generate
            ),
            metadata = list(
                source_contract = "daily_adjusted_series",
                variable_id = "tas",
                output_contract = "daily_temperature_sequence"
            )
        )
    )
}
# }}}

# Register the shared daily adjusted-series adapter components once.
# daily_adjustment__register_components {{{
daily_adjustment__register_components <- function() {
    temperature__register_components()
    component__register_builtins(daily_adjustment__component_specs())
    invisible(NULL)
}
# }}}

# Compose one complete weather-generation pipeline by changing only the signal
# component selected from the eight supported daily methods.
# daily_adjustment__pipeline {{{
daily_adjustment__pipeline <- function(method) {
    checkmate::assert_choice(
        method,
        names(DAILY_ADJUSTMENT_METHOD_COMPONENTS)
    )
    daily_adjustment__register_components()
    component <- DAILY_ADJUSTMENT_METHOD_COMPONENTS[[method]]
    component__get("signal", component)
    pipeline__spec(list(
        preprocess = "daily_adjustment_inputs",
        calendar = "daily_adjustment_calendar_grouping",
        signal = component,
        sequence = "daily_adjusted_temperature_sequence",
        hourly = "constrained_daily_temperature",
        physics = "specific_humidity_closure",
        output = "daily_temperature_epw_result"
    ))
}
# }}}

# Construct the eight thin backends that bind a method component to the shared
# temperature-to-EPW adapter without duplicating its logic.
# daily_adjustment__backend_specs {{{
daily_adjustment__backend_specs <- function() {
    specs <- lapply(
        names(DAILY_ADJUSTMENT_METHOD_COMPONENTS),
        function(method) {
            component <- DAILY_ADJUSTMENT_METHOD_COMPONENTS[[method]]
            EpwMorphBackend$new(
                name = DAILY_ADJUSTMENT_BACKENDS[[method]],
                label = sprintf("Daily %s temperature EPW", method),
                methods = c(tdb = component),
                method_choices = component,
                rules = data.table::copy(EPW_MORPH_DAILY_ADJUSTMENT_RULES),
                requires_reference = TRUE,
                pipeline = daily_adjustment__pipeline(method)
            )
        }
    )
    names(specs) <- unname(DAILY_ADJUSTMENT_BACKENDS)
    specs
}
# }}}

# vim: fdm=marker :
