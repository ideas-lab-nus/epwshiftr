#' @include weather-signal.R
NULL

# Adjusted weather series share calendar-native coordinates independently of
# the signal method and retain their native temporal frequency explicitly.
BIAS_ADJUSTED_SERIES_COLUMNS <- c(
    "variable_id",
    "value",
    "units",
    "frequency",
    "cf_calendar",
    "cf_year",
    "cf_month",
    "cf_day",
    "cf_day_of_year",
    "cf_year_days",
    "annual_phase"
)

# Daily methods retain their original canonical table without inventing a
# time-of-day coordinate that is irrelevant to daily statistics.
BIAS_DAILY_SERIES_COLUMNS <- BIAS_ADJUSTED_SERIES_COLUMNS

# Sub-daily values add their exact position within the native-calendar day so
# multiple samples never collapse onto the same date key.
BIAS_SUBDAILY_SERIES_COLUMNS <- c(
    BIAS_ADJUSTED_SERIES_COLUMNS,
    "cf_second_of_day"
)

# Three-role bias-adjustment methods share one explicit source contract. The
# constant keeps role order stable in component specifications and diagnostics.
SIGNAL_THREE_INPUT_ROLES <- c(
    "observed_reference",
    "model_historical",
    "model_future"
)

# Construct the common observed/historical/future input requirements while
# leaving each method responsible for its supported variables and frequency.
# signal__three_role_requirements {{{
signal__three_role_requirements <- function(
    variable_sets,
    representations = "series",
    frequencies = character(),
    calendars = character()
) {
    requirements <- lapply(SIGNAL_THREE_INPUT_ROLES, function(role) {
        component__input_requirement(
            role,
            representations = representations,
            frequencies = frequencies,
            calendars = calendars,
            variable_sets = variable_sets
        )
    })
    names(requirements) <- SIGNAL_THREE_INPUT_ROLES
    requirements
}
# }}}

# Validate the adjusted-series class, optional temporal lattice, and output
# role through one contract while preserving method-specific diagnostic text.
# signal__validate_adjusted_result {{{
signal__validate_adjusted_result <- function(
    value,
    result_class,
    result_class_label,
    output_role,
    method_label,
    frequency = NULL,
    time_step_seconds = NULL,
    temporal_message = NULL
) {
    checkmate::assert_string(result_class_label, min.chars = 1L)
    checkmate::assert_choice(output_role, WEATHER_INPUT_ROLES)
    checkmate::assert_string(method_label, min.chars = 1L)
    checkmate::assert_string(frequency, min.chars = 1L, null.ok = TRUE)
    checkmate::assert_number(
        time_step_seconds,
        lower = 0,
        finite = TRUE,
        null.ok = TRUE
    )
    checkmate::assert_string(temporal_message, min.chars = 1L, null.ok = TRUE)

    if (!S7::S7_inherits(value, result_class)) {
        return(sprintf(
            "%s must return a %s object.",
            method_label,
            result_class_label
        ))
    }
    frequency_invalid <- !is.null(frequency) &&
        !identical(value@frequency, frequency)
    timestep_invalid <- !is.null(time_step_seconds) &&
        !identical(
            as.numeric(value@time_step_seconds),
            as.numeric(time_step_seconds)
        )
    if (frequency_invalid || timestep_invalid) {
        if (!is.null(temporal_message)) {
            return(temporal_message)
        }
        return(sprintf(
            "%s output does not retain its declared temporal lattice.",
            method_label
        ))
    }
    if (!identical(value@output_role, output_role)) {
        return(sprintf(
            "%s output must retain the `%s` role.",
            method_label,
            output_role
        ))
    }
    TRUE
}
# }}}

# Partition contiguous projected years into retained output blocks and
# symmetric fitting windows while reporting truncation at available-data edges.
# signal__future_blocks {{{
signal__future_blocks <- function(
    year,
    future_window_years,
    output_block_years,
    method_label
) {
    checkmate::assert_integerish(
        year,
        min.len = 1L,
        any.missing = FALSE
    )
    checkmate::assert_string(method_label, min.chars = 1L)
    years <- sort(unique(as.integer(year)))
    if (length(years) > 1L && any(diff(years) != 1L)) {
        cli::cli_abort(
            "{method_label} requires contiguous future model years."
        )
    }
    flank <- (future_window_years - output_block_years) %/% 2L
    starts <- seq.int(1L, length(years), by = output_block_years)
    lapply(starts, function(start) {
        stop <- min(start + output_block_years - 1L, length(years))
        output_years <- years[start:stop]
        requested_start <- min(output_years) - flank
        requested_end <- max(output_years) + flank
        window_years <- years[
            years >= requested_start & years <= requested_end
        ]
        list(
            output_years = output_years,
            window_years = window_years,
            requested_start = requested_start,
            requested_end = requested_end,
            truncated_left = min(window_years) > requested_start,
            truncated_right = max(window_years) < requested_end
        )
    })
}
# }}}

# Apply method-declared signal bounds and return the exact number of changed
# values without coupling statistical methods to EPW field specifications.
# signal__bound_values {{{
signal__bound_values <- function(value, bounds) {
    # Infinite method outputs remain valid inputs here because finite bounds
    # intentionally convert them to the declared endpoint.
    checkmate::assert_numeric(value, any.missing = FALSE)
    checkmate::assert_numeric(
        bounds,
        len = 2L,
        any.missing = FALSE,
        sorted = TRUE
    )
    bounded <- pmin(pmax(value, bounds[[1L]]), bounds[[2L]])
    list(
        value = bounded,
        clipped = as.integer(sum(bounded != value))
    )
}
# }}}

# bias__named_list_error {{{
bias__named_list_error <- function(value, name) {
    if (!is.list(value)) {
        return(sprintf("`%s` must be a list.", name))
    }
    if (
        length(value) &&
            (is.null(names(value)) ||
                anyNA(names(value)) ||
                any(!nzchar(names(value))) ||
                anyDuplicated(names(value)))
    ) {
        return(sprintf("`%s` must be a uniquely named list.", name))
    }
    NULL
}
# }}}

# Validate the calendar-native fields shared by daily and sub-daily signal
# results before applying frequency-specific sampling rules.
# bias__calendar_data_error {{{
bias__calendar_data_error <- function(
    data,
    required_columns,
    label,
    key_columns,
    key_message
) {
    # Preserve the raw reader's explicit statistical-kind boundary at the
    # shared daily/subdaily validator as well as the WeatherInput constructor.
    if (
        is.data.frame(data) &&
            "time_kind" %in% names(data) &&
            any(data[["time_kind"]] %in% "climatology")
    ) {
        return(
            "CF climatology statistics are not ordinary daily or subdaily samples."
        )
    }

    if (!is.data.frame(data)) {
        return("`data` must be a data frame.")
    }
    missing <- setdiff(required_columns, names(data))
    if (length(missing)) {
        return(sprintf(
            "`data` is missing canonical %s column(s): %s.",
            label,
            paste(sprintf("`%s`", missing), collapse = ", ")
        ))
    }
    if (!nrow(data)) {
        return(sprintf("`data` must contain at least one %s value.", label))
    }
    if (
        !is.character(data[["variable_id"]]) ||
            anyNA(data[["variable_id"]]) ||
            any(
                !grepl(
                    "^[A-Za-z][A-Za-z0-9_]*$",
                    data[["variable_id"]]
                )
            )
    ) {
        return("`variable_id` must contain CMIP-style identifiers.")
    }
    if (
        !is.numeric(data[["value"]]) ||
            any(!is.finite(data[["value"]]))
    ) {
        return("`value` must contain only finite numeric values.")
    }
    if (
        !is.character(data[["units"]]) ||
            anyNA(data[["units"]]) ||
            any(!nzchar(data[["units"]]))
    ) {
        return("`units` must contain non-missing, non-empty strings.")
    }
    if (
        !is.character(data[["frequency"]]) ||
            anyNA(data[["frequency"]]) ||
            any(!nzchar(data[["frequency"]]))
    ) {
        return("`frequency` must contain non-missing, non-empty strings.")
    }
    if (
        !is.character(data[["cf_calendar"]]) ||
            anyNA(data[["cf_calendar"]]) ||
            any(!data[["cf_calendar"]] %in% CF_TIME_CALENDARS)
    ) {
        return("`cf_calendar` contains an unsupported CF calendar.")
    }

    integer_columns <- c(
        "cf_year",
        "cf_month",
        "cf_day",
        "cf_day_of_year",
        "cf_year_days"
    )
    for (column in integer_columns) {
        value <- data[[column]]
        if (
            !is.numeric(value) ||
                any(!is.finite(value)) ||
                any(value != as.integer(value))
        ) {
            return(sprintf(
                "`%s` must contain finite integer values.",
                column
            ))
        }
    }
    phase <- data[["annual_phase"]]
    if (
        !is.numeric(phase) ||
            any(!is.finite(phase)) ||
            any(phase < 0 | phase >= 1)
    ) {
        return("`annual_phase` must contain finite values in [0, 1).")
    }

    # Validate dates and derived coordinates separately for each native
    # calendar so no Gregorian interpretation is imposed on 360/365/366-day
    # data.
    for (calendar in unique(data[["cf_calendar"]])) {
        index <- which(data[["cf_calendar"]] == calendar)
        parts <- data.frame(
            year = as.integer(data[["cf_year"]][index]),
            month = as.integer(data[["cf_month"]][index]),
            day = as.integer(data[["cf_day"]][index])
        )
        if (!all(cf_time_valid_days(parts, calendar))) {
            return(sprintf(
                "`data` contains an invalid date for calendar `%s`.",
                calendar
            ))
        }
        origin <- data.frame(
            year = parts$year,
            month = 1L,
            day = 1L
        )
        expected_day <- as.integer(
            cf_time_date2offset(parts, origin, calendar) + 1L
        )
        expected_days <- as.integer(
            cf_time__year_days(parts$year, calendar)
        )
        if (any(data[["cf_day_of_year"]][index] != expected_day)) {
            return("`cf_day_of_year` is inconsistent with the CF date.")
        }
        if (any(data[["cf_year_days"]][index] != expected_days)) {
            return("`cf_year_days` is inconsistent with the CF calendar.")
        }
        lower <- (expected_day - 1) / expected_days
        upper <- expected_day / expected_days
        tolerance <- sqrt(.Machine$double.eps)
        if (
            any(
                phase[index] < lower - tolerance |
                    phase[index] >= upper + tolerance
            )
        ) {
            return(
                "`annual_phase` is inconsistent with the calendar-native day."
            )
        }
    }

    for (variable in unique(data[["variable_id"]])) {
        index <- data[["variable_id"]] == variable
        if (length(unique(data[["units"]][index])) != 1L) {
            return(sprintf(
                "Variable `%s` must use one unit within an adjusted series.",
                variable
            ))
        }
    }
    key <- data[key_columns]
    if (anyDuplicated(key)) {
        return(key_message)
    }
    NULL
}
# }}}

# Validate the calendar-native daily table at the boundary shared by all
# existing daily bias-adjustment methods.
# bias__daily_data_error {{{
bias__daily_data_error <- function(data) {
    error <- bias__calendar_data_error(
        data,
        BIAS_DAILY_SERIES_COLUMNS,
        "daily",
        c(
            "variable_id",
            "cf_calendar",
            "cf_year",
            "cf_month",
            "cf_day"
        ),
        "`data` must have unique variable-calendar-year-month-day keys."
    )
    if (!is.null(error)) {
        return(error)
    }
    if (any(data[["frequency"]] != "day")) {
        return("`frequency` must be `day` for every row.")
    }
    NULL
}
# }}}

# Validate exact sub-day positions and their regular timestep without reducing
# native CF dates to Gregorian timestamps.
# bias__subdaily_data_error {{{
bias__subdaily_data_error <- function(data, frequency, time_step_seconds) {
    error <- bias__calendar_data_error(
        data,
        BIAS_SUBDAILY_SERIES_COLUMNS,
        "sub-daily",
        c(
            "variable_id",
            "cf_calendar",
            "cf_year",
            "cf_month",
            "cf_day",
            "cf_second_of_day"
        ),
        paste(
            "`data` must have unique",
            "variable-calendar-year-month-day-second keys."
        )
    )
    if (!is.null(error)) {
        return(error)
    }
    if (any(data[["frequency"]] != frequency)) {
        return("`data` frequency must match the declared `frequency`.")
    }
    seconds <- data[["cf_second_of_day"]]
    if (
        !is.numeric(seconds) ||
            any(!is.finite(seconds)) ||
            any(seconds < 0 | seconds >= 86400)
    ) {
        return("`cf_second_of_day` must contain finite values in [0, 86400).")
    }

    # The annual phase and explicit time-of-day must describe the same native
    # CF instant; this prevents ambiguous ordering around day boundaries.
    expected_phase <- (data[["cf_day_of_year"]] - 1 + seconds / 86400) /
        data[["cf_year_days"]]
    tolerance <- sqrt(.Machine$double.eps)
    if (any(abs(data[["annual_phase"]] - expected_phase) > tolerance)) {
        return(
            "`annual_phase` is inconsistent with `cf_second_of_day`."
        )
    }

    # All samples must lie on one regular lattice even when incomplete periods
    # are retained for a later completeness diagnostic.
    remainders <- seconds %% time_step_seconds
    distance <- abs(remainders - remainders[[1L]])
    circular_distance <- pmin(
        distance,
        time_step_seconds - distance
    )
    if (any(circular_distance > 1e-6)) {
        return("Sub-daily samples must share one regular timestep lattice.")
    }
    NULL
}
# }}}

# Validate semantic metadata once for every adjusted-series specialization.
# bias__adjusted_series_error {{{
bias__adjusted_series_error <- function(self) {
    if (
        length(self@frequency) != 1L ||
            is.na(self@frequency) ||
            !grepl("^[A-Za-z0-9][A-Za-z0-9._-]*$", self@frequency)
    ) {
        return("`frequency` must be one non-empty frequency identifier.")
    }
    if (
        length(self@time_step_seconds) != 1L ||
            is.na(self@time_step_seconds) ||
            !is.finite(self@time_step_seconds) ||
            self@time_step_seconds <= 0
    ) {
        return("`time_step_seconds` must be one positive finite number.")
    }
    if (
        !is.data.frame(self@data) ||
            !"frequency" %in% names(self@data) ||
            !identical(unique(self@data[["frequency"]]), self@frequency)
    ) {
        return("`data` must contain exactly the declared `frequency`.")
    }
    if (
        length(self@output_role) != 1L ||
            is.na(self@output_role) ||
            !self@output_role %in% WEATHER_INPUT_ROLES
    ) {
        return("`output_role` must identify one future-weather input role.")
    }
    if (
        length(self@transformation) != 1L ||
            is.na(self@transformation) ||
            !grepl("^[a-z][a-z0-9_]*$", self@transformation)
    ) {
        return("`transformation` must use lower snake_case.")
    }
    variables <- unique(self@data[["variable_id"]])
    metadata_error <- bias__named_list_error(
        self@variable_metadata,
        "variable_metadata"
    )
    if (
        !is.null(metadata_error) ||
            !setequal(names(self@variable_metadata), variables) ||
            length(self@variable_metadata) != length(variables) ||
            !all(vapply(
                self@variable_metadata,
                is.list,
                logical(1L)
            ))
    ) {
        return(
            "`variable_metadata` must contain one named list per variable."
        )
    }
    for (name in c("settings", "provenance")) {
        error <- bias__named_list_error(S7::prop(self, name), name)
        if (!is.null(error)) {
            return(error)
        }
    }
    NULL
}
# }}}

# AdjustedWeatherSeries is the package-native, frequency-aware signal result
# shared by daily and sub-daily methods.
# AdjustedWeatherSeries {{{
AdjustedWeatherSeries <- S7::new_class(
    "AdjustedWeatherSeries",
    abstract = TRUE,
    properties = list(
        data = S7::new_property(S7::class_any),
        frequency = S7::new_property(S7::class_character),
        time_step_seconds = S7::new_property(S7::class_numeric),
        output_role = S7::new_property(S7::class_character),
        transformation = S7::new_property(S7::class_character),
        variable_metadata = S7::new_property(S7::class_list),
        settings = S7::new_property(S7::class_list, default = list()),
        provenance = S7::new_property(S7::class_list, default = list())
    ),
    validator = bias__adjusted_series_error
)
# }}}

# DailyAdjustedSeries preserves the original strict daily contract while also
# satisfying the common frequency-aware adjusted-series boundary.
# DailyAdjustedSeries {{{
DailyAdjustedSeries <- S7::new_class(
    "DailyAdjustedSeries",
    parent = AdjustedWeatherSeries,
    # validator {{{
    validator = function(self) {
        if (
            !identical(self@frequency, "day") ||
                !identical(as.numeric(self@time_step_seconds), 86400)
        ) {
            return(
                "DailyAdjustedSeries requires `day` frequency and an 86400-second timestep."
            )
        }
        error <- bias__daily_data_error(self@data)
        if (!is.null(error)) {
            return(error)
        }
        NULL
    }
    # }}}
)
# }}}

# SubdailyAdjustedSeries retains a regular native-calendar time lattice for
# hourly and multi-hourly signal outputs.
# SubdailyAdjustedSeries {{{
SubdailyAdjustedSeries <- S7::new_class(
    "SubdailyAdjustedSeries",
    parent = AdjustedWeatherSeries,
    # validator {{{
    validator = function(self) {
        if (
            identical(self@frequency, "day") ||
                self@time_step_seconds >= 86400
        ) {
            return(
                "SubdailyAdjustedSeries requires a sub-daily frequency and timestep."
            )
        }
        samples_per_day <- 86400 / self@time_step_seconds
        if (
            abs(samples_per_day - round(samples_per_day)) >
                sqrt(.Machine$double.eps)
        ) {
            return(
                "`time_step_seconds` must divide one 86400-second day exactly."
            )
        }
        error <- bias__subdaily_data_error(
            self@data,
            self@frequency,
            self@time_step_seconds
        )
        if (!is.null(error)) {
            return(error)
        }
        NULL
    }
    # }}}
)
# }}}

# Copy and normalize a canonical daily table without inferring missing dates or
# calendars inside a signal method.
# bias__daily_table {{{
bias__daily_table <- function(data, name = "data") {
    if (!is.data.frame(data)) {
        cli::cli_abort("{.arg {name}} must be a canonical daily data frame.")
    }
    out <- as.data.frame(data, stringsAsFactors = FALSE)
    error <- bias__daily_data_error(out)
    if (!is.null(error)) {
        cli::cli_abort("{.arg {name}} is invalid: {error}")
    }
    out
}
# }}}

# Derive stable per-variable descriptors directly from the validated output
# table unless a method supplies richer metadata explicitly.
# bias__variable_metadata {{{
bias__variable_metadata <- function(data, frequency) {
    variables <- unique(data[["variable_id"]])
    metadata <- lapply(variables, function(variable) {
        index <- data[["variable_id"]] == variable
        list(
            units = unique(data[["units"]][index]),
            frequency = frequency,
            calendars = sort(unique(data[["cf_calendar"]][index]))
        )
    })
    stats::setNames(metadata, variables)
}
# }}}

# Construct the frequency-aware result type so signal kernels cannot omit its
# temporal semantics, role, settings, or provenance. Defaults target the common
# daily contract while sub-daily callers pass explicit frequency and timestep.
# bias__adjusted_series {{{
bias__adjusted_series <- function(
    data,
    frequency = "day",
    time_step_seconds = if (identical(frequency, "day")) 86400 else NULL,
    output_role,
    transformation,
    variable_metadata = NULL,
    settings = list(),
    provenance = list()
) {
    checkmate::assert_string(
        frequency,
        pattern = "^[A-Za-z0-9][A-Za-z0-9._-]*$"
    )
    checkmate::assert_number(time_step_seconds, lower = 0, finite = TRUE)
    if (time_step_seconds <= 0) {
        cli::cli_abort(
            "{.arg time_step_seconds} must be one positive number."
        )
    }
    if (identical(frequency, "day")) {
        data <- bias__daily_table(data)
    } else {
        samples_per_day <- 86400 / time_step_seconds
        if (
            time_step_seconds >= 86400 ||
                abs(samples_per_day - round(samples_per_day)) >
                    sqrt(.Machine$double.eps)
        ) {
            cli::cli_abort(
                "{.arg time_step_seconds} must divide one 86400-second day exactly."
            )
        }
        data <- bias__subdaily_table(
            data,
            frequency,
            time_step_seconds
        )
    }
    checkmate::assert_choice(output_role, WEATHER_INPUT_ROLES)
    checkmate::assert_string(
        transformation,
        pattern = "^[a-z][a-z0-9_]*$"
    )
    if (is.null(variable_metadata)) {
        variable_metadata <- bias__variable_metadata(data, frequency)
    }
    checkmate::assert_list(variable_metadata, names = "unique")
    checkmate::assert_list(settings, names = "unique")
    checkmate::assert_list(provenance, names = "unique")

    constructor <- if (identical(frequency, "day")) {
        DailyAdjustedSeries
    } else {
        SubdailyAdjustedSeries
    }
    constructor(
        data = data,
        frequency = frequency,
        time_step_seconds = time_step_seconds,
        output_role = output_role,
        transformation = transformation,
        variable_metadata = variable_metadata,
        settings = settings,
        provenance = provenance
    )
}
# }}}

# Copy and validate a canonical sub-daily table without inferring its timestep
# from incomplete or gapped observations.
# bias__subdaily_table {{{
bias__subdaily_table <- function(
    data,
    frequency,
    time_step_seconds,
    name = "data"
) {
    if (!is.data.frame(data)) {
        cli::cli_abort(
            "{.arg {name}} must be a canonical sub-daily data frame."
        )
    }
    out <- as.data.frame(data, stringsAsFactors = FALSE)
    error <- bias__subdaily_data_error(
        out,
        frequency,
        time_step_seconds
    )
    if (!is.null(error)) {
        cli::cli_abort("{.arg {name}} is invalid: {error}")
    }
    out
}
# }}}

# Compatibility wrappers routing daily and sub-daily callers to the single
# parameterized bias__adjusted_series() constructor.
# bias__daily_adjusted_series {{{
bias__daily_adjusted_series <- function(data, ...) {
    bias__adjusted_series(
        data,
        frequency = "day",
        time_step_seconds = 86400,
        ...
    )
}
# }}}

# bias__subdaily_adjusted_series {{{
bias__subdaily_adjusted_series <- bias__adjusted_series
# }}}

# Validate one sub-daily interpolation group table against the shared calendar
# lattice contract and return its native CF elapsed seconds.
# temporal__validate_subdaily_group {{{
temporal__validate_subdaily_group <- function(
    data,
    frequency,
    time_step_seconds,
    label,
    calendar = data[["cf_calendar"]][[1L]],
    group_kind = "Interpolation group"
) {
    # The shared validator selects key columns with data-frame semantics, so
    # normalize internal data.tables before crossing that boundary.
    error <- bias__subdaily_data_error(
        as.data.frame(data),
        frequency,
        time_step_seconds
    )
    if (!is.null(error)) {
        cli::cli_abort("{group_kind} {.val {label}} is invalid: {error}")
    }
    temporal__native_seconds(data, calendar)
}
# }}}

# Split one role table into independent native-calendar groups, enforce a
# single source frequency per group, and apply `group_fn` to each slice.
# temporal__map_role_groups {{{
temporal__map_role_groups <- function(
    data,
    input,
    context,
    role,
    group_kind,
    group_fn
) {
    group_columns <- temporal__group_columns(data, input, context, role)
    grp <- collapse::GRP(data, group_columns, sort = FALSE)
    group_indices <- collapse::gsplit(seq_len(nrow(data)), grp)
    results <- lapply(group_indices, function(idx) {
        group <- collapse::ss(data, idx, check = FALSE)
        frequency <- collapse::funique(as.character(group[["frequency"]]))
        if (length(frequency) != 1L) {
            cli::cli_abort(
                "Each {group_kind} must contain one source frequency."
            )
        }
        group_fn(
            group = group,
            group_columns = group_columns,
            frequency = frequency,
            time_step_seconds = unname(TEMPORAL_SOURCE_STEPS[[frequency]])
        )
    })
    list(group_columns = group_columns, results = results)
}
# }}}

# Summarize positive sample counts across windows or months using a consistent
# named vector shape.
# signal__sample_summary {{{
signal__sample_summary <- function(values, include_median = TRUE) {
    checkmate::assert_numeric(values, min.len = 1L, any.missing = FALSE)
    checkmate::assert_flag(include_median)
    if (include_median) {
        c(
            minimum = min(values),
            median = stats::median(values),
            maximum = max(values)
        )
    } else {
        c(
            minimum = min(values),
            maximum = max(values)
        )
    }
}
# }}}

# Aggregate per-window sample coverage and edge-truncation diagnostics shared
# by block-wise monthly signal methods.
# signal__block_window_diagnostics {{{
signal__block_window_diagnostics <- function(records, clipped) {
    checkmate::assert_list(records, min.len = 1L)
    checkmate::assert_int(clipped, lower = 0L)
    observed_samples <- vapply(
        records,
        `[[`,
        numeric(1L),
        "observed_samples"
    )
    historical_samples <- vapply(
        records,
        `[[`,
        numeric(1L),
        "historical_samples"
    )
    future_samples <- vapply(
        records,
        `[[`,
        numeric(1L),
        "future_samples"
    )
    list(
        window_count = length(records),
        observed_window_samples = signal__sample_summary(observed_samples),
        historical_window_samples = signal__sample_summary(
            historical_samples
        ),
        future_window_samples = signal__sample_summary(future_samples),
        truncated_edge_windows = sum(vapply(
            records,
            function(record) {
                isTRUE(record$truncated_left) ||
                    isTRUE(record$truncated_right)
            },
            logical(1L)
        )),
        clipped_values = clipped,
        windows = records
    )
}
# }}}

# Execute disjoint retained future year blocks for each calendar month while
# fitting on each block's symmetric surrounding window and bounding the output.
# signal__run_monthly_blocks {{{
signal__run_monthly_blocks <- function(
    series,
    future_window_years,
    output_block_years,
    min_samples,
    bounds,
    method_label,
    apply_window,
    ...
) {
    checkmate::assert_list(series, names = "unique")
    checkmate::assert_int(min_samples, lower = 1L)
    checkmate::assert_string(method_label, min.chars = 1L)
    checkmate::assert_function(apply_window)

    observed <- series$observed_reference
    historical <- series$model_historical
    future <- series$model_future
    blocks <- signal__future_blocks(
        future[["cf_year"]],
        future_window_years,
        output_block_years,
        method_label
    )
    adjusted <- rep.int(NA_real_, nrow(future))
    records <- vector("list", length(blocks) * 12L)
    record_index <- 0L

    for (block in blocks) {
        output_year <- future[["cf_year"]] %in% block$output_years
        months <- sort(unique(future[["cf_month"]][output_year]))
        for (month in months) {
            observed_rows <- which(observed[["cf_month"]] == month)
            historical_rows <- which(historical[["cf_month"]] == month)
            future_window_rows <- which(
                future[["cf_month"]] == month &
                    future[["cf_year"]] %in% block$window_years
            )
            output_rows <- which(
                future[["cf_month"]] == month & output_year
            )
            sample_counts <- c(
                observed = length(observed_rows),
                historical = length(historical_rows),
                future = length(future_window_rows)
            )
            if (any(sample_counts < min_samples)) {
                cli::cli_abort(
                    "{method_label} month {month} and output years {min(block$output_years)}-{max(block$output_years)} have fewer than {min_samples} observed, historical, or future values."
                )
            }
            window_result <- apply_window(
                month = month,
                block = block,
                observed_rows = observed_rows,
                historical_rows = historical_rows,
                future_rows = future_window_rows,
                output_rows = output_rows,
                ...
            )
            output_positions <- match(output_rows, future_window_rows)
            adjusted[output_rows] <- window_result$value[output_positions]
            record_index <- record_index + 1L
            records[[record_index]] <- window_result$record
        }
    }
    if (anyNA(adjusted)) {
        cli::cli_abort(
            "{method_label} did not assign every future-model daily row exactly once."
        )
    }
    records <- records[seq_len(record_index)]
    bounded_result <- signal__bound_values(adjusted, bounds)
    list(
        value = bounded_result$value,
        diagnostics = signal__block_window_diagnostics(
            records,
            bounded_result$clipped
        )
    )
}
# }}}

# Validate one role's canonical daily or sub-daily table, temporarily masking
# permitted NA values only during structural validation so the original missing
# mask reaches the method kernel intact.
# signal__validate_role_table {{{
signal__validate_role_table <- function(
    data,
    role,
    method,
    frequency,
    time_step_seconds,
    allow_missing
) {
    is_daily <- identical(frequency, "day")
    if (!is.data.frame(data)) {
        table_label <- if (is_daily) "daily" else "sub-daily"
        cli::cli_abort(
            "{method} role {.val {role}} must be a canonical {table_label} data frame."
        )
    }
    out <- as.data.frame(data, stringsAsFactors = FALSE)
    if (!"value" %in% names(out) || !is.numeric(out[["value"]])) {
        cli::cli_abort(
            "{method} role {.val {role}} must contain a numeric `value` column."
        )
    }
    has_missing <- anyNA(out[["value"]])
    if (has_missing && !allow_missing) {
        cli::cli_abort(
            "{method} role {.val {role}} contains missing values."
        )
    }
    missing <- if (has_missing) is.na(out[["value"]]) else NULL
    non_missing <- if (has_missing) out[["value"]][!missing] else out[["value"]]
    if (any(!is.finite(non_missing))) {
        cli::cli_abort(
            "{method} role {.val {role}} contains non-finite values."
        )
    }
    if (has_missing) {
        out[["value"]][missing] <- 0
    }
    checked <- if (is_daily) {
        bias__daily_table(out, role)
    } else {
        bias__subdaily_table(
            out,
            frequency = frequency,
            time_step_seconds = time_step_seconds,
            name = role
        )
    }
    if (has_missing) {
        checked[["value"]][missing] <- NA_real_
    }
    checked
}
# }}}

# Validate the three role-addressable daily or sub-daily inputs shared by
# bias-adjustment kernels without pairing dates across independent CF calendars.
# signal__validate_three_role_inputs {{{
signal__validate_three_role_inputs <- function(
    inputs,
    variable,
    method,
    frequency = "day",
    time_step_seconds = 86400,
    allow_missing = FALSE,
    min_value = -Inf,
    min_value_message = NULL
) {
    checkmate::assert_string(variable, min.chars = 1L)
    checkmate::assert_string(method, min.chars = 1L)
    checkmate::assert_string(frequency, min.chars = 1L)
    checkmate::assert_number(time_step_seconds, lower = 0, finite = TRUE)
    checkmate::assert_flag(allow_missing)
    checkmate::assert_number(min_value)
    checkmate::assert_string(min_value_message, min.chars = 1L, null.ok = TRUE)

    roles <- SIGNAL_THREE_INPUT_ROLES
    if (!is.list(inputs) || !identical(sort(names(inputs)), sort(roles))) {
        cli::cli_abort(
            "{method} requires observed, historical-model, and future-model role payloads."
        )
    }
    series <- lapply(roles, function(role) {
        signal__validate_role_table(
            inputs[[role]],
            role = role,
            method = method,
            frequency = frequency,
            time_step_seconds = time_step_seconds,
            allow_missing = allow_missing
        )
    })
    names(series) <- roles
    for (role in roles) {
        role_variables <- unique(series[[role]][["variable_id"]])
        if (!identical(role_variables, variable)) {
            cli::cli_abort(
                "{method} role {.val {role}} must contain only variable {.val {variable}}."
            )
        }
        if (length(unique(series[[role]][["cf_calendar"]])) != 1L) {
            cli::cli_abort(
                "{method} role {.val {role}} must contain one native calendar per signal group."
            )
        }
    }
    units <- vapply(
        series,
        function(data) unique(data[["units"]]),
        character(1L)
    )
    if (length(unique(units)) != 1L) {
        cli::cli_abort(
            "{method} inputs for {.val {variable}} must use identical units."
        )
    }
    if (
        is.finite(min_value) &&
            any(vapply(
                series,
                function(data) {
                    any(data[["value"]] < min_value, na.rm = TRUE)
                },
                logical(1L)
            ))
    ) {
        if (!is.null(min_value_message)) {
            cli::cli_abort(min_value_message)
        }
        if (identical(as.numeric(min_value), 0)) {
            cli::cli_abort("{method} requires non-negative input values.")
        }
        cli::cli_abort(
            "{method} inputs for {.val {variable}} contain values below the declared lower bound."
        )
    }
    series
}
# }}}

# Construct a standard three-role daily or sub-daily signal component, wiring
# its role requirements and adjusted-series result validator uniformly.
# signal__three_role_component {{{
signal__three_role_component <- function(
    name,
    label,
    variables,
    profiles,
    apply_group,
    validate_options,
    method_label,
    output_role = "model_future",
    frequency = "day",
    time_step_seconds = 86400,
    require_frequencies = frequency,
    stochastic = FALSE,
    input_kinds = if (identical(frequency, "day")) {
        "calendar_indexed_daily_series"
    } else {
        "calendar_indexed_subdaily_series"
    },
    output_kinds = if (identical(frequency, "day")) {
        "daily_adjusted_series"
    } else {
        "subdaily_adjusted_series"
    },
    temporal_message = NULL,
    metadata = list()
) {
    checkmate::assert_character(
        variables,
        min.len = 1L,
        any.missing = FALSE,
        unique = TRUE
    )
    checkmate::assert_function(apply_group)
    checkmate::assert_function(validate_options)
    checkmate::assert_string(method_label, min.chars = 1L)
    checkmate::assert_choice(output_role, WEATHER_INPUT_ROLES)
    checkmate::assert_string(frequency, min.chars = 1L)
    checkmate::assert_number(time_step_seconds, lower = 0, finite = TRUE)
    checkmate::assert_character(require_frequencies, any.missing = FALSE)

    is_daily <- identical(frequency, "day")
    result_class <- if (is_daily) {
        DailyAdjustedSeries
    } else {
        SubdailyAdjustedSeries
    }
    result_class_label <- if (is_daily) {
        "DailyAdjustedSeries"
    } else {
        "SubdailyAdjustedSeries"
    }
    validate_result <- function(value, inputs, key) {
        signal__validate_adjusted_result(
            value,
            result_class,
            result_class_label,
            output_role,
            method_label,
            frequency = if (is_daily) NULL else frequency,
            time_step_seconds = if (is_daily) NULL else time_step_seconds,
            temporal_message = temporal_message
        )
    }

    requirements <- signal__three_role_requirements(
        as.list(variables),
        frequencies = require_frequencies
    )
    signal__component(
        name = name,
        label = label,
        required_inputs = requirements,
        input_kinds = input_kinds,
        output_kinds = output_kinds,
        scopes = "univariate",
        stochastic = stochastic,
        profiles = profiles,
        apply_group = apply_group,
        operations = list(
            validate_options = validate_options,
            validate_result = validate_result
        ),
        metadata = metadata
    )
}
# }}}

# Merge per-variable setting overrides onto a base template while preserving
# exact key order and explicit NULL entries for every signal profile.
# signal__profile_settings {{{
signal__profile_settings <- function(base, overrides_by_variable) {
    checkmate::assert_list(base, min.len = 1L, names = "unique")
    checkmate::assert_list(
        overrides_by_variable,
        min.len = 1L,
        names = "unique"
    )
    lapply(overrides_by_variable, function(overrides) {
        out <- base
        for (nm in names(overrides)) {
            out[nm] <- list(overrides[[nm]])
        }
        out
    })
}
# }}}

# Count duplicate adjacent values in a pre-sorted finite numeric vector.
# signal__sorted_ties {{{
signal__sorted_ties <- function(sorted_values) {
    n <- length(sorted_values)
    if (n <= 1L) {
        return(0L)
    }
    sum(sorted_values[-1L] == sorted_values[-n])
}
# }}}

# Pre-sort one role's values with its annual phases (and optional years) plus
# unique-phase lookup indices for repeated circular phase-window slicing.
# signal__phase_index {{{
signal__phase_index <- function(values, phase, is_full_cycle, years = NULL) {
    ord <- collapse::radixorder(values)
    s_val <- values[ord]
    s_phase <- phase[ord]
    s_years <- if (is.null(years)) NULL else years[ord]
    if (is_full_cycle) {
        return(list(values = s_val, years = s_years, full_cycle = TRUE))
    }
    u_phase <- collapse::funique(s_phase)
    list(
        values = s_val,
        years = s_years,
        u_phase = u_phase,
        phase_id = collapse::fmatch(s_phase, u_phase),
        full_cycle = FALSE
    )
}
# }}}

# Group future row indices by unique annual phase (or one group for full-cycle
# windows) so circular seasonal windows are evaluated once per distinct phase.
# signal__phase_groups {{{
signal__phase_groups <- function(future_phase, is_full_cycle) {
    n <- length(future_phase)
    if (is_full_cycle) {
        return(list(
            groups = list(seq_len(n)),
            unique_phases = future_phase[[1L]]
        ))
    }
    grp <- collapse::GRP(
        future_phase,
        sort = FALSE,
        return.groups = TRUE,
        return.order = FALSE
    )
    list(
        groups = collapse::gsplit(seq_len(n), grp, use.g.names = FALSE),
        unique_phases = grp$groups[[1L]]
    )
}
# }}}

# Return the circular-window boolean mask for a pre-indexed role at one phase.
# signal__phase_mask {{{
signal__phase_mask <- function(index, center_phase, half_width_tol) {
    (daily__phase_distance(index$u_phase, center_phase) <= half_width_tol)[
        index$phase_id
    ]
}
# }}}

# Validate and normalize a one-variable bias-correction settings record from a
# declarative field schema plus optional window and cross-field checks.
# signal__resolve_method_settings {{{
signal__resolve_method_settings <- function(
    settings,
    schema,
    method_label,
    future_block_window = FALSE,
    daily_windows = character(),
    check_fn = NULL
) {
    checkmate::assert_list(schema, min.len = 1L, names = "unique")
    checkmate::assert_string(method_label, min.chars = 1L)
    checkmate::assert_flag(future_block_window)
    checkmate::assert_character(daily_windows, any.missing = FALSE)
    if (!is.null(check_fn)) {
        checkmate::assert_function(check_fn)
    }

    expected <- names(schema)
    resolved <- signal__resolve_settings(settings, expected, method_label)
    if (future_block_window) {
        resolved <- signal__validate_future_block_window(resolved)
    }

    for (name in expected) {
        spec <- schema[[name]]
        if (is.character(spec)) {
            spec <- list(type = spec)
        }
        type <- spec$type
        if (identical(type, "future_window")) {
            next
        }
        value <- resolved[[name]]
        var_name <- paste0("resolved$", name)
        switch(
            type,
            choice = checkmate::assert_choice(
                value,
                spec$choices,
                .var.name = var_name
            ),
            integer = {
                resolved[[name]] <- signal__integer_setting(
                    value,
                    name,
                    lower = if (is.null(spec$lower)) -Inf else spec$lower,
                    upper = if (is.null(spec$upper)) Inf else spec$upper
                )
            },
            positive_number = {
                resolved[[name]] <- signal__positive_number(
                    value,
                    name,
                    upper = if (is.null(spec$upper)) Inf else spec$upper,
                    strict_upper = isTRUE(spec$strict_upper),
                    message = spec$message
                )
            },
            number = checkmate::assert_number(
                value,
                lower = if (is.null(spec$lower)) -Inf else spec$lower,
                upper = if (is.null(spec$upper)) Inf else spec$upper,
                finite = if (is.null(spec$finite)) TRUE else spec$finite,
                null.ok = isTRUE(spec$null_ok),
                .var.name = var_name
            ),
            flag = checkmate::assert_flag(value, .var.name = var_name),
            bounds = signal__ordered_bounds(
                value,
                if (is.null(spec$message)) {
                    sprintf(
                        "%s bounds must be ordered from lower to upper.",
                        method_label
                    )
                } else {
                    spec$message
                },
                strict = isTRUE(spec$strict)
            ),
            random_seed = {
                resolved[[name]] <- signal__random_seed(value)
            },
            cli::cli_abort("Unsupported setting schema type {.val {type}}.")
        )
    }

    for (window_field in daily_windows) {
        daily__window_spec(
            resolved[[window_field]],
            resolved$target_year_days
        )
    }
    if (!is.null(check_fn)) {
        checked <- check_fn(resolved)
        if (!is.null(checked)) {
            resolved <- checked
        }
    }
    resolved
}
# }}}

# Prepare per-role value vectors for precipitation preprocessing: pass-through
# when inactive, deterministic sub-threshold randomization (CDF-t SSR or QDM
# censoring), or zero-point-mass censoring (EDCDF mixed-Gamma).
# signal__prepare_values {{{
signal__prepare_values <- function(
    series,
    resolved,
    mode = c("randomize", "zero"),
    active_model,
    threshold_field,
    count_field,
    inclusive = TRUE,
    key = NULL,
    variable = NULL,
    threshold_first = FALSE
) {
    mode <- match.arg(mode)
    if (!identical(resolved$distribution_model, active_model)) {
        return(list(
            values = lapply(series, `[[`, "value"),
            precipitation = NULL
        ))
    }
    threshold <- resolved[[threshold_field]]
    if (identical(mode, "zero")) {
        values <- lapply(series, `[[`, "value")
        is_dry <- function(value) {
            if (inclusive) value <= threshold else value < threshold
        }
        counts <- vapply(values, function(v) sum(is_dry(v)), integer(1L))
        values <- lapply(values, function(v) {
            v[is_dry(v)] <- 0
            v
        })
        precipitation <- stats::setNames(
            list(threshold, counts),
            c(threshold_field, count_field)
        )
        return(list(values = values, precipitation = precipitation))
    }

    randomized <- signal__randomize_threshold_values(
        series,
        resolved$random_seed,
        key,
        variable,
        threshold,
        inclusive = inclusive
    )
    common <- stats::setNames(
        list(
            randomized$counts,
            resolved$random_seed,
            randomized$seeds,
            "park_miller_16807"
        ),
        c(count_field, "random_seed", "effective_seeds", "random_generator")
    )
    threshold_entry <- stats::setNames(list(threshold), threshold_field)
    precipitation <- if (threshold_first) {
        c(threshold_entry, common)
    } else {
        c(common, threshold_entry)
    }
    list(values = randomized$values, precipitation = precipitation)
}
# }}}

# Build a min_value_fn that enforces non-negative inputs whenever one resolved
# setting equals a declared mode (e.g., multiplicative or precipitation).
# signal__nonnegative_when {{{
signal__nonnegative_when <- function(field, value, message) {
    force(field)
    force(value)
    force(message)
    function(resolved, variable) {
        if (identical(resolved[[field]], value)) {
            list(min_value = 0, message = message)
        } else {
            list(min_value = -Inf, message = NULL)
        }
    }
}
# }}}

# Build a complete three-role bias-correction component from one declarative
# method specification, owning the six-step group lifecycle (settings
# resolution, variable extraction, input validation, kernel invocation,
# output assignment, and provenance/AdjustedWeatherSeries assembly).
# signal__bias_method_component {{{
signal__bias_method_component <- function(
    name,
    label,
    method_id,
    method_label,
    transformation,
    variables,
    profiles,
    references,
    settings_fn,
    adjust_fn,
    output_role = "model_future",
    frequency = "day",
    time_step_seconds = 86400,
    require_frequencies = frequency,
    stochastic = FALSE,
    input_kinds = if (identical(frequency, "day")) {
        "calendar_indexed_daily_series"
    } else {
        "calendar_indexed_subdaily_series"
    },
    output_kinds = if (identical(frequency, "day")) {
        "daily_adjusted_series"
    } else {
        "subdaily_adjusted_series"
    },
    temporal_message = NULL,
    min_value_fn = NULL,
    allow_missing_fn = NULL,
    variable_metadata_fn = NULL,
    provenance = list(),
    provenance_fn = NULL,
    metadata = list()
) {
    checkmate::assert_string(method_id, min.chars = 1L)
    checkmate::assert_string(transformation, min.chars = 1L)
    checkmate::assert_function(settings_fn)
    checkmate::assert_function(adjust_fn)

    apply_group <- function(inputs, settings, key) {
        resolved <- settings_fn(settings)
        variable <- names(settings)[[1L]]
        min_spec <- if (is.function(min_value_fn)) {
            min_value_fn(resolved, variable)
        } else {
            list(min_value = -Inf, message = NULL)
        }
        allow_missing <- if (is.function(allow_missing_fn)) {
            isTRUE(allow_missing_fn(resolved))
        } else {
            FALSE
        }
        series <- signal__validate_three_role_inputs(
            inputs,
            variable = variable,
            method = method_label,
            frequency = frequency,
            time_step_seconds = time_step_seconds,
            allow_missing = allow_missing,
            min_value = min_spec$min_value,
            min_value_message = min_spec$message
        )
        mapped <- adjust_fn(series, resolved, key, variable)
        backbone <- series[[output_role]]
        backbone[["value"]] <- mapped$value

        variable_metadata <- if (is.function(variable_metadata_fn)) {
            variable_metadata_fn(backbone, variable, resolved)
        } else {
            NULL
        }
        extra_provenance <- if (is.function(provenance_fn)) {
            provenance_fn(resolved, key, variable, mapped)
        } else {
            list()
        }
        full_provenance <- c(
            list(method = method_id),
            provenance,
            list(
                references = references,
                group_key = key,
                output_backbone = output_role
            ),
            extra_provenance
        )
        if (!"diagnostics" %in% names(full_provenance)) {
            full_provenance$diagnostics <- mapped$diagnostics
        }

        bias__adjusted_series(
            backbone,
            frequency = frequency,
            time_step_seconds = time_step_seconds,
            output_role = output_role,
            transformation = transformation,
            variable_metadata = variable_metadata,
            settings = resolved,
            provenance = full_provenance
        )
    }

    signal__three_role_component(
        name = name,
        label = label,
        variables = variables,
        profiles = profiles,
        apply_group = apply_group,
        validate_options = settings_fn,
        method_label = method_label,
        output_role = output_role,
        frequency = frequency,
        time_step_seconds = time_step_seconds,
        require_frequencies = require_frequencies,
        stochastic = stochastic,
        input_kinds = input_kinds,
        output_kinds = output_kinds,
        temporal_message = temporal_message,
        metadata = metadata
    )
}
# }}}

# Resolve the monthly mean-change settings shared by Linear Scaling and Delta
# Change while keeping method names in user-facing diagnostics.
# bias__mean_change_settings {{{
bias__mean_change_settings <- function(settings, method) {
    signal__resolve_method_settings(
        settings,
        schema = list(
            transformation = list(
                type = "choice",
                choices = c("additive", "multiplicative")
            ),
            bounds = "bounds",
            zero_tolerance = list(type = "number", lower = 0)
        ),
        method_label = method
    )
}
# }}}

# Build the published monthly mean-change profiles shared by Linear Scaling
# and Delta Change, recording fixed grouping and statistic conventions in
# profile metadata rather than mutable user settings.
# bias__mean_change_profiles {{{
bias__mean_change_profiles <- function(method_id, output_role, references) {
    checkmate::assert_string(method_id, min.chars = 1L)
    checkmate::assert_choice(output_role, WEATHER_INPUT_ROLES)
    temperature_settings <- list(
        transformation = "additive",
        bounds = c(-Inf, Inf),
        zero_tolerance = 0
    )
    precipitation_settings <- list(
        transformation = "multiplicative",
        bounds = c(0, Inf),
        zero_tolerance = sqrt(.Machine$double.eps)
    )
    settings_by_variable <- list(
        tas = temperature_settings,
        tasmin = temperature_settings,
        tasmax = temperature_settings,
        pr = precipitation_settings
    )
    signal__build_profiles(
        settings_by_variable = settings_by_variable,
        published_variables = names(settings_by_variable),
        references = references,
        method = method_id,
        output_role = output_role,
        evidence_mode = "all_published",
        metadata_fn = function(variable, published) {
            list(
                grouping = "calendar_month",
                statistic = "mean"
            )
        }
    )
}
# }}}

# Calculate one native-calendar monthly mean per role for the months present
# in the method's declared output backbone.
# bias__mean_change_monthly_means {{{
bias__mean_change_monthly_means <- function(
    series,
    output_role,
    method
) {
    output_months <- sort(unique(series[[output_role]][["cf_month"]]))
    monthly <- lapply(series, function(data) {
        means <- tapply(
            data[["value"]],
            data[["cf_month"]],
            mean
        )
        values <- unname(means[as.character(output_months)])
        if (anyNA(values)) {
            cli::cli_abort(
                "{method} inputs do not cover every output calendar month."
            )
        }
        values
    })
    data.frame(
        cf_month = output_months,
        observed_mean = monthly$observed_reference,
        historical_mean = monthly$model_historical,
        future_mean = monthly$model_future
    )
}
# }}}

# Apply the published monthly additive or multiplicative mean-change equation
# shared by Linear Scaling and Delta Change while preserving each method's
# output backbone, transfer numerator, and provenance field names.
# bias__mean_change_apply_group {{{
bias__mean_change_apply_group <- function(
    inputs,
    settings,
    key,
    method_id,
    method_label,
    output_role,
    numerator_column,
    delta_column,
    provenance_key,
    references
) {
    resolved <- bias__mean_change_settings(settings, method_label)
    variable <- names(settings)[[1L]]
    is_multiplicative <- identical(resolved$transformation, "multiplicative")
    series <- signal__validate_three_role_inputs(
        inputs,
        variable = variable,
        method = method_label,
        min_value = if (is_multiplicative) 0 else -Inf,
        min_value_message = if (is_multiplicative) {
            sprintf(
                "Multiplicative %s requires non-negative input values.",
                method_label
            )
        } else {
            NULL
        }
    )
    monthly <- bias__mean_change_monthly_means(
        series,
        output_role,
        method_label
    )

    if (identical(resolved$transformation, "additive")) {
        monthly[[delta_column]] <-
            monthly[[numerator_column]] - monthly$historical_mean
    } else {
        denominator_zero <- abs(monthly$historical_mean) <=
            resolved$zero_tolerance
        if (any(denominator_zero)) {
            cli::cli_abort(
                "Multiplicative {method_label} is undefined because the historical monthly mean is zero for month(s) {.val {monthly$cf_month[denominator_zero]}}."
            )
        }
        monthly[[delta_column]] <-
            monthly[[numerator_column]] / monthly$historical_mean
    }

    backbone <- series[[output_role]]
    delta <- monthly[[delta_column]][
        match(backbone[["cf_month"]], monthly$cf_month)
    ]
    adjusted <- if (identical(resolved$transformation, "additive")) {
        backbone[["value"]] + delta
    } else {
        backbone[["value"]] * delta
    }
    bounded_result <- signal__bound_values(adjusted, resolved$bounds)
    backbone[["value"]] <- bounded_result$value

    provenance <- list(
        method = method_id,
        grouping = "calendar_month",
        statistic = "mean",
        references = references,
        group_key = key
    )
    provenance[[provenance_key]] <- monthly
    provenance$clipped_values <- bounded_result$clipped

    bias__adjusted_series(
        backbone,
        output_role = output_role,
        transformation = resolved$transformation,
        settings = resolved,
        provenance = provenance
    )
}
# }}}

# Delta Change defaults follow the published monthly additive-temperature and
# multiplicative-precipitation change-factor formulation.
BIAS_DELTA_CHANGE_REFERENCES <- c(
    "https://doi.org/10.5194/hess-16-4343-2012"
)

# Validate and normalize Delta Change settings through the same method
# contract used immediately before the numerical kernel.
# bias__delta_change_settings {{{
bias__delta_change_settings <- function(settings) {
    bias__mean_change_settings(settings, "Delta Change")
}
# }}}

# Define published Delta Change defaults for additive temperature changes and
# multiplicative precipitation changes on the observed-reference backbone.
# bias__delta_change_profiles {{{
bias__delta_change_profiles <- function() {
    bias__mean_change_profiles(
        method_id = "delta_change",
        output_role = "observed_reference",
        references = BIAS_DELTA_CHANGE_REFERENCES
    )
}
# }}}

# Apply published monthly Delta Change equations to the observed daily series
# and retain that series as the typed temporal backbone of the result.
# bias__delta_change_apply_group {{{
bias__delta_change_apply_group <- function(inputs, settings, key) {
    bias__mean_change_apply_group(
        inputs = inputs,
        settings = settings,
        key = key,
        method_id = "delta_change",
        method_label = "Delta Change",
        output_role = "observed_reference",
        numerator_column = "future_mean",
        delta_column = "change",
        provenance_key = "monthly_changes",
        references = BIAS_DELTA_CHANGE_REFERENCES
    )
}
# }}}

# Construct the package-native Delta Change signal with explicit three-role
# inputs and an observed-reference daily output.
# bias__delta_change_component {{{
bias__delta_change_component <- function() {
    signal__three_role_component(
        name = "delta_change_daily",
        label = "Daily Delta Change",
        variables = c("tas", "tasmin", "tasmax", "pr"),
        profiles = bias__delta_change_profiles(),
        apply_group = bias__delta_change_apply_group,
        validate_options = bias__delta_change_settings,
        method_label = "Delta Change",
        output_role = "observed_reference",
        metadata = list(
            method_family = "bias_adjustment",
            output_contract = "daily_adjusted_series",
            grouping = "calendar_month",
            statistic = "mean",
            references = BIAS_DELTA_CHANGE_REFERENCES
        )
    )
}
# }}}

# Register Delta Change once so it is discoverable alongside Linear Scaling
# through the process-local component registry.
# bias__register_delta_change_component {{{
bias__register_delta_change_component <- function() {
    component__register_builtin(bias__delta_change_component())
    invisible(NULL)
}
# }}}

# Linear Scaling defaults cite the review in which the monthly additive
# temperature and multiplicative precipitation transformations are defined.
BIAS_LINEAR_SCALING_REFERENCES <- c(
    "https://doi.org/10.1016/j.jhydrol.2012.05.052"
)

# Validate and normalize Linear Scaling settings through the same method
# contract used immediately before the numerical kernel.
# bias__linear_scaling_settings {{{
bias__linear_scaling_settings <- function(settings) {
    bias__mean_change_settings(settings, "Linear Scaling")
}
# }}}

# Define the published monthly-mean defaults separately for temperature and
# precipitation while retaining their evidence and source in signal profiles.
# bias__linear_scaling_profiles {{{
bias__linear_scaling_profiles <- function() {
    bias__mean_change_profiles(
        method_id = "linear_scaling",
        output_role = "model_future",
        references = BIAS_LINEAR_SCALING_REFERENCES
    )
}
# }}}

# Apply the published monthly additive or multiplicative Linear Scaling
# equation and return a typed daily model-future series.
# bias__linear_scaling_apply_group {{{
bias__linear_scaling_apply_group <- function(inputs, settings, key) {
    bias__mean_change_apply_group(
        inputs = inputs,
        settings = settings,
        key = key,
        method_id = "linear_scaling",
        method_label = "Linear Scaling",
        output_role = "model_future",
        numerator_column = "observed_mean",
        delta_column = "correction",
        provenance_key = "monthly_corrections",
        references = BIAS_LINEAR_SCALING_REFERENCES
    )
}
# }}}

# Construct the package-native Linear Scaling signal component with three
# explicit input roles and alternative supported univariate variables.
# bias__linear_scaling_component {{{
bias__linear_scaling_component <- function() {
    signal__three_role_component(
        name = "linear_scaling_daily",
        label = "Daily Linear Scaling",
        variables = c("tas", "tasmin", "tasmax", "pr"),
        profiles = bias__linear_scaling_profiles(),
        apply_group = bias__linear_scaling_apply_group,
        validate_options = bias__linear_scaling_settings,
        method_label = "Linear Scaling",
        output_role = "model_future",
        metadata = list(
            method_family = "bias_adjustment",
            output_contract = "daily_adjusted_series",
            grouping = "calendar_month",
            statistic = "mean",
            references = BIAS_LINEAR_SCALING_REFERENCES
        )
    )
}
# }}}

# Register the Linear Scaling signal component once so it is discoverable
# through the same process-local component registry as complete recipes.
# bias__register_linear_scaling_component {{{
bias__register_linear_scaling_component <- function() {
    component__register_builtin(bias__linear_scaling_component())
    invisible(NULL)
}
# }}}

# vim: fdm=marker :
