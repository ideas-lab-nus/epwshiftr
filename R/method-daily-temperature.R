# Daily temperature targets and constrained projection
# Validate a non-empty tabular input, its required columns, and that grouping
# keys do not collide with reserved input or output columns.
# daily__assert_table {{{
daily__assert_table <- function(
    data,
    name,
    required,
    by = character(),
    reserved_by = character(),
    reserved_label = "reserved"
) {
    checkmate::assert_data_frame(data)
    checkmate::assert_string(name, min.chars = 1L)
    checkmate::assert_character(by, any.missing = FALSE, unique = TRUE)

    if (!nrow(data)) {
        cli::cli_abort("{.arg {name}} must contain at least one observation.")
    }
    if (collapse::any_duplicated(names(data))) {
        cli::cli_abort("{.arg {name}} must have unique column names.")
    }

    missing <- setdiff(required, names(data))
    if (length(missing)) {
        cli::cli_abort(
            "{.arg {name}} is missing required column{?s}: {.val {missing}}."
        )
    }

    reserved <- intersect(by, reserved_by)
    if (length(reserved)) {
        cli::cli_abort(
            "{.arg by} cannot use {reserved_label} column{?s}: {.val {reserved}}."
        )
    }
    invisible(NULL)
}
# }}}

# Validate one long-form daily temperature source before climatology estimation.
# Only tas, tasmax, and tasmin participate; unrelated variables are left out.
# daily__temperature_source {{{
daily__temperature_source <- function(data, name, by) {
    daily__assert_table(
        data,
        name = name,
        required = unique(c("variable_id", "annual_phase", "value", by)),
        by = by,
        reserved_by = c(
            "variable_id",
            "annual_phase",
            "value",
            "target_day",
            "climatology",
            "n",
            ".daily_value",
            "future_mean",
            "future_minimum",
            "future_maximum",
            "historical_mean",
            "historical_minimum",
            "historical_maximum",
            "n_future_mean",
            "n_future_minimum",
            "n_future_maximum",
            "n_historical_mean",
            "n_historical_minimum",
            "n_historical_maximum",
            "mean_delta",
            "minimum_delta",
            "maximum_delta",
            "dtr_delta",
            "dtr_status"
        ),
        reserved_label = "temperature input or output"
    )

    checkmate::assert_character(
        data[["variable_id"]],
        any.missing = FALSE,
        min.len = 1L,
        .var.name = sprintf("%s[['variable_id']]", name)
    )
    annual_phase <- daily__check_phase(
        data[["annual_phase"]],
        sprintf("%s[['annual_phase']]", name)
    )
    checkmate::assert_numeric(
        data[["value"]],
        finite = TRUE,
        any.missing = TRUE,
        .var.name = sprintf("%s[['value']]", name)
    )

    # Filter target temperature variables before copying so unrelated variables
    # are never duplicated in memory. Retain optional year/time columns when
    # present so weighted or custom multi-year climate aggregators can inspect
    # calendar years.
    keep_idx <- data[["variable_id"]] %iin% c("tas", "tasmax", "tasmin")
    extra_cols <- intersect(c("cf_year", "year", "time"), names(data))
    source <- data.table::as.data.table(collapse::ss(
        data,
        keep_idx,
        unique(c(by, "variable_id", "annual_phase", "value", extra_cols)),
        check = FALSE
    ))
    data.table::set(source, j = "annual_phase", value = annual_phase[keep_idx])
    data.table::set(source, j = "value", value = as.numeric(source[["value"]]))
    if (!collapse::anyv(source[["variable_id"]], "tas")) {
        cli::cli_abort("{.arg {name}} must contain {.val tas} observations.")
    }

    source[]
}
# }}}

# Estimate one common-grid climatology for every available temperature variable.
# daily__temperature_climatology {{{
daily__temperature_climatology <- function(
    data,
    by,
    window_days,
    target_year_days,
    climate_aggregate = NULL
) {
    agg_spec <- climate_agg__normalize(climate_aggregate)
    out <- daily__climatology(
        data,
        value = "value",
        by = c(by, "variable_id"),
        window_days = window_days,
        target_year_days = target_year_days,
        climate_aggregate = agg_spec
    )
    if (!climate_agg__is_default_mean(agg_spec)) {
        attr(out, "climate_aggregate_id") <- agg_spec@id
    }
    out
}
# }}}

# Select one temperature metric from a long climatology and give its value and
# sample-count columns source-specific names for deterministic joins.
# daily__temperature_metric {{{
daily__temperature_metric <- function(
    climatology,
    variable,
    by,
    source,
    metric
) {
    keys <- c(by, "target_day", "annual_phase")
    keep_idx <- collapse::whichv(climatology[["variable_id"]], variable)
    out <- data.table::as.data.table(collapse::ss(
        climatology,
        keep_idx,
        c(keys, "climatology", "n"),
        check = FALSE
    ))
    data.table::setnames(
        out,
        c("climatology", "n"),
        c(
            sprintf("%s_%s", source, metric),
            sprintf("n_%s_%s", source, metric)
        )
    )
    out[]
}
# }}}

# Convert one source's tas/tasmax/tasmin climatologies into one row per target
# day. The tas grid is authoritative; optional extrema are left-joined to it.
# daily__temperature_wide {{{
daily__temperature_wide <- function(climatology, by, source) {
    keys <- c(by, "target_day", "annual_phase")
    out <- daily__temperature_metric(
        climatology,
        "tas",
        by,
        source,
        "mean"
    )
    for (spec in list(
        c(variable_id = "tasmin", metric = "minimum"),
        c(variable_id = "tasmax", metric = "maximum")
    )) {
        metric <- daily__temperature_metric(
            climatology,
            unname(spec[["variable_id"]]),
            by,
            source,
            unname(spec[["metric"]])
        )
        if (nrow(metric)) {
            out <- collapse::join(
                out,
                metric,
                on = keys,
                how = "left",
                multiple = FALSE,
                sort = FALSE,
                verbose = 0L,
                overid = 2L
            )
        } else {
            value_name <- sprintf("%s_%s", source, spec[["metric"]])
            count_name <- sprintf("n_%s_%s", source, spec[["metric"]])
            data.table::set(out, j = value_name, value = NA_real_)
            data.table::set(out, j = count_name, value = NA_integer_)
        }
    }
    agg_id <- attr(climatology, "climate_aggregate_id")
    if (!is.null(agg_id)) {
        mean_col <- sprintf("%s_mean", source)
        min_col <- sprintf("%s_minimum", source)
        max_col <- sprintf("%s_maximum", source)
        repaired <- climate_agg__repair_temp_order(
            out[[mean_col]],
            out[[min_col]],
            out[[max_col]]
        )
        if (repaired$n_repaired > 0L) {
            cli::cli_warn(
                sprintf(
                    "Non-linear climate aggregation (%s) inverted tasmin <= tas <= tasmax on %d %s daily climatology day(s); clamped inverted extrema to tas.",
                    agg_id,
                    repaired$n_repaired,
                    source
                ),
                class = "epwshiftr_climate_aggregate_temp_order_repaired"
            )
            data.table::set(out, j = min_col, value = repaired$tasmin)
            data.table::set(out, j = max_col, value = repaired$tasmax)
        }
    }
    out[]
}
# }}}

# Calculate daily temperature deltas from future and historical climatologies
# that have already been mapped onto the same calendar-neutral target grid.
# daily__temperature_target_changes {{{
daily__temperature_target_changes <- function(
    future_climatology,
    historical_climatology,
    by = character()
) {
    checkmate::assert_character(by, any.missing = FALSE, unique = TRUE)
    future_wide <- daily__temperature_wide(
        future_climatology,
        by,
        "future"
    )
    historical_wide <- daily__temperature_wide(
        historical_climatology,
        by,
        "historical"
    )

    keys <- c(by, "target_day", "annual_phase")
    targets <- collapse::join(
        future_wide,
        historical_wide,
        on = keys,
        how = "full",
        multiple = FALSE,
        sort = FALSE,
        verbose = 0L,
        overid = 2L
    )
    missing_mean <- (!is.finite(targets[["future_mean"]]) |
        !is.finite(targets[["historical_mean"]]) |
        targets[["n_future_mean"]] < 1L |
        targets[["n_historical_mean"]] < 1L)
    if (any(missing_mean)) {
        cli::cli_abort(
            paste0(
                "Matching future and historical {.val tas} climatologies are ",
                "required for every target day and group."
            )
        )
    }

    extrema_columns <- c(
        "future_minimum",
        "future_maximum",
        "historical_minimum",
        "historical_maximum"
    )
    extrema_counts <- c(
        "n_future_minimum",
        "n_future_maximum",
        "n_historical_minimum",
        "n_historical_maximum"
    )
    complete_extrema <- Reduce(
        `&`,
        lapply(extrema_columns, function(column) {
            is.finite(targets[[column]])
        })
    ) &
        Reduce(
            `&`,
            lapply(extrema_counts, function(column) {
                !is.na(targets[[column]]) & targets[[column]] > 0L
            })
        )

    invalid_extrema <- complete_extrema &
        (targets[["future_maximum"]] < targets[["future_minimum"]] |
            targets[["historical_maximum"]] < targets[["historical_minimum"]])
    if (any(invalid_extrema)) {
        cli::cli_abort(
            paste0(
                "Daily temperature extrema must satisfy ",
                "{.val tasmax >= tasmin} for future and historical ",
                "climatologies."
            )
        )
    }

    # Mean temperature always has an additive target; extrema remain explicitly
    # unavailable until all four future/historical extrema series are present.
    data.table::set(
        targets,
        j = "mean_delta",
        value = as.numeric(
            targets[["future_mean"]] - targets[["historical_mean"]]
        )
    )
    for (column in c("minimum_delta", "maximum_delta", "dtr_delta")) {
        data.table::set(
            targets,
            j = column,
            value = rep.int(NA_real_, nrow(targets))
        )
    }
    data.table::set(
        targets,
        j = "dtr_status",
        value = rep.int("inherited_missing_extremes", nrow(targets))
    )

    # For complete extrema, DTR change is the future-minus-historical
    # difference between their independently estimated daily ranges.
    adjusted_rows <- which(complete_extrema)
    if (length(adjusted_rows)) {
        future_minimum <- targets[["future_minimum"]][adjusted_rows]
        future_maximum <- targets[["future_maximum"]][adjusted_rows]
        historical_minimum <- targets[["historical_minimum"]][adjusted_rows]
        historical_maximum <- targets[["historical_maximum"]][adjusted_rows]
        data.table::set(
            targets,
            i = adjusted_rows,
            j = "minimum_delta",
            value = as.numeric(future_minimum - historical_minimum)
        )
        data.table::set(
            targets,
            i = adjusted_rows,
            j = "maximum_delta",
            value = as.numeric(future_maximum - historical_maximum)
        )
        data.table::set(
            targets,
            i = adjusted_rows,
            j = "dtr_delta",
            value = as.numeric(
                (future_maximum - future_minimum) -
                    (historical_maximum - historical_minimum)
            )
        )
        data.table::set(
            targets,
            i = adjusted_rows,
            j = "dtr_status",
            value = "adjusted"
        )
    }

    ordered <- c(
        by,
        "target_day",
        "annual_phase",
        "mean_delta",
        "minimum_delta",
        "maximum_delta",
        "dtr_delta",
        "dtr_status",
        "n_future_mean",
        "n_historical_mean",
        "n_future_minimum",
        "n_historical_minimum",
        "n_future_maximum",
        "n_historical_maximum"
    )
    data.table::setcolorder(targets, ordered)
    data.table::setorderv(targets, c(by, "target_day"))
    targets[]
}
# }}}

# Construct a monotone normalized shape with fixed zero/one endpoints and the
# requested mean. A power family retains all ordering and extrema positions.
# daily__temperature_shape {{{
daily__temperature_shape <- function(normalized, target_mean, tolerance) {
    lower_mean <- mean(normalized == 1)
    upper_mean <- mean(normalized > 0)
    if (
        target_mean < lower_mean - tolerance ||
            target_mean > upper_mean + tolerance
    ) {
        cli::cli_abort(
            paste0(
                "The requested daily mean is infeasible while preserving all ",
                "template minimum and maximum positions."
            )
        )
    }

    # Exact boundary means require a monotone step; interior means use a smooth
    # power curve whose exponent is solved on the log scale.
    if (target_mean <= lower_mean + tolerance) {
        return(list(value = as.numeric(normalized == 1), exponent = Inf))
    }
    if (target_mean >= upper_mean - tolerance) {
        return(list(value = as.numeric(normalized > 0), exponent = 0))
    }
    if (abs(target_mean - mean(normalized)) <= tolerance) {
        return(list(value = normalized, exponent = 1))
    }

    objective <- function(log_exponent) {
        mean(normalized^exp(log_exponent)) - target_mean
    }
    log_exponent <- stats::uniroot(
        objective,
        interval = c(-40, 40),
        tol = min(tolerance, 1e-12)
    )$root
    exponent <- exp(log_exponent)
    list(value = normalized^exponent, exponent = exponent)
}
# }}}

# Project one finite hourly temperature vector onto requested daily statistics.
# Explicit shift fallbacks keep missing extrema and flat templates traceable.
# daily__project_temperature_day {{{
daily__project_temperature_day <- function(
    value,
    mean_delta,
    minimum_delta,
    maximum_delta,
    dtr_status,
    tolerance
) {
    baseline_mean <- mean(value)
    baseline_minimum <- min(value)
    baseline_maximum <- max(value)
    baseline_range <- baseline_maximum - baseline_minimum
    target_mean <- baseline_mean + mean_delta

    if (!identical(dtr_status, "adjusted")) {
        projected <- value + mean_delta
        return(list(
            value = projected,
            target_mean = target_mean,
            target_minimum = baseline_minimum + mean_delta,
            target_maximum = baseline_maximum + mean_delta,
            status = "shift_inherited_dtr",
            exponent = 1
        ))
    }
    if (!is.finite(minimum_delta) || !is.finite(maximum_delta)) {
        cli::cli_abort(
            "Adjusted DTR targets require finite minimum and maximum changes."
        )
    }

    target_minimum <- baseline_minimum + minimum_delta
    target_maximum <- baseline_maximum + maximum_delta
    target_range <- target_maximum - target_minimum
    if (target_range < -tolerance) {
        cli::cli_abort(
            "The requested daily maximum is lower than the requested daily minimum."
        )
    }
    if (
        target_mean < target_minimum - tolerance ||
            target_mean > target_maximum + tolerance
    ) {
        cli::cli_abort(
            "The requested daily mean must lie between the requested minimum and maximum."
        )
    }

    if (baseline_range <= tolerance) {
        projected <- value + mean_delta
        return(list(
            value = projected,
            target_mean = target_mean,
            target_minimum = target_minimum,
            target_maximum = target_maximum,
            status = "fallback_shift_flat_template",
            exponent = 1
        ))
    }
    if (target_range <= tolerance) {
        projected <- rep.int(target_mean, length(value))
        return(list(
            value = projected,
            target_mean = target_mean,
            target_minimum = target_minimum,
            target_maximum = target_maximum,
            status = "projected_collapsed_range",
            exponent = NA_real_
        ))
    }

    normalized <- (value - baseline_minimum) / baseline_range
    normalized_mean <- (target_mean - target_minimum) / target_range
    shape_tolerance <- tolerance / max(target_range, 1)
    shape <- daily__temperature_shape(
        normalized,
        normalized_mean,
        shape_tolerance
    )
    projected <- target_minimum + target_range * shape$value

    # Guard the numerical contract before any grouped result reaches a backend.
    closure_error <- max(
        abs(mean(projected) - target_mean),
        abs(min(projected) - target_minimum),
        abs(max(projected) - target_maximum)
    )
    if (!is.finite(closure_error) || closure_error > max(tolerance, 1e-9)) {
        cli::cli_abort(
            "Daily temperature projection failed its mean/minimum/maximum closure check."
        )
    }

    list(
        value = projected,
        target_mean = target_mean,
        target_minimum = target_minimum,
        target_maximum = target_maximum,
        status = "projected",
        exponent = shape$exponent
    )
}
# }}}

# Return cyclic previous values for annual boundary diagnostics. A single-day
# input has no meaningful adjacent-day boundary and therefore returns NA.
# daily__cyclic_previous {{{
daily__cyclic_previous <- function(value) {
    if (length(value) < 2L) {
        return(rep.int(NA_real_, length(value)))
    }
    c(value[[length(value)]], value[-length(value)])
}
# }}}

# Apply daily target changes to grouped 24-hour templates and expose closure and
# cyclic boundary diagnostics without mutating the caller's source rows.
# daily__project_temperature {{{
daily__project_temperature <- function(
    template,
    targets,
    value = "value",
    day = "target_day",
    hour = "hour",
    by = character(),
    tolerance = 1e-8,
    method = c("power", "btws")
) {
    checkmate::assert_string(value, min.chars = 1L)
    checkmate::assert_string(day, min.chars = 1L)
    checkmate::assert_string(hour, min.chars = 1L)
    checkmate::assert_number(tolerance, lower = 0, finite = TRUE)
    method <- match.arg(method)
    value_column <- value
    day_column <- day
    hour_column <- hour

    daily__assert_table(
        template,
        name = "template",
        required = unique(c(by, day_column, hour_column, value_column)),
        by = by,
        reserved_by = c(
            value_column,
            day_column,
            hour_column,
            "mean_delta",
            "minimum_delta",
            "maximum_delta",
            "dtr_status"
        ),
        reserved_label = "template, target, or output"
    )
    daily__assert_table(
        targets,
        name = "targets",
        required = unique(c(
            by,
            day_column,
            "mean_delta",
            "minimum_delta",
            "maximum_delta",
            "dtr_status"
        )),
        by = by
    )

    method_output_columns <- if (identical(method, "power")) {
        "shape_exponent"
    } else {
        c("btws_scale", "btws_m", "btws_n", "btws_fallback_reason")
    }
    projection_output_columns <- c(
        "temperature_projected",
        "target_mean",
        "target_minimum",
        "target_maximum",
        "projected_mean",
        "projected_minimum",
        "projected_maximum",
        "dtr_status",
        "projection_status",
        method_output_columns
    )
    target_drop_columns <- c(
        "mean_delta",
        "minimum_delta",
        "maximum_delta",
        "dtr_status",
        ".daily_target_found"
    )
    conflicts <- intersect(
        c(
            projection_output_columns,
            "boundary_jump",
            "boundary_jump_change",
            target_drop_columns,
            ".daily_row"
        ),
        names(template)
    )
    if (length(conflicts)) {
        cli::cli_abort(
            "{.arg template} already contains output column{?s}: {.val {conflicts}}."
        )
    }

    for (column in c(value_column, hour_column)) {
        checkmate::assert_numeric(
            template[[column]],
            finite = TRUE,
            any.missing = FALSE,
            .var.name = sprintf("template[['%s']]", column)
        )
    }
    checkmate::assert_integerish(
        template[[day_column]],
        lower = 1L,
        any.missing = FALSE,
        .var.name = sprintf("template[['%s']]", day_column)
    )
    checkmate::assert_numeric(
        targets[["mean_delta"]],
        finite = TRUE,
        any.missing = FALSE,
        .var.name = "targets[['mean_delta']]"
    )
    for (column in c("minimum_delta", "maximum_delta")) {
        checkmate::assert_numeric(
            targets[[column]],
            finite = TRUE,
            any.missing = TRUE,
            .var.name = sprintf("targets[['%s']]", column)
        )
    }
    checkmate::assert_integerish(
        targets[[day_column]],
        lower = 1L,
        any.missing = FALSE,
        .var.name = sprintf("targets[['%s']]", day_column)
    )
    checkmate::assert_character(
        targets[["dtr_status"]],
        any.missing = FALSE,
        .var.name = "targets[['dtr_status']]"
    )
    unknown_status <- setdiff(
        collapse::funique(targets[["dtr_status"]]),
        c("adjusted", "inherited_missing_extremes")
    )
    if (length(unknown_status)) {
        cli::cli_abort(
            "Unknown daily temperature DTR status value{?s}: {.val {unknown_status}}."
        )
    }

    keys <- c(by, day_column)
    target_work <- data.table::as.data.table(collapse::ss(
        targets,
        j = c(
            keys,
            "mean_delta",
            "minimum_delta",
            "maximum_delta",
            "dtr_status"
        ),
        check = FALSE
    ))
    if (
        collapse::any_duplicated(collapse::ss(
            target_work,
            j = keys,
            check = FALSE
        ))
    ) {
        cli::cli_abort(
            "{.arg targets} must contain one row per requested day and group."
        )
    }

    # Build one grouping over (by, day_column) and match daily targets once per
    # group, preserving template row order without repeated merges or sorts.
    out <- data.table::as.data.table(data.table::copy(template))
    n_rows <- nrow(out)
    original_columns <- names(template)
    day_grp <- collapse::GRP(out, keys, sort = FALSE)
    n_days <- day_grp[["N.groups"]]
    if (!collapse::allv(day_grp[["group.sizes"]], 24L)) {
        cli::cli_abort(
            "Each template day and group must contain exactly 24 unique hourly rows."
        )
    }

    day_groups <- data.table::as.data.table(data.table::copy(day_grp[[
        "groups"
    ]]))
    target_pos <- if (length(keys) == 1L) {
        collapse::fmatch(
            day_groups[[keys]],
            target_work[[keys]],
            nomatch = NA_integer_
        )
    } else {
        collapse::fmatch(
            unname(as.list(collapse::ss(day_groups, j = keys, check = FALSE))),
            unname(as.list(collapse::ss(target_work, j = keys, check = FALSE))),
            nomatch = NA_integer_,
            overid = 2L
        )
    }
    if (anyNA(target_pos)) {
        cli::cli_abort(
            "{.arg targets} does not cover every template day and group."
        )
    }

    day_indices <- collapse::gsplit(seq_len(n_rows), day_grp)
    val_all <- as.numeric(out[[value_column]])
    hr_all <- as.numeric(out[[hour_column]])
    mean_deltas <- target_work[["mean_delta"]][target_pos]
    min_deltas <- target_work[["minimum_delta"]][target_pos]
    max_deltas <- target_work[["maximum_delta"]][target_pos]
    dtr_statuses <- target_work[["dtr_status"]][target_pos]

    projector <- if (identical(method, "power")) {
        daily__project_temperature_day
    } else {
        btws__project_temperature_day
    }
    is_power <- identical(method, "power")

    out_projected <- numeric(n_rows)
    out_target_mean <- numeric(n_rows)
    out_target_min <- numeric(n_rows)
    out_target_max <- numeric(n_rows)
    out_proj_mean <- numeric(n_rows)
    out_proj_min <- numeric(n_rows)
    out_proj_max <- numeric(n_rows)
    out_dtr_status <- character(n_rows)
    out_proj_status <- character(n_rows)
    if (is_power) {
        out_exponent <- numeric(n_rows)
    } else {
        out_btws_scale <- numeric(n_rows)
        out_btws_m <- numeric(n_rows)
        out_btws_n <- numeric(n_rows)
        out_btws_fallback <- character(n_rows)
    }

    source_first <- numeric(n_days)
    source_last <- numeric(n_days)
    projected_first <- numeric(n_days)
    projected_last <- numeric(n_days)

    for (d_i in seq_len(n_days)) {
        idx <- day_indices[[d_i]]
        hrs <- hr_all[idx]
        if (collapse::fnunique(hrs) != 24L) {
            cli::cli_abort(
                "Each template day and group must contain exactly 24 unique hourly rows."
            )
        }
        vals <- val_all[idx]
        dtr_st <- dtr_statuses[[d_i]]
        result <- projector(
            value = vals,
            mean_delta = mean_deltas[[d_i]],
            minimum_delta = min_deltas[[d_i]],
            maximum_delta = max_deltas[[d_i]],
            dtr_status = dtr_st,
            tolerance = tolerance
        )
        proj_vals <- result$value
        out_projected[idx] <- proj_vals
        out_target_mean[idx] <- result$target_mean
        out_target_min[idx] <- result$target_minimum
        out_target_max[idx] <- result$target_maximum
        out_proj_mean[idx] <- mean(proj_vals)
        out_proj_min[idx] <- min(proj_vals)
        out_proj_max[idx] <- max(proj_vals)
        out_dtr_status[idx] <- dtr_st
        out_proj_status[idx] <- result$status
        if (is_power) {
            out_exponent[idx] <- result$exponent
        } else {
            out_btws_scale[idx] <- result$scale
            out_btws_m[idx] <- result$m
            out_btws_n[idx] <- result$n
            out_btws_fallback[idx] <- result$fallback_reason
        }
        # Measure each boundary at the chronologically first and last hour.
        h_min <- which.min(hrs)
        h_max <- which.max(hrs)
        source_first[[d_i]] <- vals[[h_min]]
        source_last[[d_i]] <- vals[[h_max]]
        projected_first[[d_i]] <- proj_vals[[h_min]]
        projected_last[[d_i]] <- proj_vals[[h_max]]
    }

    data.table::set(out, j = "temperature_projected", value = out_projected)
    data.table::set(out, j = "target_mean", value = out_target_mean)
    data.table::set(out, j = "target_minimum", value = out_target_min)
    data.table::set(out, j = "target_maximum", value = out_target_max)
    data.table::set(out, j = "projected_mean", value = out_proj_mean)
    data.table::set(out, j = "projected_minimum", value = out_proj_min)
    data.table::set(out, j = "projected_maximum", value = out_proj_max)
    data.table::set(out, j = "dtr_status", value = out_dtr_status)
    data.table::set(out, j = "projection_status", value = out_proj_status)
    if (is_power) {
        data.table::set(out, j = "shape_exponent", value = out_exponent)
    } else {
        data.table::set(out, j = "btws_scale", value = out_btws_scale)
        data.table::set(out, j = "btws_m", value = out_btws_m)
        data.table::set(out, j = "btws_n", value = out_btws_n)
        data.table::set(
            out,
            j = "btws_fallback_reason",
            value = out_btws_fallback
        )
    }

    # Compute cyclic boundary jumps on the small day-level table and map back
    # to original row positions via day_grp[["group.id"]].
    boundary <- day_groups
    data.table::set(boundary, j = ".day_grp_id", value = seq_len(n_days))
    data.table::set(boundary, j = "source_first", value = source_first)
    data.table::set(boundary, j = "source_last", value = source_last)
    data.table::set(boundary, j = "projected_first", value = projected_first)
    data.table::set(boundary, j = "projected_last", value = projected_last)
    data.table::setorderv(boundary, keys)

    previous_columns <- c(
        "previous_source_last",
        "previous_projected_last"
    )
    if (length(by)) {
        boundary[,
            (previous_columns) := list(
                daily__cyclic_previous(.SD[["source_last"]]),
                daily__cyclic_previous(.SD[["projected_last"]])
            ),
            by = by,
            .SDcols = c("source_last", "projected_last")
        ]
    } else {
        data.table::set(
            boundary,
            j = "previous_source_last",
            value = daily__cyclic_previous(boundary[["source_last"]])
        )
        data.table::set(
            boundary,
            j = "previous_projected_last",
            value = daily__cyclic_previous(boundary[["projected_last"]])
        )
    }
    projected_jump <- abs(
        boundary[["projected_first"]] -
            boundary[["previous_projected_last"]]
    )
    source_jump <- abs(
        boundary[["source_first"]] - boundary[["previous_source_last"]]
    )
    jump_by_grp <- numeric(n_days)
    jump_chg_by_grp <- numeric(n_days)
    grp_ord <- boundary[[".day_grp_id"]]
    jump_by_grp[grp_ord] <- projected_jump
    jump_chg_by_grp[grp_ord] <- projected_jump - source_jump
    gid <- day_grp[["group.id"]]
    data.table::set(out, j = "boundary_jump", value = jump_by_grp[gid])
    data.table::set(
        out,
        j = "boundary_jump_change",
        value = jump_chg_by_grp[gid]
    )

    data.table::setcolorder(
        out,
        c(
            original_columns,
            setdiff(names(out), original_columns)
        )
    )
    out[]
}
# }}}

# vim: fdm=marker :
