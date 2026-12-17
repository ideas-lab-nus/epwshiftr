#' @include state-primitives.R epw-morph-context.R epw-morph-recipe.R weather-recipe.R epw-morph-store.R
NULL

# Pure, table-in / diagnostics+factors-out planning, preflight, and summary
# computation helpers for EpwMorpher. Contains zero store or DuckDB calls.

MORPHER_GROUP_COLS <- c(
    "site_id",
    "source_id",
    "experiment_id",
    "variant_label",
    "frequency",
    "table_id",
    "period"
)

# Argument validation & reference-role contracts {{{

# Validate optional or required character identifier vectors consistently.
# morph_planner__assert_id_vec {{{
morph_planner__assert_id_vec <- function(x, null_ok = TRUE) {
    checkmate::assert_character(
        x,
        any.missing = FALSE,
        min.len = 1L,
        unique = TRUE,
        null.ok = null_ok
    )
}
# }}}

# Validate an epw_morph_periods() data frame when supplied or required.
# morph_planner__assert_periods {{{
morph_planner__assert_periods <- function(periods, null_ok = FALSE) {
    if (is.null(periods) && isTRUE(null_ok)) {
        return(invisible(NULL))
    }
    checkmate::assert_data_frame(periods)
    checkmate::assert_names(names(periods), must.include = c("period", "year"))
    invisible(NULL)
}
# }}}

# Shared argument validation for preflight(), plan(), preview_plan(), and workflow().
# morph_planner__assert_plan_args {{{
morph_planner__assert_plan_args <- function(
    plan_id = NULL,
    periods = NULL,
    reference_plan_id = NULL,
    reference_periods = NULL,
    observed_plan_id = NULL,
    observed_periods = NULL,
    summary_id = NULL,
    reference_summary_id = NULL,
    observed_summary_id = NULL,
    baseline_id = NULL,
    by = NULL,
    strict = TRUE,
    require_plan = FALSE,
    require_summary = FALSE,
    require_any = FALSE
) {
    morph_planner__assert_id_vec(plan_id, null_ok = !isTRUE(require_plan))
    morph_planner__assert_id_vec(reference_plan_id, null_ok = TRUE)
    morph_planner__assert_id_vec(observed_plan_id, null_ok = TRUE)
    morph_planner__assert_periods(periods, null_ok = !isTRUE(require_plan))
    morph_planner__assert_periods(reference_periods, null_ok = TRUE)
    morph_planner__assert_periods(observed_periods, null_ok = TRUE)
    checkmate::assert_string(
        summary_id,
        min.chars = if (isTRUE(require_summary)) 1L else 0L,
        null.ok = !isTRUE(require_summary)
    )
    checkmate::assert_string(reference_summary_id, null.ok = TRUE)
    checkmate::assert_string(observed_summary_id, null.ok = TRUE)
    checkmate::assert_string(baseline_id, null.ok = TRUE)
    morph_planner__assert_id_vec(by, null_ok = FALSE)
    checkmate::assert_subset(by, MORPHER_GROUP_COLS)
    checkmate::assert_flag(strict)
    if (isTRUE(require_any) && is.null(plan_id) && is.null(summary_id)) {
        cli::cli_abort("Either `plan_id` or `summary_id` must be supplied.")
    }
    if (!is.null(plan_id) && is.null(periods)) {
        cli::cli_abort("`periods` must be supplied when `plan_id` is supplied.")
    }
    if (!is.null(reference_plan_id) && is.null(reference_periods)) {
        cli::cli_abort(
            "`reference_periods` must be supplied when `reference_plan_id` is supplied."
        )
    }
    if (!is.null(observed_plan_id) && is.null(observed_periods)) {
        cli::cli_abort(
            "`observed_periods` must be supplied when `observed_plan_id` is supplied."
        )
    }
    invisible(NULL)
}
# }}}

# Compute structural requirement/rejection flags for historical and observed
# reference inputs against the active recipe.
# morph_planner__reference_role_state {{{
morph_planner__reference_role_state <- function(
    recipe,
    reference_supplied,
    observed_supplied
) {
    reference_supplied <- isTRUE(reference_supplied)
    observed_supplied <- isTRUE(observed_supplied)
    list(
        reference_missing = isTRUE(morpher__recipe_requires_reference(
            recipe
        )) &&
            !reference_supplied,
        reference_rejected = reference_supplied &&
            !isTRUE(morpher__recipe_accepts_reference(recipe)),
        observed_missing = isTRUE(
            morpher__recipe_requires_observed_reference(recipe)
        ) &&
            !observed_supplied,
        observed_rejected = observed_supplied &&
            !isTRUE(morpher__recipe_accepts_observed_reference(recipe))
    )
}
# }}}

# Abort before summaries or store writes when workflow reference arguments
# violate the selected backend's structural input contract.
# morph_planner__check_reference_roles {{{
morph_planner__check_reference_roles <- function(
    recipe,
    reference_supplied,
    observed_supplied
) {
    state <- morph_planner__reference_role_state(
        recipe,
        reference_supplied,
        observed_supplied
    )
    if (state$reference_missing) {
        cli::cli_abort(c(
            "The selected morphing backend requires explicit reference climate data.",
            "i" = "Supply `reference_plan_id` and `reference_periods`."
        ))
    }
    if (state$reference_rejected) {
        cli::cli_abort(
            "The selected morphing backend does not accept reference climate data."
        )
    }
    if (state$observed_missing) {
        cli::cli_abort(c(
            "The selected morphing backend requires explicit observed reference weather.",
            "i" = "Supply `observed_plan_id` and `observed_periods`."
        ))
    }
    if (state$observed_rejected) {
        cli::cli_abort(
            "The selected morphing backend does not accept observed reference weather."
        )
    }
    invisible(state)
}
# }}}

# Build structural reference-role diagnostics shared by preflight() and
# preview_plan() without downgrading them in relaxed mode.
# morph_planner__reference_role_diagnostics {{{
morph_planner__reference_role_diagnostics <- function(
    recipe,
    reference_supplied,
    observed_supplied,
    morph_id = NA_character_,
    mode = c("plan", "summary")
) {
    mode <- match.arg(mode)
    state <- morph_planner__reference_role_state(
        recipe,
        reference_supplied,
        observed_supplied
    )
    is_plan <- identical(mode, "plan")
    emit <- function(flag, stage, code, message, action) {
        if (!isTRUE(flag)) {
            return(morpher__empty_diagnostics())
        }
        morpher__diagnostic(
            stage = stage,
            severity = "error",
            code = code,
            message = message,
            morph_id = morph_id,
            action = action
        )
    }
    morpher__bind_diagnostics(
        emit(
            state$reference_missing,
            "reference",
            "missing_reference_climate",
            "The selected morphing backend requires reference climate data.",
            if (is_plan) {
                "Supply `reference_plan_id` and `reference_periods`, or use a backend that does not require reference climate."
            } else {
                "Supply `reference_summary_id`, or use a backend that does not require reference climate."
            }
        ),
        emit(
            state$reference_rejected,
            "reference",
            "unexpected_reference_climate",
            "The selected morphing backend does not accept reference climate data.",
            if (is_plan) {
                "Remove the reference input or select a backend that accepts it."
            } else {
                "Remove `reference_summary_id` or select a backend that accepts it."
            }
        ),
        emit(
            state$observed_missing,
            "observed_reference",
            "missing_observed_reference",
            "The selected morphing backend requires observed reference weather.",
            if (is_plan) {
                "Supply `observed_plan_id` and `observed_periods`."
            } else {
                "Supply `observed_summary_id`."
            }
        ),
        emit(
            state$observed_rejected,
            "observed_reference",
            "unexpected_observed_reference",
            "The selected morphing backend does not accept observed reference weather.",
            if (is_plan) {
                "Remove the observed reference or select a backend that accepts it."
            } else {
                "Remove `observed_summary_id` or select a backend that accepts it."
            }
        )
    )
}
# }}}

# }}}

# Pure summary, period, and case-grouping helpers {{{

# Match a vector against a scalar character value while treating NA == NA.
# morph_planner__identical_match {{{
morph_planner__identical_match <- function(x, value) {
    value <- state__chr1(value)
    if (is.na(value)) {
        return(is.na(x))
    }
    as.character(x) == value
}
# }}}

# Compute monthly mean/max/min long-format baseline EPW summaries.
# morph_planner__monthly_long {{{
morph_planner__monthly_long <- function(data, id_cols, value_cols, units_map) {
    present_cols <- intersect(value_cols, names(data))
    if (!length(present_cols)) {
        return(data.table::data.table())
    }
    rows <- vector("list", length(present_cols))
    months <- data[["month"]]
    month_grp <- collapse::GRP(months, sort = FALSE)
    month_vals <- month_grp[["groups"]][[1L]]
    for (idx in seq_along(present_cols)) {
        field <- present_cols[[idx]]
        value <- collapse::replace_inf(
            as.numeric(data[[field]]),
            value = NA_real_
        )
        units <- units_map[[field]]
        summary <- data.table::data.table(
            month = month_vals,
            mean = collapse::fmean(
                value,
                g = month_grp,
                na.rm = TRUE,
                use.g.names = FALSE
            ),
            max = collapse::fmax(
                value,
                g = month_grp,
                na.rm = TRUE,
                use.g.names = FALSE
            ),
            min = collapse::fmin(
                value,
                g = month_grp,
                na.rm = TRUE,
                use.g.names = FALSE
            )
        )
        # An all-missing month has no baseline statistic. Omitting it lets the
        # existing baseline coverage diagnostics identify the exact gap.
        keep_idx <- which(
            is.finite(summary[["mean"]]) &
                is.finite(summary[["max"]]) &
                is.finite(summary[["min"]])
        )
        summary <- collapse::ss(summary, keep_idx, check = FALSE)
        summary <- data.table::as.data.table(collapse::pivot(
            summary,
            ids = "month",
            values = c("mean", "max", "min"),
            names = list(variable = "stat", value = "value"),
            how = "longer",
            factor = FALSE
        ))
        data.table::set(summary, j = "epw_field", value = field)
        data.table::set(
            summary,
            j = "units",
            value = if (is.null(units)) NA_character_ else units
        )
        rows[[idx]] <- summary
    }
    out <- data.table::rbindlist(rows, use.names = TRUE, fill = TRUE)
    data.table::setcolorder(
        out,
        c("epw_field", "month", "stat", "value", "units")
    )
    out
}
# }}}

# Recover one pooled mean from legacy fragment-level summary rows. New
# summaries aggregate raw records first and therefore normally contain one
# monthly mean row; this helper exists for compatible reading of old stores.
# morph_planner__pooled_mean {{{
morph_planner__pooled_mean <- function(rows) {
    if (is.null(rows) || !nrow(rows) || !"value" %in% names(rows)) {
        return(NA_real_)
    }
    if ("stat" %in% names(rows)) {
        stats <- collapse::na_rm(collapse::funique(as.character(rows$stat)))
        stats <- stats[nzchar(stats)]
        if (length(stats) && !collapse::allv(stats, "mean")) {
            cli::cli_abort("Only monthly mean summary rows can be pooled.")
        }
    }
    if ("units" %in% names(rows)) {
        units <- collapse::na_rm(collapse::funique(as.character(rows$units)))
        units <- units[nzchar(units)]
        if (length(units) > 1L) {
            cli::cli_abort(
                "Cannot pool climate summary rows with different units."
            )
        }
    }

    values <- as.numeric(rows$value)
    valid <- is.finite(values)
    if (!any(valid)) {
        return(NA_real_)
    }
    values <- values[valid]
    # Valid-value counts are the exact weights for fragment means. Total row
    # counts are accepted only for stores created before `n_valid` existed.
    for (weight_column in c("n_valid", "n_records")) {
        if (!weight_column %in% names(rows)) {
            next
        }
        weights <- as.numeric(rows[[weight_column]])[valid]
        if (
            length(weights) == length(values) &&
                all(is.finite(weights) & weights > 0)
        ) {
            return(stats::weighted.mean(values, weights))
        }
    }
    mean(values)
}
# }}}

# Assign extracted climate records to every requested period that contains
# their year. Overlapping future windows intentionally create a one-to-many
# mapping, so the cartesian expansion is allowed only at this explicit join.
# morph_planner__assign_periods {{{
morph_planner__assign_periods <- function(climate, periods) {
    period_cols <- collapse::ss(
        data.table::as.data.table(periods),
        j = c("period", "year"),
        check = FALSE
    )
    collapse::join(
        period_cols,
        climate,
        on = "year",
        how = "inner",
        multiple = TRUE,
        verbose = 0L
    )
}
# }}}

# Aggregate extracted climate records into pooled monthly mean/min/max rows.
# morph_planner__stat_rows {{{
morph_planner__stat_rows <- function(dt, climate_aggregate = NULL) {
    agg_spec <- climate_agg__normalize(climate_aggregate)
    group_columns <- c(
        "site_id",
        "source_id",
        "experiment_id",
        "variant_label",
        "frequency",
        "table_id",
        "variable_id",
        "period",
        "month",
        "units"
    )
    dt <- data.table::as.data.table(dt)
    has_lon <- "lon" %in% names(dt)
    has_lat <- "lat" %in% names(dt)
    # File identity is deliberately absent from the grouping columns. Clean
    # non-finite values once and compute all statistics on a single shared GRP
    # object so neither file length nor missingness changes the grouping.
    grp <- collapse::GRP(dt, group_columns, sort = FALSE)
    val_clean <- collapse::replace_inf(
        as.numeric(dt[["value"]]),
        value = NA_real_
    )
    years_vec <- climate_agg__resolve_years(dt)
    wide <- data.table::as.data.table(data.table::copy(grp[["groups"]]))
    data.table::set(
        wide,
        j = "mean",
        value = climate_agg__apply_grouped(
            val_clean,
            g = grp,
            years = years_vec,
            spec = agg_spec
        )
    )
    # Guard marginal temperature ordering (tasmin <= tas <= tasmax) when using
    # non-linear multi-year aggregators so inverted extremes never propagate.
    if (!climate_agg__is_default_mean(agg_spec)) {
        temp_idx <- which(
            wide[["variable_id"]] %in% c("tas", "tasmin", "tasmax")
        )
        if (length(temp_idx)) {
            temp_keys <- setdiff(group_columns, "variable_id")
            sub <- wide[temp_idx]
            piv <- collapse::pivot(
                sub,
                ids = temp_keys,
                values = "mean",
                names = "variable_id",
                how = "wider",
                FUN = "first",
                sort = FALSE
            )
            if (
                "tas" %in%
                    names(piv) &&
                    ("tasmin" %in% names(piv) || "tasmax" %in% names(piv))
            ) {
                tas_v <- piv[["tas"]]
                min_v <- if ("tasmin" %in% names(piv)) {
                    piv[["tasmin"]]
                } else {
                    rep.int(NA_real_, nrow(piv))
                }
                max_v <- if ("tasmax" %in% names(piv)) {
                    piv[["tasmax"]]
                } else {
                    rep.int(NA_real_, nrow(piv))
                }
                repaired <- climate_agg__repair_temp_order(tas_v, min_v, max_v)
                if (repaired$n_repaired > 0L) {
                    cli::cli_warn(
                        sprintf(
                            "Non-linear climate aggregation (%s) inverted tasmin <= tas <= tasmax in %d monthly group(s); clamped inverted extrema to tas.",
                            agg_spec@id,
                            repaired$n_repaired
                        ),
                        class = "epwshiftr_climate_aggregate_temp_order_repaired"
                    )
                    if ("tasmin" %in% names(piv)) {
                        data.table::set(
                            piv,
                            j = "tasmin",
                            value = repaired$tasmin
                        )
                    }
                    if ("tasmax" %in% names(piv)) {
                        data.table::set(
                            piv,
                            j = "tasmax",
                            value = repaired$tasmax
                        )
                    }
                    key_str <- function(df) {
                        do.call(
                            paste,
                            c(
                                lapply(temp_keys, function(k) df[[k]]),
                                sep = "\r"
                            )
                        )
                    }
                    piv_keys <- key_str(piv)
                    if ("tasmin" %in% names(piv)) {
                        min_rows <- collapse::whichv(
                            wide[["variable_id"]],
                            "tasmin"
                        )
                        m_idx <- collapse::fmatch(
                            key_str(wide[min_rows]),
                            piv_keys,
                            overid = 2L
                        )
                        ok <- collapse::whichNA(m_idx, invert = TRUE)
                        if (length(ok)) {
                            data.table::set(
                                wide,
                                i = min_rows[ok],
                                j = "mean",
                                value = piv[["tasmin"]][m_idx[ok]]
                            )
                        }
                    }
                    if ("tasmax" %in% names(piv)) {
                        max_rows <- collapse::whichv(
                            wide[["variable_id"]],
                            "tasmax"
                        )
                        m_idx <- collapse::fmatch(
                            key_str(wide[max_rows]),
                            piv_keys,
                            overid = 2L
                        )
                        ok <- collapse::whichNA(m_idx, invert = TRUE)
                        if (length(ok)) {
                            data.table::set(
                                wide,
                                i = max_rows[ok],
                                j = "mean",
                                value = piv[["tasmax"]][m_idx[ok]]
                            )
                        }
                    }
                }
            }
        }
    }
    data.table::set(
        wide,
        j = "min",
        value = collapse::fmin(
            val_clean,
            g = grp,
            na.rm = TRUE,
            use.g.names = FALSE
        )
    )
    data.table::set(
        wide,
        j = "max",
        value = collapse::fmax(
            val_clean,
            g = grp,
            na.rm = TRUE,
            use.g.names = FALSE
        )
    )
    data.table::set(
        wide,
        j = "lon",
        value = if (has_lon) {
            collapse::fmean(
                collapse::replace_inf(
                    as.numeric(dt[["lon"]]),
                    value = NA_real_
                ),
                g = grp,
                na.rm = TRUE,
                use.g.names = FALSE
            )
        } else {
            rep.int(NA_real_, grp[["N.groups"]])
        }
    )
    data.table::set(
        wide,
        j = "lat",
        value = if (has_lat) {
            collapse::fmean(
                collapse::replace_inf(
                    as.numeric(dt[["lat"]]),
                    value = NA_real_
                ),
                g = grp,
                na.rm = TRUE,
                use.g.names = FALSE
            )
        } else {
            rep.int(NA_real_, grp[["N.groups"]])
        }
    )
    data.table::set(
        wide,
        j = "n_records",
        value = as.integer(grp[["group.sizes"]])
    )
    data.table::set(
        wide,
        j = "n_valid",
        value = as.integer(collapse::fnobs(
            val_clean,
            g = grp,
            use.g.names = FALSE
        ))
    )
    rows <- data.table::as.data.table(collapse::pivot(
        wide,
        ids = c(group_columns, "lon", "lat", "n_records", "n_valid"),
        values = c("mean", "min", "max"),
        names = list(variable = "stat", value = "value"),
        how = "longer",
        factor = FALSE
    ))
    # Source plan lineage belongs to the summary as a whole and is persisted
    # separately so file fragments do not split scientific statistic rows.
    data.table::set(rows, j = "plan_id", value = NA_character_)
    data.table::setcolorder(rows, c("plan_id", setdiff(names(rows), "plan_id")))
    rows[]
}
# }}}

# Expand stored period-year JSON metadata on a climate summary table into a
# (period, year) table.
# morph_planner__summary_period_years {{{
morph_planner__summary_period_years <- function(climate, summary_id) {
    if (!nrow(climate)) {
        cli::cli_abort(
            "No climate summary rows were found for summary ID {.val {summary_id}}."
        )
    }
    if (
        !"years_json" %in% names(climate) ||
            any(is.na(climate$years_json) | !nzchar(climate$years_json))
    ) {
        cli::cli_abort(
            "Climate summary lacks period-year metadata. Re-run {.code EpwMorpher$summarise_climate(..., overwrite = TRUE)}."
        )
    }
    period_rows <- collapse::funique(
        collapse::ss(climate, j = c("period", "years_json"), check = FALSE),
        sort = FALSE
    )
    rows <- lapply(seq_len(nrow(period_rows)), function(i) {
        data.table::data.table(
            period = period_rows$period[[i]],
            year = morpher__json_int_vector(period_rows$years_json[[i]])
        )
    })
    data.table::rbindlist(rows, use.names = TRUE)
}
# }}}

# Resolve the target years to load from extraction Parquet files using the
# recipe's declared time_padding_years capability flag.
# morph_planner__target_years {{{
morph_planner__target_years <- function(period_years, recipe) {
    padding_years <- as.integer(weather_method__capability(
        recipe,
        "time_padding_years"
    ))
    retain_padding <- !is.na(padding_years) && padding_years > 0L
    target_years <- unique(as.integer(period_years$year))
    target_years <- target_years[!is.na(target_years)]
    if (isTRUE(retain_padding) && length(target_years)) {
        offsets <- seq.int(-padding_years, padding_years)
        target_years <- sort(unique(as.integer(outer(
            target_years,
            offsets,
            `+`
        ))))
    }
    list(target_years = target_years, retain_padding = retain_padding)
}
# }}}

# Derive deterministic case rows and case_id hashes from a climate summary table.
# morph_planner__case_rows {{{
morph_planner__case_rows <- function(climate, by, morph_id) {
    climate <- data.table::as.data.table(climate)
    missing_by <- setdiff(by, names(climate))
    if (length(missing_by)) {
        cli::cli_abort(
            "Climate summary is missing grouping column(s): {.val {missing_by}}."
        )
    }
    cases <- data.table::copy(collapse::funique(
        collapse::ss(climate, j = by, check = FALSE),
        sort = FALSE
    ))
    if (!nrow(cases)) {
        cli::cli_abort(
            "No morphing cases were found for morph ID {.val {morph_id}}."
        )
    }
    case_ids <- vapply(
        seq_len(nrow(cases)),
        function(i) {
            state__hash(morph_id, morpher__json(as.list(cases[i])))
        },
        character(1L)
    )
    data.table::set(cases, j = "case_id", value = case_ids)
    cases[]
}
# }}}

# Filter a climate table to rows matching one case across grouping columns by.
# morph_planner__filter_case_climate {{{
morph_planner__filter_case_climate <- function(climate, case, by) {
    case_values <- as.list(case[1L])
    keep <- rep(TRUE, nrow(climate))
    for (name in intersect(by, intersect(names(case), names(climate)))) {
        value <- state__chr1(case_values[[name]])
        keep <- keep & morph_planner__identical_match(climate[[name]], value)
    }
    climate[keep][]
}
# }}}

# Encode one character key vector for collision-free composite key matching,
# keeping NA, "", and literal "NA" strictly distinct.
# morph_planner__encode_key_col {{{
morph_planner__encode_key_col <- function(x) {
    chr <- state__chr(x)
    data.table::fifelse(
        is.na(chr),
        "N",
        paste0("V", nchar(chr, type = "bytes"), ":", chr)
    )
}
# }}}

# Encode a list of key columns into one composite key vector.
# morph_planner__composite_keys {{{
morph_planner__composite_keys <- function(key_cols) {
    if (length(key_cols) == 1L) {
        return(state__chr(key_cols[[1L]]))
    }
    encoded <- lapply(key_cols, morph_planner__encode_key_col)
    do.call(paste, c(encoded, list(sep = "|")))
}
# }}}

# Pre-partition a role climate table once across grouping columns `role_by`
# using collapse::GRP() and collapse::gsplit() so per-case lookup runs in O(1)
# via collapse::fmatch() with exact parity to morph_planner__filter_case_climate().
# morph_planner__index_role_climate {{{
morph_planner__index_role_climate <- function(role_data, role_by) {
    if (is.null(role_data)) {
        return(NULL)
    }
    dt <- data.table::as.data.table(role_data)
    cols <- intersect(as.character(role_by), names(dt))
    n <- nrow(dt)
    if (!length(cols) || !n) {
        return(list(
            data = dt,
            cols = cols,
            all_rows = !length(cols),
            keys = character(),
            groups = list()
        ))
    }
    key_cols <- lapply(cols, function(col) state__chr(dt[[col]]))
    names(key_cols) <- cols
    grp <- collapse::GRP(
        key_cols,
        sort = FALSE,
        return.groups = TRUE,
        return.order = FALSE
    )
    groups <- collapse::gsplit(seq_len(n), g = grp, use.g.names = FALSE)
    group_cols <- unname(as.list(grp[["groups"]]))
    keys <- morph_planner__composite_keys(group_cols)
    list(
        data = dt,
        cols = cols,
        all_rows = FALSE,
        keys = keys,
        groups = groups
    )
}
# }}}

# Look up one case slice from a pre-partitioned role climate index in O(1).
# morph_planner__lookup_case_climate {{{
morph_planner__lookup_case_climate <- function(index, case) {
    if (is.null(index)) {
        return(NULL)
    }
    dt <- index[["data"]]
    if (!nrow(dt)) {
        return(collapse::ss(dt, integer(0L), check = FALSE))
    }
    if (isTRUE(index[["all_rows"]])) {
        return(collapse::ss(dt, seq_len(nrow(dt)), check = FALSE))
    }
    cols <- index[["cols"]]
    if (!all(cols %in% names(case))) {
        return(morph_planner__filter_case_climate(dt, case, cols))
    }
    case_vals <- lapply(cols, function(col) state__chr1(case[[col]]))
    case_key <- morph_planner__composite_keys(case_vals)
    pos <- collapse::fmatch(case_key, index[["keys"]])
    if (is.na(pos)) {
        return(collapse::ss(dt, integer(0L), check = FALSE))
    }
    collapse::ss(dt, index[["groups"]][[pos]], check = FALSE)
}
# }}}

# Decode the grouping columns stored on a persisted morphing plan row.
# morph_planner__plan_by {{{
morph_planner__plan_by <- function(plan) {
    as.character(jsonlite::fromJSON(plan$by_json[[1L]]))
}
# }}}

# }}}

# Pure preflight diagnostics (table-in / diagnostics-out) {{{

# Check required variable presence and frequency diagnostics shared by
# extraction and climate-summary preflight.
# morph_planner__variable_diagnostics {{{
morph_planner__variable_diagnostics <- function(
    recipe,
    table,
    required_variables,
    stage,
    severity,
    input_role,
    message_fmt,
    plan_id = NA_character_,
    summary_id = NA_character_
) {
    present_variables <- unique(table$variable_id)
    missing_vars <- setdiff(required_variables, present_variables)
    out <- vector("list", 1L + length(missing_vars))
    out[[1L]] <- morpher__frequency_diagnostic(
        recipe,
        if ("frequency" %in% names(table)) {
            table$frequency
        } else {
            character()
        },
        variable_id = table$variable_id,
        stage = stage,
        plan_id = plan_id,
        summary_id = summary_id,
        input_role = input_role
    )
    for (idx in seq_along(missing_vars)) {
        variable_id <- missing_vars[[idx]]
        guidance <- morpher__missing_variable_guidance(
            variable_id,
            present_variables
        )
        out[[idx + 1L]] <- morpher__diagnostic(
            stage = stage,
            severity = severity,
            code = "missing_required_variable",
            message = sprintf(message_fmt, variable_id, guidance$suffix),
            summary_id = summary_id,
            variable_id = variable_id,
            action = guidance$action
        )
    }
    out
}
# }}}

# Emit missing-month diagnostics for all required (variable, period, month)
# combinations absent from one extraction or climate-summary slice.
# morph_planner__missing_month_diagnostics {{{
morph_planner__missing_month_diagnostics <- function(
    data,
    required_variables,
    periods,
    stage,
    severity,
    message_fmt,
    action,
    summary_id = NA_character_,
    case_id = NA_character_
) {
    present <- collapse::funique(
        collapse::ss(
            data,
            j = c("variable_id", "period", "month"),
            check = FALSE
        ),
        sort = FALSE
    )
    expected <- data.table::CJ(
        variable_id = required_variables,
        period = unique(periods),
        month = 1:12,
        unique = TRUE
    )
    missing <- collapse::join(
        expected,
        present,
        on = c("variable_id", "period", "month"),
        how = "anti",
        verbose = 0L,
        overid = 2L
    )
    if (!nrow(missing)) {
        return(morpher__empty_diagnostics())
    }
    n <- nrow(missing)
    state__diagnostics_normalize(
        data.table::data.table(
            stage = rep.int(state__chr1(stage), n),
            severity = rep.int(state__chr1(severity), n),
            code = rep.int("missing_month", n),
            message = sprintf(
                message_fmt,
                missing$variable_id,
                missing$period,
                missing$month
            ),
            summary_id = rep.int(state__chr1(summary_id), n),
            case_id = rep.int(state__chr1(case_id), n),
            variable_id = as.character(missing$variable_id),
            period = as.character(missing$period),
            month = as.integer(missing$month),
            action = rep.int(state__chr1(action), n)
        ),
        schema = STATE_MORPHER_DIAGNOSTIC_SCHEMA
    )
}
# }}}

# Pure preflight check on extraction-plan coverage rows before reading Parquet.
# morph_planner__preflight_extraction_coverage {{{
morph_planner__preflight_extraction_coverage <- function(
    recipe,
    plan_id,
    coverage,
    strict = TRUE,
    input_role = "model_future"
) {
    required_variables <- morpher__resolve_preflight_variables(
        recipe,
        present_variables = if (nrow(coverage)) {
            coverage$variable_id
        } else {
            character()
        },
        input_role = input_role
    )
    severity <- if (isTRUE(strict)) "error" else "warning"
    if (!nrow(coverage)) {
        return(list(
            diagnostics = morpher__diagnostic(
                stage = "extraction",
                severity = "error",
                code = "no_extraction_plan",
                message = "No extraction plans were found for the selected plan IDs.",
                plan_id = paste(plan_id, collapse = ", "),
                action = "Run EsgStore$plan_region() and EsgStore$extract() first."
            ),
            stop = TRUE
        ))
    }
    missing_plan <- setdiff(plan_id, coverage$plan_id)
    incomplete <- coverage[!coverage$complete]
    missing_diags <- if (length(missing_plan)) {
        n_miss <- length(missing_plan)
        state__diagnostics_normalize(
            data.table::data.table(
                stage = rep.int("extraction", n_miss),
                severity = rep.int("error", n_miss),
                code = rep.int("missing_extraction_plan", n_miss),
                message = sprintf(
                    "Extraction plan %s was not found.",
                    missing_plan
                ),
                plan_id = as.character(missing_plan),
                action = rep.int("Check the supplied plan IDs.", n_miss)
            ),
            schema = STATE_MORPHER_DIAGNOSTIC_SCHEMA
        )
    } else {
        morpher__empty_diagnostics()
    }
    incomplete_diags <- if (nrow(incomplete)) {
        n_inc <- nrow(incomplete)
        state__diagnostics_normalize(
            data.table::data.table(
                stage = rep.int("extraction", n_inc),
                severity = rep.int("error", n_inc),
                code = rep.int("incomplete_extraction", n_inc),
                message = sprintf(
                    "Extraction plan %s is incomplete.",
                    incomplete$plan_id
                ),
                plan_id = as.character(incomplete$plan_id),
                variable_id = state__chr(incomplete$variable_id),
                action = rep.int(
                    "Complete extraction before morphing.",
                    n_inc
                )
            ),
            schema = STATE_MORPHER_DIAGNOSTIC_SCHEMA
        )
    } else {
        morpher__empty_diagnostics()
    }
    var_diags <- morph_planner__variable_diagnostics(
        recipe = recipe,
        table = coverage,
        required_variables = required_variables,
        stage = "extraction",
        severity = severity,
        input_role = input_role,
        message_fmt = "Required CMIP variable %s is missing from selected extraction plans.%s",
        plan_id = paste(plan_id, collapse = ", ")
    )
    list(
        diagnostics = morpher__bind_diagnostics(
            missing_diags,
            incomplete_diags,
            var_diags
        ),
        stop = FALSE
    )
}
# }}}

# Pure preflight check on extracted (variable_id, year, month) calendar tuples
# against requested morphing periods.
# morph_planner__preflight_extraction_calendar {{{
morph_planner__preflight_extraction_calendar <- function(
    recipe,
    climate,
    periods,
    strict = TRUE,
    input_role = "model_future"
) {
    required_variables <- morpher__resolve_preflight_variables(
        recipe,
        present_variables = if (nrow(climate)) {
            climate$variable_id
        } else {
            character()
        },
        input_role = input_role
    )
    severity <- if (isTRUE(strict)) "error" else "warning"
    periods <- data.table::as.data.table(data.table::copy(periods))
    data.table::set(periods, j = "year", value = as.integer(periods[["year"]]))
    assigned <- morph_planner__assign_periods(climate, periods)
    if (!nrow(assigned)) {
        return(morpher__diagnostic(
            stage = "extraction",
            severity = "error",
            code = "no_period_rows",
            message = "No extracted climate rows matched the supplied EPW morphing periods.",
            action = "Check the supplied periods against extracted years."
        ))
    }
    morph_planner__missing_month_diagnostics(
        data = assigned,
        required_variables = required_variables,
        periods = periods$period,
        stage = "extraction",
        severity = severity,
        message_fmt = "Required CMIP variable %s has no rows for period %s month %s.",
        action = "Extract a complete morphing period, or run in relaxed mode."
    )
}
# }}}

# Pure preflight check on monthly mean climate summary rows.
# morph_planner__preflight_summary {{{
morph_planner__preflight_summary <- function(
    recipe,
    summary_id,
    climate,
    by,
    strict = TRUE,
    input_role = "model_future"
) {
    climate <- data.table::as.data.table(climate)
    required_variables <- morpher__resolve_preflight_variables(
        recipe,
        present_variables = if (nrow(climate)) {
            climate$variable_id
        } else {
            character()
        },
        input_role = input_role
    )
    severity <- if (isTRUE(strict)) "error" else "warning"
    if (!nrow(climate)) {
        return(morpher__diagnostic(
            stage = "climate_summary",
            severity = "error",
            code = "missing_climate_summary",
            message = sprintf(
                "No climate summary rows were found for summary ID %s.",
                summary_id
            ),
            summary_id = summary_id,
            action = "Run EpwMorpher$summarise_climate() first."
        ))
    }
    missing_by <- setdiff(by, names(climate))
    if (length(missing_by)) {
        n_miss <- length(missing_by)
        return(state__diagnostics_normalize(
            data.table::data.table(
                stage = rep.int("climate_summary", n_miss),
                severity = rep.int("error", n_miss),
                code = rep.int("missing_group_column", n_miss),
                message = sprintf(
                    "Climate summary is missing grouping column %s.",
                    missing_by
                ),
                summary_id = rep.int(state__chr1(summary_id), n_miss),
                action = rep.int(
                    "Use grouping columns available in the climate summary.",
                    n_miss
                )
            ),
            schema = STATE_MORPHER_DIAGNOSTIC_SCHEMA
        ))
    }
    var_diags <- morph_planner__variable_diagnostics(
        recipe = recipe,
        table = climate,
        required_variables = required_variables,
        stage = "climate_summary",
        severity = severity,
        input_role = input_role,
        message_fmt = "Required CMIP variable %s is missing from climate summary.%s",
        summary_id = summary_id
    )
    if (!length(by)) {
        return(morpher__bind_diagnostics(var_diags))
    }
    cases <- collapse::funique(
        collapse::ss(climate, j = by, check = FALSE),
        sort = FALSE
    )
    climate_index <- morph_planner__index_role_climate(climate, by)
    case_diags <- vector("list", nrow(cases))
    for (i in seq_len(nrow(cases))) {
        case <- cases[i]
        case_climate <- morph_planner__lookup_case_climate(climate_index, case)
        case_id <- state__hash(summary_id, morpher__json(as.list(case)))
        case_diags[[i]] <- morph_planner__missing_month_diagnostics(
            data = case_climate,
            required_variables = required_variables,
            periods = case_climate$period,
            stage = "climate_summary",
            severity = severity,
            message_fmt = "Climate summary lacks %s for period %s month %s.",
            action = "Rebuild climate summary from complete extraction results.",
            summary_id = summary_id,
            case_id = case_id
        )
    }
    morpher__bind_diagnostics(var_diags, case_diags)
}
# }}}

# Pure preflight check on baseline EPW raw weather and optional persisted
# monthly mean baseline summary rows.
# morph_planner__preflight_baseline {{{
morph_planner__preflight_baseline <- function(
    recipe,
    raw_weather,
    baseline = NULL,
    baseline_id = NULL,
    strict = TRUE,
    weather_cols = names(raw_weather)
) {
    severity <- if (isTRUE(strict)) "error" else "warning"
    rules <- morpher__recipe_rules(recipe)
    fields <- unique(rules[["epw_field"]][
        rules[["required"]] & !rules[["derived"]]
    ])

    raw_weather <- data.table::as.data.table(raw_weather)
    missing_summary <- epw_file__missing_summary(
        raw_weather,
        intersect(fields, names(EPW_FILE_FIELD_SPECS))
    )
    missing_values <- missing_summary[missing_summary[["missing_hours"]] > 0L]

    missing_val_diags <- if (nrow(missing_values)) {
        complete_month <- missing_values$missing_hours ==
            missing_values$total_hours
        msgs <- data.table::fifelse(
            complete_month,
            sprintf(
                "Baseline EPW field %s is missing for all %s hours in month %s.",
                missing_values$epw_field,
                missing_values$total_hours,
                missing_values$month
            ),
            sprintf(
                "Baseline EPW field %s is missing for %s of %s hours in month %s.",
                missing_values$epw_field,
                missing_values$missing_hours,
                missing_values$total_hours,
                missing_values$month
            )
        )
        n_mv <- nrow(missing_values)
        state__diagnostics_normalize(
            data.table::data.table(
                stage = rep.int("baseline", n_mv),
                severity = rep.int(severity, n_mv),
                code = rep.int("missing_epw_values", n_mv),
                message = msgs,
                baseline_id = rep.int(state__chr1(baseline_id), n_mv),
                epw_field = as.character(missing_values$epw_field),
                month = as.integer(missing_values$month),
                action = rep.int(
                    paste(
                        "Use a baseline EPW with valid observations for this",
                        "field before morphing."
                    ),
                    n_mv
                )
            ),
            schema = STATE_MORPHER_DIAGNOSTIC_SCHEMA
        )
    } else {
        morpher__empty_diagnostics()
    }

    if (!is.null(baseline_id)) {
        baseline <- if (is.null(baseline)) {
            data.table::data.table()
        } else {
            data.table::as.data.table(baseline)
        }
        if (!nrow(baseline)) {
            return(morpher__diagnostic(
                stage = "baseline",
                severity = "error",
                code = "missing_baseline_summary",
                message = sprintf(
                    "No baseline summary rows were found for baseline ID %s.",
                    baseline_id
                ),
                baseline_id = baseline_id,
                action = "Run EpwMorpher$summarise_baseline() first."
            ))
        }
        missing_fields <- setdiff(fields, unique(baseline$epw_field))
        field_diags <- if (length(missing_fields)) {
            n_mf <- length(missing_fields)
            state__diagnostics_normalize(
                data.table::data.table(
                    stage = rep.int("baseline", n_mf),
                    severity = rep.int(severity, n_mf),
                    code = rep.int("missing_epw_field", n_mf),
                    message = sprintf(
                        "Baseline summary is missing EPW field %s.",
                        missing_fields
                    ),
                    baseline_id = rep.int(state__chr1(baseline_id), n_mf),
                    epw_field = as.character(missing_fields),
                    action = rep.int(
                        "Use a baseline EPW containing recipe fields, or run in relaxed mode.",
                        n_mf
                    )
                ),
                schema = STATE_MORPHER_DIAGNOSTIC_SCHEMA
            )
        } else {
            morpher__empty_diagnostics()
        }
        present <- collapse::funique(
            collapse::ss(baseline, j = c("epw_field", "month"), check = FALSE),
            sort = FALSE
        )
        expected <- data.table::CJ(
            epw_field = fields,
            month = 1:12,
            unique = TRUE
        )
        missing <- collapse::join(
            expected,
            present,
            on = c("epw_field", "month"),
            how = "anti",
            verbose = 0L,
            overid = 2L
        )
        # A documented all-month EPW sentinel already has a more precise hourly
        # diagnostic above; do not report the same gap again as a generic
        # missing summary month.
        sentinel_idx <- which(
            missing_values[["missing_hours"]] == missing_values[["total_hours"]]
        )
        sentinel_months <- collapse::ss(
            missing_values,
            i = sentinel_idx,
            j = c("epw_field", "month"),
            check = FALSE
        )
        if (nrow(sentinel_months)) {
            missing <- collapse::join(
                missing,
                sentinel_months,
                on = c("epw_field", "month"),
                how = "anti",
                verbose = 0L,
                overid = 2L
            )
        }
        month_diags <- if (nrow(missing)) {
            n_mm <- nrow(missing)
            state__diagnostics_normalize(
                data.table::data.table(
                    stage = rep.int("baseline", n_mm),
                    severity = rep.int(severity, n_mm),
                    code = rep.int("missing_baseline_month", n_mm),
                    message = sprintf(
                        "Baseline summary lacks %s for month %s.",
                        missing$epw_field,
                        missing$month
                    ),
                    baseline_id = rep.int(state__chr1(baseline_id), n_mm),
                    epw_field = as.character(missing$epw_field),
                    month = as.integer(missing$month),
                    action = rep.int(
                        "Rebuild the baseline summary from a complete EPW.",
                        n_mm
                    )
                ),
                schema = STATE_MORPHER_DIAGNOSTIC_SCHEMA
            )
        } else {
            morpher__empty_diagnostics()
        }
        return(morpher__bind_diagnostics(
            missing_val_diags,
            field_diags,
            month_diags
        ))
    }

    missing_fields <- setdiff(fields, weather_cols)
    field_diags <- if (length(missing_fields)) {
        n_mf <- length(missing_fields)
        state__diagnostics_normalize(
            data.table::data.table(
                stage = rep.int("baseline", n_mf),
                severity = rep.int(severity, n_mf),
                code = rep.int("missing_epw_field", n_mf),
                message = sprintf(
                    "Baseline EPW is missing recipe field %s.",
                    missing_fields
                ),
                epw_field = as.character(missing_fields),
                action = rep.int(
                    "Use a baseline EPW containing recipe fields, or run in relaxed mode.",
                    n_mf
                )
            ),
            schema = STATE_MORPHER_DIAGNOSTIC_SCHEMA
        )
    } else {
        morpher__empty_diagnostics()
    }
    morpher__bind_diagnostics(missing_val_diags, field_diags)
}
# }}}

# }}}

# Pure vectorized factor planning & diagnostics {{{

# Return a typed 0-row factor table matching the epw_morph_factor schema.
# morph_planner__empty_factors {{{
morph_planner__empty_factors <- function() {
    data.table::data.table(
        factor_id = character(),
        morph_id = character(),
        case_id = character(),
        epw_field = character(),
        variable_id = character(),
        source_id = character(),
        experiment_id = character(),
        variant_label = character(),
        period = character(),
        month = integer(),
        method = character(),
        baseline = numeric(),
        reference = numeric(),
        future = numeric(),
        delta = numeric(),
        alpha = numeric(),
        units = character(),
        status = character()
    )
}
# }}}

# Pool summary rows to one record per key tuple, avoiding per-group loops when
# every group is already a single modern summary row while preserving legacy
# weighted fragment pooling via morph_planner__pooled_mean().
# morph_planner__pool_summary {{{
morph_planner__pool_summary <- function(dt, key_cols, prefix) {
    val_col <- paste0(prefix, "_value")
    unit_col <- paste0(prefix, "_units")
    years_col <- paste0(prefix, "_years_json")
    present_col <- paste0(prefix, "_present")

    if (is.null(dt) || !nrow(dt)) {
        out <- stats::setNames(
            lapply(key_cols, function(k) {
                if (identical(k, "month")) integer() else character()
            }),
            key_cols
        )
        out[[val_col]] <- numeric()
        out[[unit_col]] <- character()
        out[[years_col]] <- character()
        out[[present_col]] <- logical()
        return(data.table::as.data.table(out))
    }

    work <- data.table::as.data.table(data.table::copy(dt))
    for (col in key_cols) {
        if (identical(col, "month")) {
            data.table::set(work, j = col, value = as.integer(work[[col]]))
        } else {
            data.table::set(work, j = col, value = state__chr(work[[col]]))
        }
    }
    has_units <- "units" %in% names(work)
    has_years <- "years_json" %in% names(work)
    grp <- collapse::GRP(work, key_cols, sort = FALSE)
    n_groups <- grp[["N.groups"]]

    if (max(grp[["group.sizes"]]) == 1L) {
        if ("stat" %in% names(work)) {
            stats <- collapse::na_rm(collapse::funique(as.character(
                work[["stat"]]
            )))
            stats <- stats[nzchar(stats)]
            if (length(stats) && !collapse::allv(stats, "mean")) {
                cli::cli_abort("Only monthly mean summary rows can be pooled.")
            }
        }
        out <- data.table::as.data.table(data.table::copy(grp[["groups"]]))
        data.table::set(
            out,
            j = val_col,
            value = collapse::replace_inf(
                as.numeric(work[["value"]]),
                value = NA_real_
            )
        )
        data.table::set(
            out,
            j = unit_col,
            value = if (has_units) {
                state__chr(work[["units"]])
            } else {
                rep.int(NA_character_, n_groups)
            }
        )
        data.table::set(
            out,
            j = years_col,
            value = if (has_years) {
                state__chr(work[["years_json"]])
            } else {
                rep.int(NA_character_, n_groups)
            }
        )
        data.table::set(out, j = present_col, value = rep.int(TRUE, n_groups))
        return(out)
    }

    idx_groups <- collapse::gsplit(g = grp)
    vals <- numeric(n_groups)
    units_vec <- rep.int(NA_character_, n_groups)
    years_vec <- rep.int(NA_character_, n_groups)
    val_clean <- collapse::replace_inf(
        as.numeric(work[["value"]]),
        value = NA_real_
    )
    raw_units <- if (has_units) state__chr(work[["units"]]) else NULL
    raw_years <- if (has_years) state__chr(work[["years_json"]]) else NULL

    for (g in seq_len(n_groups)) {
        idx <- idx_groups[[g]]
        first_i <- idx[[1L]]
        if (length(idx) == 1L) {
            if ("stat" %in% names(work)) {
                st <- state__chr1(work[["stat"]][[first_i]])
                if (!is.na(st) && nzchar(st) && !identical(st, "mean")) {
                    cli::cli_abort(
                        "Only monthly mean summary rows can be pooled."
                    )
                }
            }
            vals[[g]] <- val_clean[[first_i]]
        } else {
            vals[[g]] <- morph_planner__pooled_mean(
                collapse::ss(work, idx, check = FALSE)
            )
        }
        if (has_units) {
            units_vec[[g]] <- raw_units[[first_i]]
        }
        if (has_years) {
            years_vec[[g]] <- raw_years[[first_i]]
        }
    }

    out <- data.table::as.data.table(data.table::copy(grp[["groups"]]))
    data.table::set(out, j = val_col, value = vals)
    data.table::set(out, j = unit_col, value = units_vec)
    data.table::set(out, j = years_col, value = years_vec)
    data.table::set(out, j = present_col, value = rep.int(TRUE, n_groups))
    out
}
# }}}

# Convert future, reference, and baseline factor value vectors in grouped unit
# batches and apply precipitation dry-baseline / zero-reference guards.
# morph_planner__convert_factor_columns {{{
morph_planner__convert_factor_columns <- function(
    is_precip,
    status,
    external_reference,
    future_value,
    future_units,
    future_years_json,
    ref_value,
    ref_units,
    ref_years_json,
    base_value,
    base_units,
    raw_base_units,
    month
) {
    base_units[is_precip] <- "mm"

    convert_precip_summary <- function(idx, values, units_vec, years_vec) {
        if (!length(idx)) {
            return(values)
        }
        key_dt <- data.table::data.table(
            u = units_vec[idx],
            yj = years_vec[idx],
            m = month[idx]
        )
        grp <- collapse::GRP(key_dt, c("u", "yj", "m"), sort = FALSE)
        groups <- collapse::gsplit(g = grp)
        for (g in seq_along(groups)) {
            rows <- idx[groups[[g]]]
            first <- rows[[1L]]
            res <- morpher__precip_summary_depth_checked(
                values[rows],
                units_vec[[first]],
                years_vec[[first]],
                month[[first]]
            )
            if (!isTRUE(res$ok)) {
                status[rows] <<- "unit_conversion_failed"
            }
            values[rows] <- res$value
        }
        values
    }

    convert_standard <- function(idx, values, from_vec, to_vec) {
        if (!length(idx)) {
            return(values)
        }
        key_dt <- data.table::data.table(
            from = from_vec[idx],
            to = to_vec[idx]
        )
        grp <- collapse::GRP(key_dt, c("from", "to"), sort = FALSE)
        groups <- collapse::gsplit(g = grp)
        for (g in seq_along(groups)) {
            rows <- idx[groups[[g]]]
            first <- rows[[1L]]
            to_u <- to_vec[[first]]
            res <- if (is.na(to_u) || !nzchar(to_u)) {
                physical_units__convert_checked(
                    values[rows],
                    from_vec[[first]],
                    "%",
                    quantity = "fraction"
                )
            } else {
                physical_units__convert_checked(
                    values[rows],
                    from_vec[[first]],
                    to_u,
                    step_seconds = 3600
                )
            }
            if (!isTRUE(res$ok)) {
                status[rows] <<- "unit_conversion_failed"
            }
            values[rows] <- res$value
        }
        values
    }

    # Precipitation rows: convert future, optional reference, and baseline depth.
    ok_pr <- which(is_precip & status == "ok")
    if (length(ok_pr)) {
        future_value <- convert_precip_summary(
            ok_pr,
            future_value,
            future_units,
            future_years_json
        )
        if (isTRUE(external_reference)) {
            ok_pr_ref <- which(is_precip & status == "ok")
            ref_value <- convert_precip_summary(
                ok_pr_ref,
                ref_value,
                ref_units,
                ref_years_json
            )
        }
        ok_pr_base <- which(is_precip & status == "ok")
        if (length(ok_pr_base)) {
            key_dt <- data.table::data.table(
                u = raw_base_units[ok_pr_base],
                m = month[ok_pr_base]
            )
            grp <- collapse::GRP(key_dt, c("u", "m"), sort = FALSE)
            groups <- collapse::gsplit(g = grp)
            for (g in seq_along(groups)) {
                rows <- ok_pr_base[groups[[g]]]
                first <- rows[[1L]]
                res <- morpher__baseline_precip_depth_checked(
                    base_value[rows],
                    raw_base_units[[first]],
                    month[[first]]
                )
                if (!isTRUE(res$ok)) {
                    status[rows] <- "unit_conversion_failed"
                }
                base_value[rows] <- res$value
            }
        }
        # A positive target cannot be allocated when the baseline EPW has no
        # wet hours for that month.
        dry_base <- is_precip &
            status == "ok" &
            !is.na(base_value) &
            base_value <= .Machine$double.eps &
            !is.na(future_value) &
            future_value > .Machine$double.eps
        status[dry_base] <- "dry_baseline_precip"
        if (isTRUE(external_reference)) {
            zero_ref <- is_precip &
                status == "ok" &
                !is.na(ref_value) &
                ref_value <= .Machine$double.eps &
                !is.na(future_value) &
                future_value > .Machine$double.eps
            status[zero_ref] <- "zero_reference_precip"
        }
    }

    # Standard non-precipitation rows: batch convert by unique (from, to) units.
    ok_std <- which(!is_precip & status == "ok")
    if (length(ok_std)) {
        future_value <- convert_standard(
            ok_std,
            future_value,
            future_units,
            base_units
        )
        if (isTRUE(external_reference)) {
            ok_std_ref <- which(!is_precip & status == "ok")
            ref_value <- convert_standard(
                ok_std_ref,
                ref_value,
                ref_units,
                base_units
            )
        }
    }

    list(
        status = status,
        future_value = future_value,
        reference_value = ref_value,
        base_value = base_value,
        base_units = base_units
    )
}
# }}}

# Compute the complete monthly morphing factor table purely from summary tables
# and recipe metadata using pre-aggregated joins and vectorized conversion.
# morph_planner__factor_rows {{{
morph_planner__factor_rows <- function(
    recipe,
    morph_id,
    climate,
    baseline,
    by,
    strict = TRUE,
    reference = NULL
) {
    if (
        !isTRUE(weather_method__capability(recipe, "supports_monthly_factors"))
    ) {
        # Distribution mappings are computed from full hourly series.
        # A monthly factor table would misrepresent this method.
        return(morph_planner__empty_factors())
    }
    rules <- morpher__recipe_rules(recipe)
    rules <- rules[rules[["required"]] & !rules[["derived"]]]
    climate <- data.table::as.data.table(climate)
    cases <- data.table::copy(collapse::funique(
        collapse::ss(climate, j = by, check = FALSE),
        sort = FALSE
    ))
    if (!nrow(cases)) {
        cli::cli_abort("No climate summary cases were found.")
    }
    if (!nrow(rules)) {
        return(morph_planner__empty_factors())
    }

    n_cases <- nrow(cases)
    n_rules <- nrow(rules)
    n_months <- 12L
    n_total <- n_cases * n_rules * n_months

    case_ids <- vapply(
        seq_len(n_cases),
        function(i) state__hash(morph_id, morpher__json(as.list(cases[i]))),
        character(1L)
    )
    rule_epw_fields <- as.character(rules[["epw_field"]])
    rule_variables <- vapply(
        seq_len(n_rules),
        function(j) morpher__rule_primary_variable(rules[j]),
        character(1L)
    )
    rule_methods <- as.character(rules[["method"]])
    rule_is_precip <- rule_epw_fields == "liquid_precip_depth" &
        rule_variables == "pr"
    rule_fallback_units <- vapply(rule_epw_fields, epw_file_unit, character(1L))

    reference_by <- morpher__reference_case_by(by)
    reference <- if (is.null(reference)) {
        data.table::data.table()
    } else {
        data.table::as.data.table(reference)
    }
    # A supplied reference summary selects CMIP6 change-factor mode;
    # otherwise each EPW monthly baseline value is the comparison.
    external_reference <- nrow(reference) > 0L

    # Filter and pool climate, reference, and baseline tables once before joining.
    fut_sub <- climate[
        climate[["variable_id"]] %in%
            rule_variables &
            as.integer(climate[["month"]]) %in% 1:12
    ]
    future_keys <- c(by, "variable_id", "month")
    future_agg <- morph_planner__pool_summary(fut_sub, future_keys, "future")

    ref_join_cols <- if (isTRUE(external_reference) && length(reference_by)) {
        intersect(reference_by, intersect(names(cases), names(reference)))
    } else {
        character()
    }
    ref_keys <- c(ref_join_cols, "variable_id", "month")
    ref_agg <- if (isTRUE(external_reference)) {
        ref_sub <- reference[
            reference[["variable_id"]] %in%
                rule_variables &
                as.integer(reference[["month"]]) %in% 1:12
        ]
        morph_planner__pool_summary(ref_sub, ref_keys, "ref")
    } else {
        NULL
    }

    baseline <- data.table::as.data.table(baseline)
    base_sub <- baseline[
        baseline[["epw_field"]] %in%
            rule_epw_fields &
            as.integer(baseline[["month"]]) %in% 1:12
    ]
    base_agg <- if (nrow(base_sub)) {
        b_work <- data.table::data.table(
            epw_field = state__chr(base_sub[["epw_field"]]),
            month = as.integer(base_sub[["month"]]),
            base_value = as.numeric(base_sub[["value"]]),
            raw_base_units = if ("units" %in% names(base_sub)) {
                state__chr(base_sub[["units"]])
            } else {
                rep.int(NA_character_, nrow(base_sub))
            },
            base_present = TRUE
        )
        collapse::funique(b_work, cols = c("epw_field", "month"), sort = FALSE)
    } else {
        data.table::data.table(
            epw_field = character(),
            month = integer(),
            base_value = numeric(),
            raw_base_units = character(),
            base_present = logical()
        )
    }

    # Pre-allocate the complete (case, rule, month) grid in deterministic order.
    case_idx <- rep(seq_len(n_cases), each = n_rules * n_months)
    rule_idx <- rep(rep(seq_len(n_rules), each = n_months), times = n_cases)
    month_vec <- rep.int(1:12, times = n_cases * n_rules)

    grid <- data.table::data.table(
        epw_field = rule_epw_fields[rule_idx],
        variable_id = rule_variables[rule_idx],
        month = month_vec
    )
    for (col in by) {
        data.table::set(
            grid,
            j = col,
            value = state__chr(cases[[col]])[case_idx]
        )
    }

    grid <- collapse::join(
        grid,
        future_agg,
        on = future_keys,
        how = "left",
        sort = FALSE,
        overid = 2L,
        verbose = 0L
    )
    if (isTRUE(external_reference)) {
        grid <- collapse::join(
            grid,
            ref_agg,
            on = ref_keys,
            how = "left",
            sort = FALSE,
            overid = 2L,
            verbose = 0L
        )
    }
    grid <- collapse::join(
        grid,
        base_agg,
        on = c("epw_field", "month"),
        how = "left",
        sort = FALSE,
        overid = 2L,
        verbose = 0L
    )

    has_future <- !is.na(grid[["future_present"]]) & grid[["future_present"]]
    has_ref <- if (isTRUE(external_reference)) {
        !is.na(grid[["ref_present"]]) & grid[["ref_present"]]
    } else {
        rep.int(FALSE, n_total)
    }
    has_base <- !is.na(grid[["base_present"]]) & grid[["base_present"]]

    status <- data.table::fcase(
        !has_future                           ,
        "missing_climate"                     ,
        isTRUE(external_reference) & !has_ref ,
        "missing_reference"                   ,
        !has_base                             ,
        "missing_baseline"                    ,
        default = "ok"
    )

    raw_base_units <- grid[["raw_base_units"]]
    base_units <- data.table::fifelse(
        is.na(raw_base_units) | !nzchar(raw_base_units),
        rule_fallback_units[rule_idx],
        raw_base_units
    )
    is_precip <- rule_is_precip[rule_idx]

    converted <- morph_planner__convert_factor_columns(
        is_precip = is_precip,
        status = status,
        external_reference = external_reference,
        future_value = grid[["future_value"]],
        future_units = grid[["future_units"]],
        future_years_json = grid[["future_years_json"]],
        ref_value = if (isTRUE(external_reference)) {
            grid[["ref_value"]]
        } else {
            rep.int(NA_real_, n_total)
        },
        ref_units = if (isTRUE(external_reference)) {
            grid[["ref_units"]]
        } else {
            rep.int(NA_character_, n_total)
        },
        ref_years_json = if (isTRUE(external_reference)) {
            grid[["ref_years_json"]]
        } else {
            rep.int(NA_character_, n_total)
        },
        base_value = grid[["base_value"]],
        base_units = base_units,
        raw_base_units = raw_base_units,
        month = month_vec
    )

    status <- converted$status
    future_value <- converted$future_value
    base_value <- converted$base_value
    base_units <- converted$base_units
    # Persist the effective reference even in EPW-baseline mode so factors
    # remain inspectable and reproducible.
    reference_value <- if (isTRUE(external_reference)) {
        converted$reference_value
    } else {
        base_value
    }

    delta <- data.table::fifelse(
        !is.na(future_value) & !is.na(reference_value),
        future_value - reference_value,
        NA_real_
    )
    alpha <- data.table::fifelse(
        status == "ok" &
            !is.na(reference_value) &
            abs(reference_value) > sqrt(.Machine$double.eps),
        future_value / reference_value,
        NA_real_
    )

    pick_case_col <- function(col) {
        if (col %in% names(cases)) {
            state__chr(cases[[col]])[case_idx]
        } else {
            rep.int(NA_character_, n_total)
        }
    }

    case_id_vec <- case_ids[case_idx]
    epw_field_vec <- rule_epw_fields[rule_idx]
    variable_id_vec <- rule_variables[rule_idx]

    data.table::data.table(
        factor_id = morph_store__hash_rows(
            morph_id,
            case_id_vec,
            epw_field_vec,
            variable_id_vec,
            month_vec
        ),
        morph_id = rep.int(morph_id, n_total),
        case_id = case_id_vec,
        epw_field = epw_field_vec,
        variable_id = variable_id_vec,
        source_id = pick_case_col("source_id"),
        experiment_id = pick_case_col("experiment_id"),
        variant_label = pick_case_col("variant_label"),
        period = pick_case_col("period"),
        month = month_vec,
        method = rule_methods[rule_idx],
        baseline = base_value,
        reference = reference_value,
        future = future_value,
        delta = delta,
        alpha = alpha,
        units = base_units,
        status = status
    )
}
# }}}

# Convert non-ok factor rows into structured morphing diagnostics using
# vectorized fcase() dispatch.
# morph_planner__factor_diagnostics {{{
morph_planner__factor_diagnostics <- function(
    factors,
    strict = TRUE,
    morph_id = NA_character_
) {
    factors <- data.table::as.data.table(factors)
    bad <- factors[factors[["status"]] != "ok"]
    if (!nrow(bad)) {
        return(morpher__empty_diagnostics())
    }
    severity <- if (isTRUE(strict)) "error" else "warning"
    st <- bad[["status"]]
    var_id <- as.character(bad[["variable_id"]])
    epw_fld <- as.character(bad[["epw_field"]])
    mo <- bad[["month"]]
    n <- nrow(bad)

    # Name the failed input boundary explicitly. A missing EPW monthly summary
    # must not be reported as a missing CMIP6 variable merely because both
    # prevent factor calculation.
    message <- data.table::fcase(
        st == "missing_climate"                                                                            ,
        sprintf("Future climate input %s is missing for month %s.", var_id, mo)                            ,
        st == "missing_reference"                                                                          ,
        sprintf("Historical climate reference %s is missing for month %s.", var_id, mo)                    ,
        st == "missing_baseline"                                                                           ,
        sprintf("Baseline EPW has no valid monthly value for %s in month %s.", epw_fld, mo)                ,
        st == "dry_baseline_precip"                                                                        ,
        sprintf("Baseline EPW has no wet hours for positive target precipitation in month %s.", mo)        ,
        st == "zero_reference_precip"                                                                      ,
        sprintf("Reference precipitation is zero while future precipitation is positive in month %s.", mo) ,
        st == "unit_conversion_failed"                                                                     ,
        sprintf("Morphing factor unit conversion failed for %s from %s.", epw_fld, var_id)                 ,
        default = sprintf(
            "Morphing factor is not available for %s from %s.",
            epw_fld,
            var_id
        )
    )

    action <- data.table::fcase(
        st == "missing_climate"                                                                                                      ,
        sprintf("Provide complete future climate input for %s.", var_id)                                                             ,
        st == "missing_reference"                                                                                                    ,
        sprintf("Provide complete Historical climate input for %s.", var_id)                                                         ,
        st == "missing_baseline"                                                                                                     ,
        sprintf("Use a baseline EPW with valid %s observations for this month.", epw_fld)                                            ,
        st == "dry_baseline_precip"                                                                                                  ,
        "Use a baseline EPW with wet hours for that month, or run in relaxed mode to keep it dry."                                   ,
        st == "zero_reference_precip"                                                                                                ,
        "Provide non-zero historical precipitation for that month, or run in relaxed mode to keep baseline precipitation unchanged." ,
        st == "unit_conversion_failed" & var_id == "pr"                                                                              ,
        "Use supported precipitation units such as kg m-2 s-1, or run in relaxed mode after correcting inputs."                      ,
        st == "unit_conversion_failed"                                                                                               ,
        "Use climate and baseline units that can be converted, or run in relaxed mode after correcting inputs."                      ,
        default = "Provide the missing climate or baseline input, or run in relaxed mode."
    )

    state__diagnostics_normalize(
        data.table::data.table(
            stage = rep.int("plan", n),
            severity = rep.int(severity, n),
            code = as.character(st),
            message = message,
            morph_id = rep.int(state__chr1(morph_id), n),
            case_id = as.character(bad[["case_id"]]),
            variable_id = var_id,
            epw_field = epw_fld,
            period = as.character(bad[["period"]]),
            month = as.integer(mo),
            action = action
        ),
        schema = STATE_MORPHER_DIAGNOSTIC_SCHEMA
    )
}
# }}}

# }}}

# vim: fdm=marker :
