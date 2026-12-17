#' @include shift-inspect.R product-id.R epw-morph-writer.R
NULL

# Output enrichment, DuckDB provenance lookup, stage fallback, and
# deterministic product_id assembly shared across ShiftOutputs, ShiftRun,
# ShiftBatch, and aggregated EPW manifests.

# Unwrap the underlying ShiftMorphed stage from a ShiftOutputs or ShiftMorphed
# handle, returning NULL when neither is present.
# shift_outputs_enrich__unwrap_morphed {{{
shift_outputs_enrich__unwrap_morphed <- function(stage) {
    if (
        !is.null(stage) &&
            S7::S7_inherits(stage, ShiftOutputs) &&
            S7::S7_inherits(stage@meta$morphed, ShiftMorphed)
    ) {
        return(stage@meta$morphed)
    }
    if (!is.null(stage) && S7::S7_inherits(stage, ShiftMorphed)) {
        return(stage)
    }
    NULL
}
# }}}

# Fill NA or empty-string slots in character vector `target` from non-empty
# entries in `source`.
# shift_outputs_enrich__fill_na_chr {{{
shift_outputs_enrich__fill_na_chr <- function(target, source) {
    missing <- is.na(target) | !nzchar(target)
    if (any(missing)) {
        valid <- !is.na(source) & nzchar(source)
        idx <- which(missing & valid)
        if (length(idx)) {
            target[idx] <- source[idx]
        }
    }
    target
}
# }}}

# Perform exact multi-column row matching from `target` into `ref` using a
# keyed data.table join, returning first-match integer row indices in `ref`
# (or NA_integer_ where unmatched). Eliminates delimiter-based string key
# concatenation and avoids NA-to-NA false matches when `ignore_na = TRUE`.
# shift_outputs_enrich__match_rows {{{
shift_outputs_enrich__match_rows <- function(
    target,
    ref,
    by,
    ignore_na = TRUE
) {
    n <- nrow(target)
    if (
        !n ||
            !nrow(ref) ||
            !length(by) ||
            !all(by %in% names(target)) ||
            !all(by %in% names(ref))
    ) {
        return(rep.int(NA_integer_, n))
    }
    lhs <- data.table::as.data.table(lapply(by, function(col) {
        as.character(target[[col]])
    }))
    data.table::setnames(lhs, by)
    rhs <- data.table::as.data.table(lapply(by, function(col) {
        as.character(ref[[col]])
    }))
    data.table::setnames(rhs, by)
    data.table::set(rhs, j = "..ref_idx", value = seq_len(nrow(rhs)))
    if (isTRUE(ignore_na)) {
        keep <- rep.int(TRUE, nrow(rhs))
        for (col in by) {
            vals <- rhs[[col]]
            keep <- keep & !is.na(vals) & nzchar(vals)
        }
        rhs <- rhs[keep]
        if (!nrow(rhs)) {
            return(rep.int(NA_integer_, n))
        }
    }
    rhs <- unique(rhs, by = by)
    idx <- collapse::fmatch(
        lhs,
        collapse::ss(rhs, j = by, check = FALSE),
        nomatch = NA_integer_,
        overid = 2L
    )
    rhs[["..ref_idx"]][idx]
}
# }}}

# Backfill missing or empty entries in character vector `target` from
# `ref[[col]]` matched via an exact multi-column join on `by`.
# shift_outputs_enrich__backfill_chr {{{
shift_outputs_enrich__backfill_chr <- function(
    target,
    outputs,
    ref,
    by,
    col
) {
    if (!anyNA(target) && all(nzchar(target))) {
        return(target)
    }
    if (!col %in% names(ref)) {
        return(target)
    }
    m <- shift_outputs_enrich__match_rows(outputs, ref, by)
    hit <- collapse::whichNA(m, invert = TRUE)
    if (length(hit)) {
        target[hit] <- shift_outputs_enrich__fill_na_chr(
            target[hit],
            as.character(ref[[col]][m[hit]])
        )
    }
    target
}
# }}}

# Backfill NULL slots in `period_years` list from `ref[[col]]` matched via an
# exact multi-column join on `by`, parsing years unless `preparsed = TRUE`.
# shift_outputs_enrich__backfill_years {{{
shift_outputs_enrich__backfill_years <- function(
    period_years,
    outputs,
    ref,
    by,
    col = "years_json",
    preparsed = FALSE
) {
    miss <- which(vapply(period_years, is.null, logical(1L)))
    if (!length(miss) || !col %in% names(ref)) {
        return(period_years)
    }
    m <- shift_outputs_enrich__match_rows(outputs[miss], ref, by)
    hit <- collapse::whichNA(m, invert = TRUE)
    for (k in hit) {
        yrs <- if (isTRUE(preparsed)) {
            ref[[col]][[m[[k]]]]
        } else {
            product_id__canonical_years(ref[[col]][[m[[k]]]])
        }
        if (length(yrs)) {
            period_years[[miss[[k]]]] <- yrs
        }
    }
    period_years
}
# }}}

# Expand `shift_run_case.exports_json` + scalar compatibility columns into a
# unified `output_id -> export_path` lookup table.
# shift_outputs_enrich__case_export_map {{{
shift_outputs_enrich__case_export_map <- function(cases_dt) {
    empty <- data.table::data.table(
        output_id = character(),
        export_path = character()
    )
    if (is.null(cases_dt) || !is.data.frame(cases_dt) || !nrow(cases_dt)) {
        return(empty)
    }
    cases_dt <- data.table::as.data.table(cases_dt)
    parts <- list()
    if ("exports_json" %in% names(cases_dt)) {
        raw <- as.character(cases_dt[["exports_json"]])
        has <- collapse::whichv(!is.na(raw) & nzchar(raw), TRUE)
        if (length(has)) {
            parts <- lapply(raw[has], shift_run_store__decode_case_exports)
        }
    }
    if (all(c("output_id", "export_path") %in% names(cases_dt))) {
        ids <- as.character(cases_dt[["output_id"]])
        paths <- as.character(cases_dt[["export_path"]])
        keep <- !is.na(ids) & nzchar(ids) & !is.na(paths) & nzchar(paths)
        if (any(keep)) {
            parts[[length(parts) + 1L]] <- data.table::data.table(
                output_id = ids[keep],
                export_path = paths[keep]
            )
        }
    }
    if (!length(parts)) {
        return(empty)
    }
    data.table::rbindlist(parts, use.names = TRUE)
}
# }}}

# Attach per-member `export_path` entries from `shift_run_case` (`exports_json`
# + scalar compatibility fields) and recover remaining multi-year paths for
# legacy rows without `exports_json` from `export_dir` + actual case layout.
# shift_outputs_enrich__attach_case_exports {{{
shift_outputs_enrich__attach_case_exports <- function(
    outputs,
    cases_dt,
    export_dir = NULL
) {
    n <- nrow(outputs)
    if (
        !n ||
            is.null(cases_dt) ||
            !is.data.frame(cases_dt) ||
            !nrow(cases_dt)
    ) {
        return(outputs)
    }
    if ("export_path" %in% names(outputs)) {
        existing <- as.character(outputs[["export_path"]])
        if (!anyNA(existing) && all(nzchar(existing))) {
            return(outputs)
        }
    }
    cases_dt <- data.table::as.data.table(cases_dt)
    shift_outputs_enrich__attach_export_path(
        outputs,
        shift_outputs_enrich__case_export_map(cases_dt),
        overwrite = FALSE
    )

    if (
        is.null(export_dir) ||
            !"path" %in% names(outputs) ||
            !"export_path" %in% names(cases_dt)
    ) {
        return(outputs)
    }
    cur_exp <- if ("export_path" %in% names(outputs)) {
        as.character(outputs[["export_path"]])
    } else {
        rep.int(NA_character_, n)
    }
    miss_idx <- collapse::whichv(is.na(cur_exp) | !nzchar(cur_exp), TRUE)
    if (!length(miss_idx)) {
        return(outputs)
    }
    case_exp <- as.character(cases_dt[["export_path"]])
    has_json <- if ("exports_json" %in% names(cases_dt)) {
        ej <- as.character(cases_dt[["exports_json"]])
        !is.na(ej) & nzchar(ej)
    } else {
        rep.int(FALSE, nrow(cases_dt))
    }
    is_done <- if ("status" %in% names(cases_dt)) {
        as.character(cases_dt[["status"]]) %in% "completed"
    } else {
        rep.int(TRUE, nrow(cases_dt))
    }
    legacy <- cases_dt[
        is_done & !is.na(case_exp) & nzchar(case_exp) & !has_json
    ]
    if (!nrow(legacy)) {
        return(outputs)
    }
    m <- shift_outputs_enrich__match_rows(
        outputs[miss_idx],
        legacy,
        c("source_id", "experiment_id", "variant_label", "period")
    )
    matched <- collapse::whichNA(m, invert = TRUE)
    if (!length(matched)) {
        return(outputs)
    }
    dir_vec <- if (length(export_dir) == n) {
        as.character(export_dir)
    } else {
        rep.int(state__chr1(export_dir[[1L]]), n)
    }
    uniq_dirs <- unique(state__chr_nonempty(dir_vec[miss_idx[matched]]))
    norm_dirs <- stats::setNames(store_normalize_path(uniq_dirs), uniq_dirs)
    leg_dirnames <- dirname(as.character(legacy[["export_path"]]))
    uniq_leg <- unique(state__chr_nonempty(leg_dirnames[m[matched]]))
    norm_leg <- stats::setNames(store_normalize_path(uniq_leg), uniq_leg)

    updated <- FALSE
    for (k in matched) {
        row_i <- miss_idx[[k]]
        dir_i <- state__nonempty_chr1(dir_vec[[row_i]], default = NULL)
        if (is.null(dir_i)) {
            next
        }
        leg_dir <- leg_dirnames[[m[[k]]]]
        sep_i <- !identical(
            unname(norm_leg[[leg_dir]]),
            unname(norm_dirs[[dir_i]])
        )
        cur_exp[[row_i]] <- store_normalize_path(
            shift_export__export_target_path(
                outputs[row_i],
                dir = dir_i,
                separate = sep_i
            )
        )
        updated <- TRUE
    }
    if (isTRUE(updated)) {
        data.table::set(outputs, j = "export_path", value = cur_exp)
    }
    outputs
}
# }}}

# Attach `export_path` onto `outputs` by matching `output_id` against
# `source_dt` (e.g., shift_run_case or cached ShiftOutputs metadata). With
# `overwrite = TRUE`, non-empty incoming paths replace existing values while
# preserving existing `export_path` entries when incoming values are NA.
# shift_outputs_enrich__attach_export_path {{{
shift_outputs_enrich__attach_export_path <- function(
    outputs,
    source_dt,
    overwrite = FALSE
) {
    if (
        !nrow(outputs) ||
            is.null(source_dt) ||
            !is.data.frame(source_dt) ||
            !nrow(source_dt) ||
            !all(c("output_id", "export_path") %in% names(source_dt)) ||
            !"output_id" %in% names(outputs)
    ) {
        return(outputs)
    }
    src <- data.table::as.data.table(source_dt)
    ids <- as.character(src[["output_id"]])
    src <- src[!is.na(ids) & nzchar(ids)]
    if (!nrow(src)) {
        return(outputs)
    }
    src <- unique(src, by = "output_id")
    m <- collapse::fmatch(outputs[["output_id"]], src[["output_id"]])
    exp_vals <- rep.int(NA_character_, nrow(outputs))
    hit <- collapse::whichNA(m, invert = TRUE)
    if (length(hit)) {
        exp_vals[hit] <- as.character(src[["export_path"]][m[hit]])
    }
    if ("export_path" %in% names(outputs)) {
        existing <- as.character(outputs[["export_path"]])
        exp_vals <- if (isTRUE(overwrite)) {
            shift_outputs_enrich__fill_na_chr(exp_vals, existing)
        } else {
            shift_outputs_enrich__fill_na_chr(existing, exp_vals)
        }
    }
    data.table::set(outputs, j = "export_path", value = exp_vals)
    outputs
}
# }}}

# Clear persisted export delivery columns on internal or pruned EPW rows.
# shift_outputs_enrich__clear_internal_export_fields {{{
shift_outputs_enrich__clear_internal_export_fields <- function(rows) {
    if (is.null(rows) || !is.data.frame(rows) || !nrow(rows)) {
        return(rows)
    }
    rows <- data.table::copy(data.table::as.data.table(rows))
    norm <- store_catalog__normalize_storage_state(
        rows,
        default_state = "internal",
        include_export = TRUE
    )
    idx <- collapse::whichv(
        norm[["storage_state"]] %in% c("internal", "pruned"),
        TRUE
    )
    if (!length(idx)) {
        return(rows)
    }
    if ("export_path" %in% names(rows)) {
        vals <- as.character(rows[["export_path"]])
        vals[idx] <- NA_character_
        data.table::set(rows, j = "export_path", value = vals)
    }
    if ("export_sha256" %in% names(rows)) {
        vals <- as.character(rows[["export_sha256"]])
        vals[idx] <- NA_character_
        data.table::set(rows, j = "export_sha256", value = vals)
    }
    if ("export_size" %in% names(rows)) {
        vals <- as.numeric(rows[["export_size"]])
        vals[idx] <- NA_real_
        data.table::set(rows, j = "export_size", value = vals)
    }
    rows
}
# }}}

# Keep internal-only ShiftOutputs stages isolated from later secondary exports
# that mutate shared epw_output rows in DuckDB.
# shift_outputs_enrich__strip_secondary_exports {{{
shift_outputs_enrich__strip_secondary_exports <- function(rows, stage) {
    if (
        is.null(rows) ||
            !is.data.frame(rows) ||
            !nrow(rows) ||
            !S7::S7_inherits(stage, ShiftOutputs) ||
            !is.null(stage@meta$export_dir)
    ) {
        return(rows)
    }
    cached <- stage@meta$outputs
    if (
        is.data.frame(cached) &&
            nrow(cached) &&
            "export_path" %in% names(cached) &&
            any(nzchar(state__chr_nonempty(cached[["export_path"]])))
    ) {
        return(rows)
    }
    shift_outputs_enrich__clear_internal_export_fields(rows)
}
# }}}

# Attach per-run export paths across all member EPW rows, recomputing targets
# from the run's output_dir and output_layout for store-internal future_epw
# outputs while clearing stale sibling exports on internal-only runs.
# shift_outputs_enrich__attach_run_export_paths {{{
shift_outputs_enrich__attach_run_export_paths <- function(
    outputs,
    run = NULL,
    cases = NULL
) {
    if (is.null(outputs) || !is.data.frame(outputs)) {
        return(data.table::data.table())
    }
    outputs <- data.table::copy(data.table::as.data.table(outputs))
    case_map <- shift_outputs_enrich__case_export_map(cases)
    outputs <- shift_outputs_enrich__attach_export_path(
        outputs,
        case_map,
        overwrite = TRUE
    )
    case_mapped_ids <- if (is.data.frame(case_map) && nrow(case_map)) {
        state__chr_nonempty(case_map[["output_id"]])
    } else {
        character()
    }
    if (!nrow(outputs) || is.null(run)) {
        return(outputs)
    }
    run_row <- if (S7::S7_inherits(run, ShiftRun)) {
        run@meta$run[1L]
    } else if (is.data.frame(run) && nrow(run)) {
        run[1L, , drop = FALSE]
    } else {
        NULL
    }
    if (is.null(run_row) || !nrow(run_row)) {
        return(outputs)
    }
    task_name <- if ("task" %in% names(run_row)) {
        state__nonempty_chr1(run_row[["task"]][[1L]], default = NULL)
    } else {
        NULL
    }
    if (!is.null(task_name) && !identical(task_name, "future_epw")) {
        return(outputs)
    }
    spec <- if ("spec_json" %in% names(run_row)) {
        shift_run_store__decode_json(
            state__nonempty_chr1(run_row[["spec_json"]][[1L]], ""),
            default = list(),
            strict = FALSE
        )
    } else {
        list()
    }
    run_dir <- if ("output_dir" %in% names(run_row)) {
        state__chr1(run_row[["output_dir"]][[1L]])
    } else {
        NA_character_
    }
    if ((is.na(run_dir) || !nzchar(run_dir)) && is.list(spec$epw)) {
        run_dir <- state__chr1(spec$epw$export_dir)
    }
    if (is.na(run_dir) || !nzchar(run_dir)) {
        return(shift_outputs_enrich__clear_internal_export_fields(outputs))
    }
    layout <- if (is.list(spec$control)) {
        state__nonempty_chr1(spec$control$output_layout, NULL)
    } else {
        NULL
    }
    separate <- !identical(layout, "flat")
    norm <- store_catalog__normalize_storage_state(
        outputs,
        default_state = "internal",
        include_export = TRUE
    )
    idx_int <- collapse::whichv(
        norm[["storage_state"]] %in% c("internal", "pruned"),
        TRUE
    )
    if (!length(idx_int)) {
        return(outputs)
    }
    exp_vals <- if ("export_path" %in% names(outputs)) {
        as.character(outputs[["export_path"]])
    } else {
        rep.int(NA_character_, nrow(outputs))
    }
    has_oid_col <- "output_id" %in% names(outputs)
    for (i in idx_int) {
        if (
            has_oid_col &&
                state__chr1(outputs[["output_id"]][[i]]) %in% case_mapped_ids &&
                !is.na(exp_vals[[i]]) &&
                nzchar(exp_vals[[i]])
        ) {
            next
        }
        target <- shift_export__export_target_path(
            outputs[i, , drop = FALSE],
            dir = run_dir,
            separate = separate
        )
        if (!is.na(target) && nzchar(target)) {
            exp_vals[[i]] <- normalizePath(
                path.expand(target),
                winslash = "/",
                mustWork = FALSE
            )
        }
    }
    data.table::set(outputs, j = "export_path", value = exp_vals)
    outputs
}
# }}}

# Ensure aggregated output manifests carry all six write-time QA columns with
# stable types, gracefully yielding NA for legacy receipts without QA metadata.
# shift_outputs_enrich__normalize_aggregated {{{
shift_outputs_enrich__normalize_aggregated <- function(agg) {
    out <- morph_store__normalize_output_qa(agg)
    n <- nrow(out)
    qa_scalars <- morph_writer__qa_scalars(out[["qa_json"]])
    for (nm in names(qa_scalars)) {
        if (!nm %in% names(out)) {
            data.table::set(out, j = nm, value = qa_scalars[[nm]])
        } else if (n) {
            cur <- suppressWarnings(as.integer(out[[nm]]))
            miss <- is.na(cur) & !is.na(qa_scalars[[nm]])
            if (any(miss)) {
                cur[miss] <- qa_scalars[[nm]][miss]
            }
            data.table::set(out, j = nm, value = cur)
        }
    }
    out[]
}
# }}}

# Resolve unique extraction_method, site_id, and grid_label per climate summary
# from persisted extraction-plan and file-catalog lineage so standalone
# ShiftOutputs, ShiftRun, and ShiftBatch derive identical product_id inputs.
# shift_outputs_enrich__summary_lineage {{{
shift_outputs_enrich__summary_lineage <- function(store, summary_ids) {
    empty <- list(
        by_summary = data.table::data.table(
            summary_id = character(),
            extraction_method = character(),
            site_id = character()
        ),
        grid_by_case = data.table::data.table(
            summary_id = character(),
            source_id = character(),
            experiment_id = character(),
            variant_label = character(),
            grid_label = character()
        ),
        grid_by_member = data.table::data.table(
            summary_id = character(),
            source_id = character(),
            variant_label = character(),
            grid_label = character()
        )
    )
    ids <- collapse::funique(
        state__chr_nonempty(summary_ids),
        sort = FALSE
    )
    if (is.null(store) || !length(ids)) {
        return(empty)
    }
    conn <- store__conn(store)
    lineage <- tryCatch(
        store_catalog__read_in(
            conn,
            "epw_climate_summary_plan",
            "summary_id",
            ids
        ),
        error = function(e) data.table::data.table()
    )
    if (!nrow(lineage)) {
        summary_rows <- tryCatch(
            store_catalog__read_in(
                conn,
                "epw_climate_summary",
                "summary_id",
                ids
            ),
            error = function(e) data.table::data.table()
        )
        if (
            nrow(summary_rows) &&
                all(c("summary_id", "plan_id") %in% names(summary_rows))
        ) {
            lineage <- unique(summary_rows[,
                c("summary_id", "plan_id"),
                with = FALSE
            ])
        }
    }
    if (!nrow(lineage)) {
        return(empty)
    }
    plan_ids <- collapse::funique(
        state__chr_nonempty(lineage[["plan_id"]]),
        sort = FALSE
    )
    if (!length(plan_ids)) {
        return(empty)
    }
    ep <- tryCatch(
        store_catalog__read_in(conn, "extraction_plan", "plan_id", plan_ids),
        error = function(e) data.table::data.table()
    )
    if (!nrow(ep)) {
        return(empty)
    }
    ep_cols <- intersect(
        c("plan_id", "file_key", "site_id", "method"),
        names(ep)
    )
    joined <- collapse::join(
        unique(lineage[, c("summary_id", "plan_id"), with = FALSE]),
        ep[, ep_cols, with = FALSE],
        on = "plan_id",
        how = "left",
        multiple = TRUE,
        verbose = 0L
    )
    single_nonempty <- function(x) {
        vals <- collapse::funique(state__chr_nonempty(x), sort = FALSE)
        if (length(vals) == 1L) vals[[1L]] else NA_character_
    }
    by_summary <- joined[,
        list(
            extraction_method = if ("method" %in% names(.SD)) {
                single_nonempty(.SD[["method"]])
            } else {
                NA_character_
            },
            site_id = if ("site_id" %in% names(.SD)) {
                single_nonempty(.SD[["site_id"]])
            } else {
                NA_character_
            }
        ),
        by = "summary_id"
    ]

    grid_by_case <- empty$grid_by_case
    grid_by_member <- empty$grid_by_member
    if ("file_key" %in% names(joined)) {
        file_keys <- collapse::funique(
            state__chr_nonempty(joined[["file_key"]]),
            sort = FALSE
        )
        if (length(file_keys)) {
            fc <- tryCatch(
                store_catalog__read_in(
                    conn,
                    "file_catalog",
                    "file_key",
                    file_keys
                ),
                error = function(e) data.table::data.table()
            )
            fc_cols <- intersect(
                c(
                    "file_key",
                    "source_id",
                    "experiment_id",
                    "variant_label",
                    "grid_label"
                ),
                names(fc)
            )
            if (
                nrow(fc) &&
                    all(
                        c(
                            "file_key",
                            "source_id",
                            "experiment_id",
                            "variant_label",
                            "grid_label"
                        ) %in%
                            fc_cols
                    )
            ) {
                fc_unique <- unique(fc[, fc_cols, with = FALSE])
                fc_joined <- collapse::join(
                    unique(joined[
                        !is.na(joined[["file_key"]]),
                        c("summary_id", "file_key"),
                        with = FALSE
                    ]),
                    fc_unique,
                    on = "file_key",
                    how = "inner",
                    multiple = TRUE,
                    verbose = 0L
                )
                if (nrow(fc_joined)) {
                    grid_by_case <- fc_joined[,
                        list(grid_label = single_nonempty(.SD[["grid_label"]])),
                        by = c(
                            "summary_id",
                            "source_id",
                            "experiment_id",
                            "variant_label"
                        )
                    ]
                    grid_by_member <- fc_joined[,
                        list(grid_label = single_nonempty(.SD[["grid_label"]])),
                        by = c("summary_id", "source_id", "variant_label")
                    ]
                }
            }
        }
    }
    list(
        by_summary = by_summary,
        grid_by_case = grid_by_case,
        grid_by_member = grid_by_member
    )
}
# }}}

# Populate output artifact SHA-256 checksums and file sizes from DuckDB
# `artifact` rows keyed by `artifact_id`.
# shift_outputs_enrich__artifacts {{{
shift_outputs_enrich__artifacts <- function(conn, outputs, sha256, file_size) {
    if (!"artifact_id" %in% names(outputs)) {
        return(list(sha256 = sha256, file_size = file_size))
    }
    art_ids <- collapse::funique(
        state__chr_nonempty(outputs[["artifact_id"]]),
        sort = FALSE
    )
    if (!length(art_ids)) {
        return(list(sha256 = sha256, file_size = file_size))
    }
    arts <- tryCatch(
        store_catalog__read_in(conn, "artifact", "artifact_id", art_ids),
        error = function(e) data.table::data.table()
    )
    if (!nrow(arts)) {
        return(list(sha256 = sha256, file_size = file_size))
    }
    m <- collapse::fmatch(outputs[["artifact_id"]], arts[["artifact_id"]])
    hit <- collapse::whichNA(m, invert = TRUE)
    if (length(hit)) {
        art_rows <- m[hit]
        is_sha256 <- tolower(as.character(
            arts[["checksum_type"]][art_rows]
        )) %in%
            "sha256"
        sha_vals <- rep.int(NA_character_, length(hit))
        if (any(is_sha256)) {
            sha_vals[is_sha256] <- as.character(
                arts[["checksum"]][art_rows[is_sha256]]
            )
        }
        sha256[hit] <- shift_outputs_enrich__fill_na_chr(sha256[hit], sha_vals)
        sz_vals <- as.numeric(arts[["size"]][art_rows])
        need_sz <- is.na(file_size[hit]) & !is.na(sz_vals)
        if (any(need_sz)) {
            file_size[hit[need_sz]] <- sz_vals[need_sz]
        }
    }
    list(sha256 = sha256, file_size = file_size)
}
# }}}

# Resolve canonical sorted integer `period_years` per output row from
# `epw_climate_summary` rows, preferring exact case matches before falling back
# to `(summary_id, period)`.
# shift_outputs_enrich__summary_period_years {{{
shift_outputs_enrich__summary_period_years <- function(
    summary_dt,
    outputs,
    summary_id_vec
) {
    n <- nrow(outputs)
    out <- vector("list", n)
    if (
        !n ||
            !nrow(summary_dt) ||
            !all(c("summary_id", "period", "years_json") %in% names(summary_dt))
    ) {
        return(out)
    }
    key_tbl <- data.table::data.table(summary_id = summary_id_vec)
    for (col in c("source_id", "experiment_id", "variant_label", "period")) {
        data.table::set(
            key_tbl,
            j = col,
            value = if (col %in% names(outputs)) {
                as.character(outputs[[col]])
            } else {
                rep.int(NA_character_, n)
            }
        )
    }

    case_cols <- c(
        "summary_id",
        "source_id",
        "experiment_id",
        "variant_label",
        "period"
    )
    if (all(case_cols %in% names(summary_dt))) {
        by_case <- summary_dt[,
            list(
                period_years = list(product_id__canonical_years(.SD[[
                    "years_json"
                ]]))
            ),
            by = case_cols
        ]
        out <- shift_outputs_enrich__backfill_years(
            out,
            key_tbl,
            by_case,
            case_cols,
            col = "period_years",
            preparsed = TRUE
        )
    }

    by_period <- summary_dt[,
        list(
            period_years = list(product_id__canonical_years(.SD[[
                "years_json"
            ]]))
        ),
        by = c("summary_id", "period")
    ]
    shift_outputs_enrich__backfill_years(
        out,
        key_tbl,
        by_period,
        c("summary_id", "period"),
        col = "period_years",
        preparsed = TRUE
    )
}
# }}}

# Resolve per-output canonical reference (`model_historical`) or observed
# summary (`observed_reference`) identities from persisted `epw_climate_summary`
# rows, keeping identities strictly path- and store-independent. For observed
# summaries, passes `variant_label` and `table_id` so persisted ERA5/reanalysis
# rows normalize to the exact same canonical reanalysis payload as `shift_era5()`.
# shift_outputs_enrich__summary_role_identities {{{
shift_outputs_enrich__summary_role_identities <- function(
    summary_dt,
    outputs,
    role_summary_ids,
    role = c("reference", "observed")
) {
    role <- match.arg(role)
    n <- nrow(outputs)
    out <- vector("list", n)
    if (!n || !nrow(summary_dt) || !"summary_id" %in% names(summary_dt)) {
        return(out)
    }

    col_or_null <- function(sd, col) {
        if (col %in% names(sd)) sd[[col]] else NULL
    }
    summarize_slice <- function(sd) {
        if (identical(role, "reference")) {
            product_id__resolve_reference_identity(list(
                experiment = col_or_null(sd, "experiment_id"),
                period = col_or_null(sd, "period"),
                years_json = col_or_null(sd, "years_json")
            ))
        } else {
            product_id__resolve_calibration_identity(list(
                source = col_or_null(sd, "source_id"),
                experiment = col_or_null(sd, "experiment_id"),
                variant_label = col_or_null(sd, "variant_label"),
                table_id = col_or_null(sd, "table_id"),
                period = col_or_null(sd, "period"),
                years_json = col_or_null(sd, "years_json"),
                variables = col_or_null(sd, "variable_id")
            ))
        }
    }

    if (
        identical(role, "reference") &&
            all(c("source_id", "variant_label") %in% names(summary_dt)) &&
            all(c("source_id", "variant_label") %in% names(outputs))
    ) {
        by_mem <- summary_dt[,
            list(identity = list(summarize_slice(.SD))),
            by = c("summary_id", "source_id", "variant_label")
        ]
        key_tbl <- data.table::data.table(
            summary_id = role_summary_ids,
            source_id = as.character(outputs[["source_id"]]),
            variant_label = as.character(outputs[["variant_label"]])
        )
        m_mem <- shift_outputs_enrich__match_rows(
            key_tbl,
            by_mem,
            c("summary_id", "source_id", "variant_label")
        )
        hit_mem <- collapse::whichNA(m_mem, invert = TRUE)
        for (i in hit_mem) {
            out[[i]] <- by_mem[["identity"]][[m_mem[[i]]]]
        }
    }

    miss <- which(
        vapply(out, is.null, logical(1L)) &
            !is.na(role_summary_ids) &
            nzchar(role_summary_ids)
    )
    if (length(miss)) {
        by_sum <- summary_dt[,
            list(identity = list(summarize_slice(.SD))),
            by = "summary_id"
        ]
        m_sum <- collapse::fmatch(
            role_summary_ids[miss],
            by_sum[["summary_id"]]
        )
        hit_sum <- collapse::whichNA(m_sum, invert = TRUE)
        for (k in hit_sum) {
            out[[miss[[k]]]] <- by_sum[["identity"]][[m_sum[[k]]]]
        }
    }
    out
}
# }}}

# Load morph-plan, EPW source, extraction lineage, and climate-summary
# provenance (target period years, model reference, and observed reference)
# from DuckDB for a batch of output rows.
# shift_outputs_enrich__morph_plans {{{
shift_outputs_enrich__morph_plans <- function(store, outputs, ctx) {
    n <- nrow(outputs)
    if (is.null(store) || !"morph_id" %in% names(outputs)) {
        return(ctx)
    }
    morph_ids <- collapse::funique(
        state__chr_nonempty(outputs[["morph_id"]]),
        sort = FALSE
    )
    if (!length(morph_ids)) {
        return(ctx)
    }
    conn <- store__conn(store)
    plans <- tryCatch(
        store_catalog__read_in(conn, "epw_morph_plan", "morph_id", morph_ids),
        error = function(e) data.table::data.table()
    )
    if (!nrow(plans)) {
        return(ctx)
    }
    m_plan <- collapse::fmatch(outputs[["morph_id"]], plans[["morph_id"]])
    hit_plan <- collapse::whichNA(m_plan, invert = TRUE)
    if (!length(hit_plan)) {
        return(ctx)
    }

    p_idx <- m_plan[hit_plan]
    ctx$recipe_json[hit_plan] <- as.character(plans[["recipe_json"]][p_idx])
    ctx$summary_id[hit_plan] <- as.character(plans[["summary_id"]][p_idx])
    ref_summary_id <- rep.int(NA_character_, n)
    if ("reference_summary_id" %in% names(plans)) {
        ref_summary_id[hit_plan] <- as.character(
            plans[["reference_summary_id"]][p_idx]
        )
    }

    uniq_plan_hashes <- vapply(
        seq_len(nrow(plans)),
        function(k) {
            state__hash(
                "morph_plan_config",
                plans[["recipe_json"]][[k]],
                plans[["by_json"]][[k]],
                if (isTRUE(plans[["strict"]][[k]])) {
                    "strict=true"
                } else {
                    "strict=false"
                }
            )
        },
        character(1L)
    )
    ctx$plan_config_hash[hit_plan] <- uniq_plan_hashes[p_idx]

    # Resolve observed_summary_id links registered for these morph plans.
    obs_summary_id <- rep.int(NA_character_, n)
    obs_links <- tryCatch(
        store_catalog__read_in(
            conn,
            "epw_morph_observed_reference",
            "morph_id",
            morph_ids
        ),
        error = function(e) data.table::data.table()
    )
    if (nrow(obs_links) && "observed_summary_id" %in% names(obs_links)) {
        m_obs <- collapse::fmatch(
            outputs[["morph_id"]],
            obs_links[["morph_id"]]
        )
        hit_obs <- collapse::whichNA(m_obs, invert = TRUE)
        if (length(hit_obs)) {
            obs_summary_id[hit_obs] <- as.character(
                obs_links[["observed_summary_id"]][m_obs[hit_obs]]
            )
        }
    }

    # Resolve baseline EPW checksum and site_id from epw_source.
    epw_ids <- collapse::funique(
        state__chr_nonempty(plans[["epw_id"]]),
        sort = FALSE
    )
    if (length(epw_ids)) {
        sources <- tryCatch(
            store_catalog__read_in(conn, "epw_source", "epw_id", epw_ids),
            error = function(e) data.table::data.table()
        )
        if (nrow(sources)) {
            epw_vec <- plans[["epw_id"]][p_idx]
            m_src <- collapse::fmatch(epw_vec, sources[["epw_id"]])
            hit_src <- collapse::whichNA(m_src, invert = TRUE)
            if (length(hit_src)) {
                out_pos <- hit_plan[hit_src]
                src_pos <- m_src[hit_src]
                ctx$baseline_epw_sha256[
                    out_pos
                ] <- shift_outputs_enrich__fill_na_chr(
                    ctx$baseline_epw_sha256[out_pos],
                    as.character(sources[["checksum"]][src_pos])
                )
                ctx$site_id[out_pos] <- shift_outputs_enrich__fill_na_chr(
                    ctx$site_id[out_pos],
                    as.character(sources[["site_id"]][src_pos])
                )
            }
        }
    }

    # Resolve extraction_method, site_id, and grid_label via extraction lineage.
    lineage <- shift_outputs_enrich__summary_lineage(
        store,
        plans[["summary_id"]]
    )
    if (nrow(lineage$by_summary)) {
        m_sum <- collapse::fmatch(
            ctx$summary_id,
            lineage$by_summary[["summary_id"]]
        )
        hit_sum <- collapse::whichNA(m_sum, invert = TRUE)
        if (length(hit_sum)) {
            s_pos <- m_sum[hit_sum]
            ctx$extraction_method[
                hit_sum
            ] <- shift_outputs_enrich__fill_na_chr(
                ctx$extraction_method[hit_sum],
                lineage$by_summary[["extraction_method"]][s_pos]
            )
            ctx$site_id[hit_sum] <- shift_outputs_enrich__fill_na_chr(
                ctx$site_id[hit_sum],
                lineage$by_summary[["site_id"]][s_pos]
            )
        }
    }

    key_tbl <- data.table::data.table(summary_id = ctx$summary_id)
    for (col in c("source_id", "experiment_id", "variant_label")) {
        if (col %in% names(outputs)) {
            data.table::set(key_tbl, j = col, value = outputs[[col]])
        }
    }
    if (nrow(lineage$grid_by_case)) {
        ctx$grid_label <- shift_outputs_enrich__backfill_chr(
            ctx$grid_label,
            key_tbl,
            lineage$grid_by_case,
            c("summary_id", "source_id", "experiment_id", "variant_label"),
            "grid_label"
        )
    }
    if (nrow(lineage$grid_by_member)) {
        ctx$grid_label <- shift_outputs_enrich__backfill_chr(
            ctx$grid_label,
            key_tbl,
            lineage$grid_by_member,
            c("summary_id", "source_id", "variant_label"),
            "grid_label"
        )
    }

    # Read target, reference, and observed climate summary rows in one query
    # to recover period_years, reference identity, and observed summary identity.
    all_summary_ids <- collapse::funique(
        state__chr_nonempty(c(
            ctx$summary_id,
            ref_summary_id,
            obs_summary_id
        )),
        sort = FALSE
    )
    if (length(all_summary_ids)) {
        cs_rows <- tryCatch(
            store_catalog__read_in(
                conn,
                "epw_climate_summary",
                "summary_id",
                all_summary_ids
            ),
            error = function(e) data.table::data.table()
        )
        if (nrow(cs_rows)) {
            ctx$period_years <- shift_outputs_enrich__summary_period_years(
                cs_rows,
                outputs,
                ctx$summary_id
            )
            ctx$db_reference <- shift_outputs_enrich__summary_role_identities(
                cs_rows,
                outputs,
                ref_summary_id,
                role = "reference"
            )
            ctx$db_calibration <- shift_outputs_enrich__summary_role_identities(
                cs_rows,
                outputs,
                obs_summary_id,
                role = "observed"
            )
        }
    }
    ctx
}
# }}}

# Read the persisted morph step specification for a standalone staged ShiftRun
# (where shift_run.spec_json holds the root collect/extract spec instead of
# morph arguments) so reference and calibration specs remain recoverable.
# shift_outputs_enrich__read_morph_step_spec {{{
shift_outputs_enrich__read_morph_step_spec <- function(conn, run_id) {
    run_id <- state__nonempty_chr1(run_id, default = NULL)
    if (is.null(conn) || is.null(run_id)) {
        return(NULL)
    }
    steps <- tryCatch(
        store_catalog__read_where(
            conn,
            "shift_run_step",
            list(run_id = run_id, task = "morph")
        ),
        error = function(e) data.table::data.table()
    )
    if (!nrow(steps) || !"spec_json" %in% names(steps)) {
        return(NULL)
    }
    if ("ordinal" %in% names(steps)) {
        data.table::setorderv(steps, "ordinal", order = -1L, na.last = TRUE)
    }
    shift_run_store__decode_json(steps[["spec_json"]][[1L]], default = list())
}
# }}}

# Resolve run-level provenance (package_version, config_hash, site/baseline/
# extraction fallbacks, and reference/calibration/period specs) from an
# in-memory ShiftRun or persisted shift_run (+ morph step) records.
# shift_outputs_enrich__run_context {{{
shift_outputs_enrich__run_context <- function(
    store,
    outputs,
    run,
    stage,
    ctx
) {
    n <- nrow(outputs)
    conn <- if (!is.null(store)) store__conn(store) else NULL
    run_row <- NULL
    if (
        !is.null(run) &&
            S7::S7_inherits(run, ShiftRun) &&
            is.data.frame(run@meta$run) &&
            nrow(run@meta$run)
    ) {
        run_row <- run@meta$run[1L]
    } else if (!is.null(conn)) {
        run_id_hint <- if (
            !is.null(stage) && S7::S7_inherits(stage, ShiftStage)
        ) {
            state__nonempty_chr1(stage@ids$run_id, default = NULL)
        } else {
            NULL
        }
        if (!is.null(run_id_hint)) {
            sr <- tryCatch(
                store_catalog__read_in(
                    conn,
                    "shift_run",
                    "run_id",
                    run_id_hint
                ),
                error = function(e) data.table::data.table()
            )
            if (nrow(sr)) {
                run_row <- sr[1L]
            }
        }
    }

    apply_run_row <- function(ctx, row_dt, target_idx) {
        if (is.null(row_dt) || !nrow(row_dt) || !length(target_idx)) {
            return(ctx)
        }
        if ("package_version" %in% names(row_dt)) {
            pv <- state__chr1(row_dt[["package_version"]][[1L]])
            ctx$package_version[
                target_idx
            ] <- shift_outputs_enrich__fill_na_chr(
                ctx$package_version[target_idx],
                rep.int(pv, length(target_idx))
            )
        }
        if ("spec_hash" %in% names(row_dt)) {
            sh <- state__chr1(row_dt[["spec_hash"]][[1L]])
            ctx$config_hash[target_idx] <- shift_outputs_enrich__fill_na_chr(
                ctx$config_hash[target_idx],
                rep.int(sh, length(target_idx))
            )
        }
        spec <- if ("spec_json" %in% names(row_dt)) {
            shift_run_store__decode_json(
                row_dt[["spec_json"]][[1L]],
                default = list()
            )
        } else {
            list()
        }
        if ("output_dir" %in% names(row_dt)) {
            exp_dir <- state__nonempty_chr1(
                row_dt[["output_dir"]][[1L]],
                default = NULL
            )
            if (!is.null(exp_dir)) {
                ctx$run_export_dir[
                    target_idx
                ] <- shift_outputs_enrich__fill_na_chr(
                    ctx$run_export_dir[target_idx],
                    rep.int(exp_dir, length(target_idx))
                )
            }
        }
        # For standalone staged runs whose root task is not future_epw, also
        # read the morph step spec so reference/calibration specs stay aligned.
        task_name <- if ("task" %in% names(row_dt)) {
            state__nonempty_chr1(row_dt[["task"]][[1L]], default = NULL)
        } else {
            NULL
        }
        morph_spec <- NULL
        if (
            !is.null(conn) &&
                !identical(task_name, "future_epw") &&
                "run_id" %in% names(row_dt)
        ) {
            morph_spec <- shift_outputs_enrich__read_morph_step_spec(
                conn,
                row_dt[["run_id"]][[1L]]
            )
        }
        if (is.list(spec$site)) {
            spec_site <- state__chr1(spec$site$id)
            if (!is.na(spec_site) && nzchar(spec_site)) {
                ctx$site_id[target_idx] <- shift_outputs_enrich__fill_na_chr(
                    ctx$site_id[target_idx],
                    rep.int(spec_site, length(target_idx))
                )
            }
            spec_bsha <- state__chr1(spec$site$identity$checksum)
            if (!is.na(spec_bsha) && nzchar(spec_bsha)) {
                ctx$baseline_epw_sha256[
                    target_idx
                ] <- shift_outputs_enrich__fill_na_chr(
                    ctx$baseline_epw_sha256[target_idx],
                    rep.int(spec_bsha, length(target_idx))
                )
            }
        }
        spec_em <- state__chr1(state__coalesce(
            spec$control$extraction_method,
            spec$extraction_method
        ))
        if (!is.na(spec_em) && nzchar(spec_em)) {
            ctx$extraction_method[
                target_idx
            ] <- shift_outputs_enrich__fill_na_chr(
                ctx$extraction_method[target_idx],
                rep.int(spec_em, length(target_idx))
            )
        }

        ref_spec_raw <- state__coalesce(
            spec$reference,
            if (is.list(morph_spec)) morph_spec$reference else NULL
        )
        ref_spec_norm <- product_id__resolve_reference_identity(ref_spec_raw)
        cal_spec_raw <- state__coalesce(
            spec$observed_reference,
            state__coalesce(
                spec$calibration,
                if (is.list(morph_spec)) {
                    state__coalesce(
                        morph_spec$calibration,
                        morph_spec$observed_reference
                    )
                } else {
                    NULL
                }
            )
        )
        cal_spec_norm <- product_id__resolve_calibration_identity(cal_spec_raw)
        tr_spec <- state__coalesce(
            spec$transform,
            if (is.list(morph_spec)) morph_spec$transform else NULL
        )
        if (is.null(ctx$run_transform_spec) && is.list(tr_spec)) {
            ctx$run_transform_spec <- tr_spec
        }
        for (idx in target_idx) {
            if (is.null(ctx$spec_reference[[idx]]) && !is.null(ref_spec_norm)) {
                ctx$spec_reference[[idx]] <- ref_spec_norm
            }
            if (
                is.null(ctx$spec_calibration[[idx]]) && !is.null(cal_spec_norm)
            ) {
                ctx$spec_calibration[[idx]] <- cal_spec_norm
            }
            if (
                is.null(ctx$period_years[[idx]]) &&
                    is.list(spec$periods) &&
                    "period" %in% names(outputs)
            ) {
                per_name <- state__nonempty_chr1(
                    outputs[["period"]][[idx]],
                    default = NULL
                )
                if (!is.null(per_name) && !is.null(spec$periods[[per_name]])) {
                    ctx$period_years[[idx]] <- product_id__canonical_years(
                        spec$periods[[per_name]]
                    )
                }
            }
        }
        ctx
    }

    if (!is.null(run_row)) {
        ctx <- apply_run_row(ctx, run_row, seq_len(n))
    } else if (!is.null(conn) && "morph_id" %in% names(outputs)) {
        morph_ids <- collapse::funique(
            state__chr_nonempty(outputs[["morph_id"]]),
            sort = FALSE
        )
        if (length(morph_ids)) {
            sr_rows <- tryCatch(
                store_catalog__read_in(
                    conn,
                    "shift_run",
                    "morph_id",
                    morph_ids
                ),
                error = function(e) data.table::data.table()
            )
            if (nrow(sr_rows)) {
                if ("updated_at" %in% names(sr_rows)) {
                    data.table::setorderv(
                        sr_rows,
                        "updated_at",
                        order = -1L,
                        na.last = TRUE
                    )
                }
                sr_rows <- unique(sr_rows, by = "morph_id")
                for (k in seq_len(nrow(sr_rows))) {
                    hit_sr <- collapse::whichv(
                        outputs[["morph_id"]],
                        sr_rows[["morph_id"]][[k]]
                    )
                    ctx <- apply_run_row(ctx, sr_rows[k], hit_sr)
                }
            }
        }
    }
    ctx
}
# }}}

# Apply export_path, fallback grid_label, and fallback period_years from
# `shift_run_case` rows onto output rows using multi-column matching.
# shift_outputs_enrich__cases {{{
shift_outputs_enrich__cases <- function(outputs, cases, ctx, run = NULL) {
    if (is.null(cases) || !is.data.frame(cases) || !nrow(cases)) {
        return(ctx)
    }
    cases_dt <- data.table::as.data.table(cases)
    if (is.null(run)) {
        shift_outputs_enrich__attach_case_exports(
            outputs,
            cases_dt,
            export_dir = ctx$run_export_dir
        )
    }

    key_sets <- list(
        "output_id",
        c("source_id", "experiment_id", "variant_label", "period")
    )
    for (by in key_sets) {
        ctx$grid_label <- shift_outputs_enrich__backfill_chr(
            ctx$grid_label,
            outputs,
            cases_dt,
            by,
            "grid_label"
        )
        ctx$period_years <- shift_outputs_enrich__backfill_years(
            ctx$period_years,
            outputs,
            cases_dt,
            by,
            "years_json"
        )
    }
    ctx
}
# }}}

# Recover missing site, baseline checksum, extraction method, grid_label,
# period_years, reference, and calibration metadata from an in-memory
# ShiftOutputs -> ShiftMorphed stage when DuckDB is unavailable (no-store
# fallback), ensuring identical product_id inputs to the store-backed path.
# shift_outputs_enrich__stage_fallback {{{
shift_outputs_enrich__stage_fallback <- function(stage, outputs, ctx) {
    morphed <- shift_outputs_enrich__unwrap_morphed(stage)
    if (is.null(morphed)) {
        return(ctx)
    }
    n <- nrow(outputs)
    climate <- morphed@meta$climate
    site_obj <- if (
        S7::S7_inherits(climate, ShiftClimate) &&
            S7::S7_inherits(climate@meta$site, ShiftSite)
    ) {
        climate@meta$site
    } else {
        NULL
    }

    if (anyNA(ctx$site_id)) {
        fb_site <- if (!is.null(site_obj)) {
            state__nonempty_chr1(site_obj@id, default = NA_character_)
        } else if (
            is.data.frame(morphed@meta$climate_summary) &&
                "site_id" %in% names(morphed@meta$climate_summary)
        ) {
            vals <- collapse::funique(
                state__chr_nonempty(morphed@meta$climate_summary[["site_id"]]),
                sort = FALSE
            )
            if (length(vals) == 1L) vals[[1L]] else NA_character_
        } else {
            NA_character_
        }
        if (!is.na(fb_site)) {
            ctx$site_id <- shift_outputs_enrich__fill_na_chr(
                ctx$site_id,
                rep.int(fb_site, n)
            )
        }
    }

    if (anyNA(ctx$baseline_epw_sha256)) {
        epw_src <- state__coalesce(
            morphed@meta$baseline,
            if (!is.null(site_obj)) site_obj@epw else NULL
        )
        if (S7::S7_inherits(epw_src, ShiftSite)) {
            epw_src <- epw_src@epw
        }
        epw_path <- if (is.character(epw_src) && length(epw_src) == 1L) {
            epw_src
        } else if (inherits(epw_src, "EpwFile")) {
            tryCatch(epw_src$path(), error = function(e) NULL)
        } else {
            NULL
        }
        if (
            is.character(epw_path) &&
                length(epw_path) == 1L &&
                !is.na(epw_path) &&
                nzchar(epw_path) &&
                file.exists(epw_path)
        ) {
            bsha <- tryCatch(
                state__checksum_file(epw_path, "sha256"),
                error = function(e) NA_character_
            )
            if (!is.na(bsha)) {
                ctx$baseline_epw_sha256 <- shift_outputs_enrich__fill_na_chr(
                    ctx$baseline_epw_sha256,
                    rep.int(bsha, n)
                )
            }
        }
    }

    if (
        anyNA(ctx$extraction_method) && S7::S7_inherits(climate, ShiftClimate)
    ) {
        fb_em <- NA_character_
        if (
            is.data.frame(climate@meta$plan) &&
                "method" %in% names(climate@meta$plan)
        ) {
            vals <- collapse::funique(
                state__chr_nonempty(climate@meta$plan[["method"]]),
                sort = FALSE
            )
            if (length(vals) == 1L) {
                fb_em <- vals[[1L]]
            }
        }
        if (is.na(fb_em)) {
            fb_em <- state__chr1(climate@meta$extraction_method)
        }
        if (!is.na(fb_em) && nzchar(fb_em)) {
            ctx$extraction_method <- shift_outputs_enrich__fill_na_chr(
                ctx$extraction_method,
                rep.int(fb_em, n)
            )
        }
    }

    if (
        anyNA(ctx$grid_label) &&
            !is.null(stage) &&
            S7::S7_inherits(stage, ShiftOutputs) &&
            is.data.frame(stage@meta$outputs) &&
            nrow(stage@meta$outputs) &&
            "grid_label" %in% names(stage@meta$outputs)
    ) {
        cached_dt <- data.table::as.data.table(stage@meta$outputs)
        by_cols <- if (
            "output_id" %in% names(cached_dt) && "output_id" %in% names(outputs)
        ) {
            "output_id"
        } else {
            c("source_id", "experiment_id", "variant_label", "period")
        }
        ctx$grid_label <- shift_outputs_enrich__backfill_chr(
            ctx$grid_label,
            outputs,
            cached_dt,
            by_cols,
            "grid_label"
        )
    }

    if (anyNA(ctx$grid_label) && S7::S7_inherits(climate, ShiftClimate)) {
        ds_obj <- if (
            S7::S7_inherits(climate@meta$files, ShiftFiles) &&
                !is.null(climate@meta$files@meta$datasets)
        ) {
            climate@meta$files@meta$datasets
        } else {
            NULL
        }
        ds_tbl <- if (!is.null(ds_obj) && is.function(ds_obj$data)) {
            tryCatch(
                data.table::as.data.table(ds_obj$data()),
                error = function(e) data.table::data.table()
            )
        } else {
            data.table::data.table()
        }
        if (nrow(ds_tbl) && "grid_label" %in% names(ds_tbl)) {
            ctx$grid_label <- shift_outputs_enrich__backfill_chr(
                ctx$grid_label,
                outputs,
                ds_tbl,
                c("source_id", "experiment_id", "variant_label"),
                "grid_label"
            )
        }
    }

    # Recover target period_years from in-memory climate_summary or periods.
    cs_mem <- morphed@meta$climate_summary
    if (
        is.data.frame(cs_mem) &&
            nrow(cs_mem) &&
            all(c("period", "years_json") %in% names(cs_mem))
    ) {
        cs_dt <- data.table::as.data.table(cs_mem)
        by_per <- cs_dt[,
            list(
                period_years = list(product_id__canonical_years(.SD[[
                    "years_json"
                ]]))
            ),
            by = "period"
        ]
        ctx$period_years <- shift_outputs_enrich__backfill_years(
            ctx$period_years,
            outputs,
            by_per,
            "period",
            col = "period_years",
            preparsed = TRUE
        )
    }
    miss_yr <- which(vapply(ctx$period_years, is.null, logical(1L)))
    if (
        length(miss_yr) &&
            S7::S7_inherits(climate, ShiftClimate) &&
            is.data.frame(climate@meta$periods) &&
            all(c("period", "year") %in% names(climate@meta$periods)) &&
            "period" %in% names(outputs)
    ) {
        per_dt <- data.table::as.data.table(climate@meta$periods)
        for (i in miss_yr) {
            per_name <- state__nonempty_chr1(
                outputs[["period"]][[i]],
                default = NULL
            )
            if (!is.null(per_name)) {
                yrs <- product_id__canonical_years(
                    per_dt[["year"]][per_dt[["period"]] == per_name]
                )
                if (length(yrs)) {
                    ctx$period_years[[i]] <- yrs
                }
            }
        }
    }

    # Recover reference identity from ShiftMorphed metadata when absent.
    ref_obj <- morphed@meta$reference
    ref_spec_obj <- morphed@meta$reference_spec
    ref_periods <- morphed@meta$reference_periods
    if (!is.null(ref_obj) || !is.null(ref_spec_obj) || !is.null(ref_periods)) {
        per_info <- product_id__extract_periods(ref_periods)
        ref_exp <- NULL
        if (S7::S7_inherits(ref_spec_obj, ShiftReferenceSpec)) {
            ref_exp <- c(ref_exp, ref_spec_obj@experiment)
            sp_per <- product_id__extract_periods(ref_spec_obj@periods)
            per_info$period <- c(per_info$period, sp_per$period)
            per_info$years <- c(per_info$years, sp_per$years)
        }
        if (S7::S7_inherits(ref_obj, ShiftReferenceSpec)) {
            ref_exp <- c(ref_exp, ref_obj@experiment)
            sp_per <- product_id__extract_periods(ref_obj@periods)
            per_info$period <- c(per_info$period, sp_per$period)
            per_info$years <- c(per_info$years, sp_per$years)
        } else if (S7::S7_inherits(ref_obj, ShiftClimate)) {
            ref_exp <- c(ref_exp, shift_stage__value(ref_obj, "experiment"))
            if (is.null(per_info$years)) {
                sp_per <- product_id__extract_periods(ref_obj@meta$periods)
                per_info$period <- c(per_info$period, sp_per$period)
                per_info$years <- c(per_info$years, sp_per$years)
            }
        }
        fb_ref <- product_id__resolve_reference_identity(list(
            experiment = ref_exp,
            period = per_info$period,
            years = per_info$years
        ))
        if (!is.null(fb_ref)) {
            for (i in seq_len(n)) {
                if (is.null(ctx$spec_reference[[i]])) {
                    ctx$spec_reference[[i]] <- fb_ref
                }
            }
        }
    }

    # Recover calibration / observed_reference identity from ShiftMorphed.
    obs_obj <- morphed@meta$observed_reference
    obs_spec_obj <- morphed@meta$observed_reference_spec
    obs_periods <- morphed@meta$observed_periods
    if (!is.null(obs_obj) || !is.null(obs_spec_obj)) {
        fb_cal <- if (S7::S7_inherits(obs_spec_obj, ShiftReanalysisSpec)) {
            product_id__resolve_calibration_identity(obs_spec_obj)
        } else if (S7::S7_inherits(obs_obj, ShiftReanalysisSpec)) {
            product_id__resolve_calibration_identity(obs_obj)
        } else if (S7::S7_inherits(obs_obj, ShiftClimate)) {
            if (S7::S7_inherits(obs_obj@meta$source, ShiftReanalysisSpec)) {
                product_id__resolve_calibration_identity(obs_obj@meta$source)
            } else {
                per_info <- product_id__extract_periods(state__coalesce(
                    obs_periods,
                    obs_obj@meta$periods
                ))
                product_id__resolve_calibration_identity(list(
                    source = shift_stage__value(obs_obj, "source"),
                    experiment = shift_stage__value(obs_obj, "experiment"),
                    table_id = obs_obj@meta$dataset_id,
                    period = per_info$period,
                    years = per_info$years,
                    variables = shift_stage__variables(obs_obj)
                ))
            }
        } else {
            product_id__resolve_calibration_identity(state__coalesce(
                obs_spec_obj,
                obs_obj
            ))
        }
        if (!is.null(fb_cal)) {
            for (i in seq_len(n)) {
                if (is.null(ctx$spec_calibration[[i]])) {
                    ctx$spec_calibration[[i]] <- fb_cal
                }
            }
        }
    }
    ctx
}
# }}}

# Resolve the canonical fallback transform identity when `epw_morph_plan.recipe_json`
# is unavailable (no-store fallback), deriving the exact same recipe fields
# (`backend`, `profile`, `methods`, `policy`, `options`) via `transform__recipe()`
# and `morpher__json()` so store-backed and no-store product_ids match identically.
# shift_outputs_enrich__fallback_transform {{{
shift_outputs_enrich__fallback_transform <- function(
    stage,
    run_transform_spec
) {
    morphed <- shift_outputs_enrich__unwrap_morphed(stage)

    from_transform <- function(tr, recipe = NULL) {
        rec <- if (inherits(recipe, "epw_morph_recipe")) {
            recipe
        } else {
            tryCatch(transform__recipe(tr), error = function(e) NULL)
        }
        if (inherits(rec, "epw_morph_recipe")) {
            return(product_id__resolve_transform_identity(
                recipe = as.character(morpher__json(rec)),
                method = tr@method,
                scale = tr@scale,
                reconstruction = tr@reconstruction
            ))
        }
        product_id__resolve_transform_identity(
            recipe = list(
                name = tr@recipe,
                recipe_version = tr@recipe_version,
                options = unclass(tr@options)
            ),
            method = tr@method,
            scale = tr@scale,
            reconstruction = tr@reconstruction
        )
    }

    if (!is.null(morphed)) {
        if (S7::S7_inherits(morphed@meta$transform, WeatherTransformSpec)) {
            return(from_transform(
                morphed@meta$transform,
                recipe = morphed@meta$recipe
            ))
        }
        if (inherits(morphed@meta$recipe, "epw_morph_recipe")) {
            return(product_id__resolve_transform_identity(
                recipe = as.character(morpher__json(morphed@meta$recipe))
            ))
        }
    }

    if (is.list(run_transform_spec)) {
        restored <- tryCatch(
            transform__from_spec(run_transform_spec),
            error = function(e) NULL
        )
        if (S7::S7_inherits(restored, WeatherTransformSpec)) {
            return(from_transform(restored))
        }
        rec_name <- state__nonempty_chr1(
            run_transform_spec$recipe,
            default = NULL
        )
        rec_ver <- suppressWarnings(as.integer(
            run_transform_spec$recipe_version
        ))
        built <- if (!is.null(rec_name)) {
            tryCatch(
                {
                    resolved <- recipe__resolve(
                        rec_name,
                        version = if (length(rec_ver) && !is.na(rec_ver)) {
                            rec_ver[[1L]]
                        } else {
                            NULL
                        }
                    )
                    morpher__build_recipe(
                        name = rec_name,
                        options = state__coalesce(
                            run_transform_spec$options,
                            list()
                        ),
                        resolved = resolved
                    )
                },
                error = function(e) NULL
            )
        } else {
            NULL
        }
        if (inherits(built, "epw_morph_recipe")) {
            return(product_id__resolve_transform_identity(
                recipe = as.character(morpher__json(built)),
                method = run_transform_spec$method,
                scale = run_transform_spec$scale,
                reconstruction = run_transform_spec$reconstruction
            ))
        }
        return(product_id__resolve_transform_identity(
            recipe = list(
                name = run_transform_spec$recipe,
                recipe_version = run_transform_spec$recipe_version,
                options = run_transform_spec$options
            ),
            method = run_transform_spec$method,
            scale = run_transform_spec$scale,
            reconstruction = run_transform_spec$reconstruction
        ))
    }
    NULL
}
# }}}

# Merge canonical reference identity fields recovered from DuckDB climate
# summaries and workflow/stage specs without duplicating values.
# shift_outputs_enrich__merge_reference {{{
shift_outputs_enrich__merge_reference <- function(db_ref, spec_ref) {
    if (is.null(db_ref)) {
        return(spec_ref)
    }
    if (is.null(spec_ref)) {
        return(db_ref)
    }
    product_id__resolve_reference_identity(list(
        experiment = c(db_ref$experiment, spec_ref$experiment),
        period = c(db_ref$period, spec_ref$period),
        years = c(db_ref$years, spec_ref$years)
    ))
}
# }}}

# Merge canonical calibration / observed_reference identity recovered from
# workflow/stage specs and DuckDB observed summaries so store-backed ShiftRun,
# standalone ShiftOutputs, and no-store fallback emit identical payloads.
# shift_outputs_enrich__merge_calibration {{{
shift_outputs_enrich__merge_calibration <- function(db_cal, spec_cal) {
    if (is.null(db_cal)) {
        return(spec_cal)
    }
    if (is.null(spec_cal)) {
        return(db_cal)
    }
    if (
        identical(spec_cal$kind, "reanalysis") ||
            identical(db_cal$kind, "reanalysis")
    ) {
        return(product_id__resolve_calibration_identity(list(
            kind = "reanalysis",
            dataset = state__coalesce(spec_cal$dataset, db_cal$dataset),
            product = state__coalesce(spec_cal$product, db_cal$product),
            years = c(db_cal$years, spec_cal$years)
        )))
    }
    product_id__resolve_calibration_identity(list(
        kind = "observed_summary",
        source = c(db_cal$source, spec_cal$source),
        experiment = c(db_cal$experiment, spec_cal$experiment),
        period = c(db_cal$period, spec_cal$period),
        years = c(db_cal$years, spec_cal$years),
        variables = c(db_cal$variables, spec_cal$variables)
    ))
}
# }}}

# Compute deterministic path-independent product_id strings and canonical
# transform identity columns (method, scale, reconstruction) across all output
# rows using cached recipe identities and merged period/reference/calibration
# metadata.
# shift_outputs_enrich__compute_product_ids {{{
shift_outputs_enrich__compute_product_ids <- function(outputs, ctx, stage) {
    n <- nrow(outputs)
    fallback_transform <- if (anyNA(ctx$recipe_json)) {
        shift_outputs_enrich__fallback_transform(stage, ctx$run_transform_spec)
    } else {
        NULL
    }

    uniq_recipes <- collapse::funique(
        state__chr_nonempty(ctx$recipe_json),
        sort = FALSE
    )
    recipe_cache <- stats::setNames(
        lapply(uniq_recipes, product_id__resolve_transform_identity),
        uniq_recipes
    )

    col_or_na <- function(col, default = NA_character_) {
        if (col %in% names(outputs)) {
            outputs[[col]]
        } else {
            rep(default, n)
        }
    }
    src_vec <- col_or_na("source_id")
    exp_vec <- col_or_na("experiment_id")
    var_vec <- col_or_na("variant_label")
    per_vec <- col_or_na("period")
    type_vec <- col_or_na("output_type", "representative_year")
    seq_vec <- col_or_na("sequence_id")
    yr_vec <- col_or_na("weather_year", NA_integer_)
    cal_vec <- col_or_na("calendar")
    seed_vec <- col_or_na("stochastic_seed", NA_integer_)
    mem_vec <- col_or_na("member_count", 1L)

    product_ids <- character(n)
    method_vec <- rep.int(NA_character_, n)
    scale_vec <- rep.int(NA_character_, n)
    recon_vec <- rep.int(NA_character_, n)
    for (i in seq_len(n)) {
        rjson <- ctx$recipe_json[[i]]
        tr_id <- if (!is.na(rjson) && nzchar(rjson)) {
            recipe_cache[[rjson]]
        } else if (!is.null(fallback_transform)) {
            fallback_transform
        } else {
            product_id__resolve_transform_identity()
        }
        method_vec[[i]] <- state__chr1(tr_id$method)
        scale_vec[[i]] <- state__chr1(tr_id$scale)
        recon_vec[[i]] <- state__chr1(tr_id$reconstruction)

        ref_id <- shift_outputs_enrich__merge_reference(
            ctx$db_reference[[i]],
            ctx$spec_reference[[i]]
        )
        cal_id <- shift_outputs_enrich__merge_calibration(
            ctx$db_calibration[[i]],
            ctx$spec_calibration[[i]]
        )
        product_ids[[i]] <- product_id__future_epw(
            identity = list(
                site_id = ctx$site_id[[i]],
                baseline_epw_sha256 = ctx$baseline_epw_sha256[[i]],
                source_id = src_vec[[i]],
                experiment_id = exp_vec[[i]],
                variant_label = var_vec[[i]],
                grid_label = ctx$grid_label[[i]],
                period = per_vec[[i]],
                period_years = ctx$period_years[[i]],
                extraction_method = ctx$extraction_method[[i]],
                output_type = type_vec[[i]],
                sequence_id = seq_vec[[i]],
                weather_year = yr_vec[[i]],
                calendar = cal_vec[[i]],
                stochastic_seed = seed_vec[[i]],
                member_count = mem_vec[[i]]
            ),
            transform = tr_id,
            reference = ref_id,
            calibration = cal_id
        )
    }
    list(
        product_id = product_ids,
        method = method_vec,
        scale = scale_vec,
        reconstruction = recon_vec
    )
}
# }}}

# Normalize a 0-row outputs table (whether 0-column data.table() or a typed
# 0-row epw_output table) so it exposes all standard provenance and QA columns
# with stable types and zero rows.
# shift_outputs_enrich__empty_epw_outputs {{{
shift_outputs_enrich__empty_epw_outputs <- function(
    outputs = data.table::data.table()
) {
    out <- morph_store__normalize_output_qa(outputs)
    empty_cols <- list(
        product_id = character(),
        site_id = character(),
        grid_label = character(),
        method = character(),
        scale = character(),
        reconstruction = character(),
        baseline_epw_sha256 = character(),
        sha256 = character(),
        file_size = numeric(),
        package_version = character(),
        config_hash = character(),
        qa_warning_count = integer(),
        qa_abnormal_replaced = integer(),
        qa_physical_issues = integer()
    )
    for (nm in names(empty_cols)) {
        if (!nm %in% names(out)) {
            data.table::set(out, j = nm, value = empty_cols[[nm]])
        }
    }
    front_cols <- intersect(c("product_id", "output_id"), names(out))
    data.table::setcolorder(
        out,
        c(front_cols, setdiff(names(out), front_cols))
    )
    out[]
}
# }}}

# Enrich raw epw_output rows with persisted provenance (baseline_epw_sha256,
# artifact sha256/file_size, package_version, config_hash, site_id, grid_label,
# method, scale, reconstruction), unpacked write-time QA summary scalars, and
# deterministic path-independent product_id across ShiftOutputs, ShiftRun, and
# ShiftBatch views.
# shift_outputs_enrich__epw_outputs {{{
shift_outputs_enrich__epw_outputs <- function(
    store = NULL,
    outputs = data.table::data.table(),
    run = NULL,
    cases = NULL,
    stage = NULL
) {
    outputs <- data.table::as.data.table(data.table::copy(outputs))
    n <- nrow(outputs)
    if (!n) {
        return(shift_outputs_enrich__empty_epw_outputs(outputs))
    }
    outputs <- morph_store__normalize_output_qa(outputs)
    outputs <- shift_outputs_enrich__attach_run_export_paths(
        outputs,
        run = run,
        cases = cases
    )

    init_chr <- function(col) {
        if (col %in% names(outputs)) {
            as.character(outputs[[col]])
        } else {
            rep.int(NA_character_, n)
        }
    }

    # Preserve persisted epw_output.package_version strictly as a fallback when
    # no shift_run.package_version row exists (e.g., standalone ShiftOutputs).
    output_package_version <- init_chr("package_version")
    ctx <- list(
        site_id = init_chr("site_id"),
        grid_label = init_chr("grid_label"),
        method = init_chr("method"),
        scale = init_chr("scale"),
        reconstruction = init_chr("reconstruction"),
        baseline_epw_sha256 = init_chr("baseline_epw_sha256"),
        sha256 = init_chr("sha256"),
        file_size = if ("file_size" %in% names(outputs)) {
            as.numeric(outputs[["file_size"]])
        } else {
            rep.int(NA_real_, n)
        },
        package_version = rep.int(NA_character_, n),
        config_hash = init_chr("config_hash"),
        extraction_method = rep.int(NA_character_, n),
        recipe_json = rep.int(NA_character_, n),
        plan_config_hash = rep.int(NA_character_, n),
        summary_id = rep.int(NA_character_, n),
        period_years = vector("list", n),
        db_reference = vector("list", n),
        db_calibration = vector("list", n),
        spec_reference = vector("list", n),
        spec_calibration = vector("list", n),
        run_export_dir = rep.int(NA_character_, n),
        run_transform_spec = NULL
    )

    if (!is.null(store)) {
        art <- shift_outputs_enrich__artifacts(
            store__conn(store),
            outputs,
            ctx$sha256,
            ctx$file_size
        )
        ctx$sha256 <- art$sha256
        ctx$file_size <- art$file_size
        ctx <- shift_outputs_enrich__morph_plans(store, outputs, ctx)
    }

    ctx <- shift_outputs_enrich__run_context(store, outputs, run, stage, ctx)
    ctx <- shift_outputs_enrich__cases(outputs, cases, ctx, run = run)
    ctx <- shift_outputs_enrich__stage_fallback(stage, outputs, ctx)

    ctx$package_version <- shift_outputs_enrich__fill_na_chr(
        ctx$package_version,
        output_package_version
    )
    ctx$config_hash <- shift_outputs_enrich__fill_na_chr(
        ctx$config_hash,
        ctx$plan_config_hash
    )

    pid_res <- shift_outputs_enrich__compute_product_ids(outputs, ctx, stage)
    qa_scalars <- morph_writer__qa_scalars(outputs[["qa_json"]])

    enriched_cols <- list(
        product_id = pid_res$product_id,
        site_id = ctx$site_id,
        grid_label = ctx$grid_label,
        method = shift_outputs_enrich__fill_na_chr(ctx$method, pid_res$method),
        scale = shift_outputs_enrich__fill_na_chr(ctx$scale, pid_res$scale),
        reconstruction = shift_outputs_enrich__fill_na_chr(
            ctx$reconstruction,
            pid_res$reconstruction
        ),
        baseline_epw_sha256 = ctx$baseline_epw_sha256,
        sha256 = ctx$sha256,
        file_size = ctx$file_size,
        package_version = ctx$package_version,
        config_hash = ctx$config_hash,
        qa_warning_count = qa_scalars$qa_warning_count,
        qa_abnormal_replaced = qa_scalars$qa_abnormal_replaced,
        qa_physical_issues = qa_scalars$qa_physical_issues
    )
    for (nm in names(enriched_cols)) {
        data.table::set(outputs, j = nm, value = enriched_cols[[nm]])
    }
    front_cols <- intersect(
        c("product_id", "output_id"),
        names(outputs)
    )
    data.table::setcolorder(
        outputs,
        c(front_cols, setdiff(names(outputs), front_cols))
    )
    outputs[]
}
# }}}

# Read and enrich EPW output rows for one ShiftOutputs stage, preferring
# authoritative DuckDB rows while preserving in-memory export paths.
# shift_outputs_enrich__outputs_for_stage {{{
shift_outputs_enrich__outputs_for_stage <- function(stage, run = NULL) {
    cached <- data.table::as.data.table(data.table::copy(
        shift_stage__coalesce(stage@meta$outputs, data.table::data.table())
    ))
    morph_id <- state__nonempty_chr1(stage@ids$morph_id, default = NULL)
    shift_run_store__with_store(
        stage,
        function(store) {
            rows <- if (!is.null(morph_id)) {
                db_rows <- tryCatch(
                    shift_inspect__epw_output_rows(store, morph_id),
                    error = function(e) data.table::data.table()
                )
                if (nrow(db_rows)) {
                    stage_oids <- shift_inspect__stage_output_ids(stage)
                    shift_inspect__filter_run_outputs(
                        db_rows,
                        run = run,
                        export_dir = stage@meta$export_dir,
                        output_ids = stage_oids
                    )
                } else {
                    cached
                }
            } else {
                cached
            }
            rows <- shift_outputs_enrich__attach_export_path(
                rows,
                cached,
                overwrite = TRUE
            )
            rows <- shift_outputs_enrich__strip_secondary_exports(rows, stage)
            shift_outputs_enrich__epw_outputs(
                store = store,
                outputs = rows,
                run = run,
                stage = stage
            )
        },
        allow_error = TRUE,
        default = if (
            nrow(cached) &&
                "product_id" %in% names(cached) &&
                !anyNA(cached[["product_id"]]) &&
                all(nzchar(as.character(cached[["product_id"]]))) &&
                is.null(run) &&
                is.null(shift_outputs_enrich__unwrap_morphed(stage))
        ) {
            cached[]
        } else {
            shift_outputs_enrich__epw_outputs(
                store = NULL,
                outputs = cached,
                run = run,
                stage = stage
            )
        }
    )
}
# }}}

# vim: fdm=marker :
