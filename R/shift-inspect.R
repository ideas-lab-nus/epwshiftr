#' @include shift-batch.R
NULL

# Fold recorded states using the same precedence as live batch status.
# shift_inspect__status {{{
shift_inspect__status <- function(statuses) {
    state__fold_status(statuses)
}
# }}}

# Use a typed empty result so JSON consumers receive a stable history schema.
# shift_inspect__history_empty {{{
shift_inspect__history_empty <- function() {
    data.table::data.table(
        type = character(),
        id = character(),
        status = character(),
        batch_id = character(),
        method = character(),
        model = character(),
        updated_at = character(),
        store = character(),
        error = character()
    )
}
# }}}

# shift_inspect__history_unavailable {{{
shift_inspect__history_unavailable <- function(
    type,
    id,
    store,
    error,
    batch_id = NA_character_
) {
    data.table::data.table(
        type = type,
        id = id,
        status = "unavailable",
        batch_id = batch_id,
        method = NA_character_,
        model = NA_character_,
        updated_at = NA_character_,
        store = store,
        error = conditionMessage(error)
    )
}
# }}}

# Convert run rows without changing their store, artifacts, or scientific intent.
# shift_inspect__history_runs {{{
shift_inspect__history_runs <- function(
    rows,
    store,
    batch_id = NA_character_,
    method = NA_character_,
    model = NA_character_
) {
    out <- shift_inspect__history_empty()[rep(NA_integer_, nrow(rows))]
    values <- list(
        type = "run",
        id = rows$run_id,
        status = rows$status,
        batch_id = batch_id,
        method = method,
        model = model,
        updated_at = as.character(rows$updated_at),
        store = store
    )
    if (nrow(out)) {
        for (name in names(values)) {
            data.table::set(out, j = name, value = values[[name]])
        }
    }
    out
}
# }}}

# Inspect one receipt as a unit so malformed metadata cannot abort the history
# listing or publish a partially interpreted batch as healthy.
# shift_inspect__history_batch {{{
shift_inspect__history_batch <- function(path, type) {
    id <- basename(path)
    receipt <- shift_batch__receipt_read(path, id)
    if (is.null(receipt)) {
        stop("Batch receipt is unreadable.", call. = FALSE)
    }
    manifest <- data.table::as.data.table(receipt$manifest)
    if (!all(c("child_key", "method", "model") %in% names(manifest))) {
        stop(
            "Batch receipt manifest is missing child_key, method, or model.",
            call. = FALSE
        )
    }
    checkmate::assert_character(
        manifest$child_key,
        min.len = 1L,
        any.missing = FALSE,
        unique = TRUE
    )
    checkmate::assert_character(manifest$method, any.missing = FALSE)
    checkmate::assert_character(manifest$model, any.missing = FALSE)
    checkmate::assert_list(receipt$children, types = "list", min.len = 1L)
    child_keys <- vapply(
        receipt$children,
        function(child) {
            checkmate::assert_string(child$child_key, min.chars = 1L)
            checkmate::assert_string(child$store_path, min.chars = 1L)
            checkmate::assert_character(child$run_id, len = 1L, null.ok = TRUE)
            child$child_key
        },
        character(1L)
    )
    if (
        anyDuplicated(child_keys) || !setequal(child_keys, manifest$child_key)
    ) {
        stop("Batch receipt children do not match its manifest.", call. = FALSE)
    }
    n <- length(receipt$children)
    pieces <- vector("list", n + 1L)
    states <- rep("planned", n)
    errors <- rep(NA_character_, n)
    updated <- c(as.character(receipt$updated_at), rep(NA_character_, n))
    child_paths <- vapply(receipt$children, `[[`, character(1L), "store_path")
    run_ids <- vapply(
        receipt$children,
        function(child) {
            state__chr1(child$run_id)
        },
        character(1L)
    )
    registered <- data.table::data.table(path = child_paths, run_id = run_ids)
    registered <- registered[!is.na(registered$run_id)]
    paths <- unique(registered$path)
    # A lock fallback remains read-only; refresh/reconciliation is deliberately
    # excluded from history inspection.
    runs <- stats::setNames(
        lapply(paths, function(store_path) {
            tryCatch(
                {
                    ids <- registered$run_id[collapse::whichv(
                        registered$path,
                        store_path
                    )]
                    shift_inspect__runs(store_path, unique(ids))
                },
                error = identity
            )
        }),
        paths
    )
    identities <- manifest[match(child_keys, manifest$child_key)]
    for (index in seq_along(receipt$children)) {
        child <- receipt$children[[index]]
        run_id <- state__chr1(child$run_id)
        if (is.na(run_id)) {
            next
        }
        # Read saved rows directly; opening a workflow handle can reconcile
        # jobs and write status changes as an inspection side effect.
        run <- tryCatch(
            {
                rows <- runs[[child$store_path]]
                if (inherits(rows, "error")) {
                    stop(rows)
                }
                matching <- collapse::ss(
                    rows,
                    collapse::whichv(rows$run_id, run_id),
                    check = FALSE
                )
                if (!nrow(matching)) {
                    stop(
                        sprintf("Saved run '%s' is missing.", run_id),
                        call. = FALSE
                    )
                }
                matching
            },
            error = identity
        )
        child_identity <- identities[index]
        if (inherits(run, "error")) {
            states[[index]] <- "unavailable"
            errors[[index]] <- conditionMessage(run)
            rows <- data.table::data.table(
                run_id = run_id,
                status = "unavailable",
                updated_at = NA_character_
            )
        } else {
            rows <- run
            states[[index]] <- rows$status[[1L]]
            updated[[index + 1L]] <- as.character(rows$updated_at[[1L]])
        }
        if (type != "batch") {
            value <- shift_inspect__history_runs(
                rows,
                child$store_path,
                id,
                state__chr1(child_identity$method),
                state__chr1(child_identity$model)
            )
            if (inherits(run, "error")) {
                data.table::set(
                    value,
                    j = "error",
                    value = conditionMessage(run)
                )
            }
            pieces[[index]] <- value
        }
    }
    if (type != "run") {
        updated <- updated[!is.na(updated) & nzchar(updated)]
        pieces[[n + 1L]] <- data.table::data.table(
            type = "batch",
            id = id,
            status = shift_inspect__status(states),
            batch_id = id,
            method = paste(unique(manifest$method), collapse = ", "),
            model = paste(unique(manifest$model), collapse = ", "),
            updated_at = if (length(updated)) max(updated) else NA_character_,
            store = path,
            error = if (any(!is.na(errors))) {
                paste(unique(errors[!is.na(errors)]), collapse = "; ")
            } else {
                NA_character_
            }
        )
    }
    data.table::rbindlist(
        c(list(shift_inspect__history_empty()), pieces),
        fill = TRUE
    )
}
# }}}

#' List saved workflow runs and batches
#'
#' @description
#' Read local run records and batch receipts without contacting climate services
#' or creating stores. Child runs include their batch ID and exact store path.
#' Unreadable records are returned with status `unavailable` and an error message.
#' @param store Root workflow store, batch directory, or an open `EsgStore`.
#' @param type Include all records, only runs, or only batches.
#' @param status Optional character vector of states to retain.
#' @return A [shift_table] object with type, full ID, status, parent batch,
#'   method, model, update time, store path, and inspection error, sorted newest
#'   first. Call [data.table::as.data.table()] to strip the display wrapper.
#' @export
# shift_history {{{
shift_history <- function(
    store = NULL,
    type = c("all", "run", "batch"),
    status = NULL
) {
    type <- match.arg(type)
    checkmate::assert_character(status, any.missing = FALSE, null.ok = TRUE)
    root <- shift_stage__coalesce(store, esg_store_dir(init = FALSE))
    root <- if (inherits(root, "EsgStore")) {
        root$path
    } else {
        normalizePath(path.expand(root), winslash = "/", mustWork = FALSE)
    }
    if (!dir.exists(root)) {
        return(shift_table__new(
            shift_inspect__history_empty(),
            view = "history"
        ))
    }
    pieces <- list()
    paths <- if (file.exists(shift_batch__receipt_path(root))) {
        root
    } else {
        list.dirs(
            file.path(root, "batches"),
            recursive = FALSE,
            full.names = TRUE
        )
    }
    # Collect batch children before standalone root runs so unique(out, by =
    # c("type", "id", "store")) preserves the batch_id/method/model metadata.
    for (path in paths) {
        # Isolate every receipt, including readable JSON files with invalid
        # nested structures, while keeping filters and healthy rows intact.
        pieces[[length(pieces) + 1L]] <- tryCatch(
            shift_inspect__history_batch(path, type),
            error = function(error) {
                id <- basename(path)
                shift_inspect__history_unavailable(
                    "batch",
                    id,
                    path,
                    error,
                    batch_id = id
                )
            }
        )
    }
    if (
        type != "batch" &&
            (file.exists(file.path(root, "manifest.duckdb")) ||
                dir.exists(file.path(root, "logs", "shift")))
    ) {
        runs <- tryCatch(shift_inspect__runs(root), error = identity)
        pieces[[length(pieces) + 1L]] <- if (inherits(runs, "error")) {
            shift_inspect__history_unavailable(
                "run",
                basename(root),
                root,
                runs
            )
        } else {
            shift_inspect__history_runs(runs, root)
        }
    }
    out <- data.table::rbindlist(
        c(list(shift_inspect__history_empty()), pieces),
        fill = TRUE
    )
    # Evaluate filters outside data.table's column scope: both argument names
    # also occur as columns and must keep their caller-supplied meaning.
    if (type != "all") {
        keep <- out$type == type
        out <- out[keep]
    }
    if (!is.null(status)) {
        keep <- out$status %in% status
        out <- out[keep]
    }
    out <- unique(out, by = c("type", "id", "store"))
    data.table::setorderv(
        out,
        c("updated_at", "type", "id"),
        c(-1L, 1L, 1L),
        na.last = TRUE
    )
    shift_table__new(out[], view = "history")
}
# }}}

# Read optional comparison statistics one file at a time. EPW missing sentinels
# become NA before sums/counts are accumulated, so means are weighted by valid
# hourly observations, including multi-year outputs with different year lengths.
# shift_inspect__weather {{{
shift_inspect__weather <- function(paths) {
    fields <- c(
        "dry_bulb_temperature",
        "relative_humidity",
        "wind_speed",
        "global_horizontal_radiation"
    )
    sums <- counts <- stats::setNames(rep(0, length(fields)), fields)
    unreadable <- 0L
    hours <- 0L
    paths <- unique(paths)
    errors <- rep(NA_character_, length(paths))
    reporter <- shift_run__current_reporter()
    for (index in seq_along(paths)) {
        path <- paths[[index]]
        if (!is.null(reporter)) {
            reporter$unit_started(
                paste("Reading", basename(path)),
                current = index,
                total = length(paths),
                details = list(unit_type = "epw_summary")
            )
        }
        weather <- tryCatch(
            epw_file__calculation_weather(epw_file_read(path)$data(), fields),
            error = identity
        )
        if (inherits(weather, "error")) {
            unreadable <- unreadable + 1L
            errors[[index]] <- conditionMessage(weather)
            if (!is.null(reporter)) {
                reporter$unit_completed(
                    paste("Cannot read", basename(path)),
                    current = index,
                    total = length(paths),
                    outcome = "failed"
                )
            }
            next
        }
        hours <- hours + nrow(weather)
        for (field in fields) {
            values <- as.numeric(weather[[field]])
            valid <- is.finite(values)
            sums[[field]] <- sums[[field]] + sum(values[valid])
            counts[[field]] <- counts[[field]] + sum(valid)
        }
        if (!is.null(reporter)) {
            reporter$unit_completed(
                paste("Read", basename(path)),
                current = index,
                total = length(paths)
            )
        }
    }
    errors <- errors[!is.na(errors)]
    means <- sums / counts
    means[counts == 0] <- NA_real_
    labels <- c(
        "mean_temperature_c",
        "temperature_hours",
        "mean_relative_humidity_pct",
        "humidity_hours",
        "mean_wind_speed_ms",
        "wind_hours",
        "mean_global_horizontal_radiation_wh_m2",
        "radiation_hours"
    )
    c(
        list(weather_hours = hours, unreadable_files = unreadable),
        stats::setNames(as.list(as.vector(rbind(means, counts))), labels),
        list(
            weather_error = if (length(errors)) {
                paste(unique(errors), collapse = "; ")
            } else {
                NA_character_
            }
        )
    )
}
# }}}

# Summarize one child by scientific case identity; diagnostic counts remain
# scoped to cases where possible, with run-wide diagnostics applying to each row.
# shift_inspect__summary_child {{{
shift_inspect__summary_child <- function(child, identity, weather) {
    cases <- shift_cases(child, refresh = FALSE)
    standalone <- S7::S7_inherits(child, ShiftRun) &&
        !identical(state__chr1(child@meta$run$task), "future_epw")
    if (standalone) {
        # The root spec describes the first task (often collect). Restore the
        # result's own morphing stage to recover the transform that made it.
        result <- tryCatch(
            shift_inspect__result(child),
            error = function(error) NULL
        )
        outputs <- if (S7::S7_inherits(result, ShiftOutputs)) {
            shift_outputs(result, refresh = FALSE)
        } else {
            data.table::data.table()
        }
        morphed <- if (S7::S7_inherits(result, ShiftOutputs)) {
            result@meta$morphed
        } else {
            result
        }
        if (
            S7::S7_inherits(morphed, ShiftMorphed) &&
                S7::S7_inherits(morphed@meta$transform, WeatherTransformSpec)
        ) {
            transform <- transform__spec_value(morphed@meta$transform)
            for (field in c("method", "scale", "reconstruction")) {
                identity[[field]] <- state__chr1(transform[[field]])
            }
        }
    } else {
        outputs <- shift_outputs(child, refresh = FALSE)
    }
    diagnostics <- shift_diagnostics(child, refresh = FALSE)
    dimensions <- c(
        "source_id",
        "experiment_id",
        "variant_label",
        "grid_label",
        "period"
    )
    if (!nrow(cases) && nrow(outputs)) {
        # Standalone tasks do not write workflow cases. Count distinct output
        # cases instead of weather-year files, keeping every scientific group.
        columns <- intersect(c(dimensions, "case_id"), names(outputs))
        cases <- unique(outputs[, columns, with = FALSE])
        data.table::set(cases, j = "status", value = "completed")
    }
    groups <- intersect(dimensions, names(cases))
    # Store integer row groups instead of copying one table for each partition.
    partitions <- if (nrow(cases) && length(groups)) {
        cases[, list(rows = list(.I)), by = groups]
    } else {
        data.table::data.table(rows = list(seq_len(nrow(cases))))
    }
    data.table::set(
        partitions,
        j = "summary_group",
        value = seq_len(nrow(partitions))
    )
    keys <- intersect(groups, names(outputs))
    if (nrow(cases) && length(keys)) {
        owners <- partitions[, c(keys, "summary_group"), with = FALSE]
        source <- outputs[, keys, with = FALSE]
        data.table::set(
            source,
            j = "output_row",
            value = seq_len(nrow(outputs))
        )
        links <- collapse::join(
            owners,
            source,
            on = keys,
            how = "inner",
            multiple = TRUE,
            verbose = 0L,
            overid = 2L
        )
    } else if (nrow(cases) && "case_id" %in% names(outputs)) {
        owners <- data.table::data.table(
            case_id = cases$case_id[unlist(partitions$rows, use.names = FALSE)],
            summary_group = rep(
                partitions$summary_group,
                lengths(partitions$rows)
            )
        )
        source <- data.table::data.table(
            case_id = outputs$case_id,
            output_row = seq_len(nrow(outputs))
        )
        links <- unique(collapse::join(
            owners,
            source,
            on = "case_id",
            how = "inner",
            multiple = TRUE,
            verbose = 0L
        ))
    } else {
        links <- data.table::CJ(
            summary_group = partitions$summary_group,
            output_row = seq_len(nrow(outputs))
        )
    }
    file_rows <- split(
        links$output_row,
        factor(links$summary_group, levels = partitions$summary_group)
    )
    file_rows <- lapply(file_rows, sort)
    # Resolve each path and validate integrity against its store manifest
    # once, independently of the number of scientific groups consuming it.
    verified <- shift_run_store__with_store(
        child,
        function(store) {
            shift_inspect__resolve_verified_epw_paths(outputs, store)
        },
        allow_error = TRUE,
        default = NULL
    )
    if (!is.null(verified)) {
        paths <- verified$paths
        present <- verified$status == "ok"
    } else {
        paths <- shift_stage__resolve_output_paths(
            outputs,
            store_path = child@store_path,
            prefer_existing_export = TRUE
        )
        present <- !is.na(paths) & nzchar(paths) & file.exists(paths)
    }
    status <- shift_status(child, refresh = FALSE)
    # Link both case-ID namespaces once; global diagnostics apply to every
    # group, while duplicate links must never inflate warning/error counts.
    if (nrow(diagnostics) && "case_id" %in% names(diagnostics)) {
        owners <- data.table::data.table(
            case_id = cases$case_id[unlist(partitions$rows, use.names = FALSE)],
            summary_group = rep(
                partitions$summary_group,
                lengths(partitions$rows)
            )
        )
        if ("case_id" %in% names(outputs)) {
            owners <- unique(data.table::rbindlist(list(
                owners,
                data.table::data.table(
                    case_id = outputs$case_id[links$output_row],
                    summary_group = links$summary_group
                )
            )))
        }
        source <- data.table::data.table(
            case_id = diagnostics$case_id,
            diagnostic_row = seq_len(nrow(diagnostics))
        )
        global <- which(is.na(source$case_id))
        linked <- unique(collapse::join(
            owners[!is.na(owners$case_id)],
            source[!is.na(source$case_id)],
            on = "case_id",
            how = "inner",
            multiple = TRUE,
            verbose = 0L
        ))
        check_rows <- split(
            linked$diagnostic_row,
            factor(linked$summary_group, levels = partitions$summary_group)
        )
        check_rows <- lapply(check_rows, function(rows) {
            sort(unique(c(global, rows)))
        })
    } else {
        check_rows <- rep(list(seq_len(nrow(diagnostics))), nrow(partitions))
    }
    rows <- lapply(seq_len(nrow(partitions)), function(index) {
        group <- cases[partitions$rows[[index]]]
        indices <- file_rows[[index]]
        files <- outputs[indices]
        checks <- diagnostics[check_rows[[index]]]
        years <- sort(unique(files$weather_year[!is.na(files$weather_year)]))
        completion <- shift_inspect__completion(group, files, checks)
        row <- identity
        row$model <- shift_stage__coalesce(
            if (nrow(group)) group$source_id[[1L]] else NULL,
            identity$model
        )
        fields <- c(
            scenario = "experiment_id",
            member = "variant_label",
            grid = "grid_label",
            period = "period"
        )
        row[names(fields)] <- lapply(fields, function(field) {
            state__chr1(group[[field]])
        })
        row <- c(
            row,
            list(
                status = status,
                cases = nrow(group),
                completed_cases = sum(group$status == "completed"),
                epw_files = nrow(files),
                available_files = sum(present[indices]),
                output_type = paste(unique(files$output_type), collapse = ", "),
                weather_years = paste(years, collapse = ", "),
                warnings = sum(checks$severity == "warning"),
                errors = sum(checks$severity == "error"),
                field_roles = shift_stage__coalesce(
                    completion$field_summary,
                    NA_character_
                )
            )
        )
        if (weather) {
            if (!is.null(verified)) {
                ok_idx <- indices[present[indices]]
                bad_idx <- indices[!present[indices]]
                w <- shift_inspect__weather(paths[ok_idx])
                if (length(bad_idx)) {
                    w$unreadable_files <- as.integer(w$unreadable_files) +
                        length(bad_idx)
                    bad_msgs <- vapply(
                        bad_idx,
                        function(idx) {
                            sprintf(
                                "EPW output %s is %s",
                                state__nonempty_chr1(
                                    outputs[["output_id"]][[idx]],
                                    "<unknown>"
                                ),
                                verified$status[[idx]]
                            )
                        },
                        character(1L)
                    )
                    w$weather_error <- paste(
                        collapse::na_rm(c(w$weather_error, bad_msgs)),
                        collapse = "; "
                    )
                }
                row <- c(row, w)
            } else {
                row <- c(row, shift_inspect__weather(paths[indices]))
            }
        }
        row
    })
    data.table::rbindlist(rows, fill = TRUE)
}
# }}}

#' Summarize future-weather outputs for comparison
#'
#' @description
#' Compare method/model/scenario/period groups without conflating cases with
#' physical EPW files. Optional weather statistics read existing local EPWs and
#' report means and valid-hour counts; they do not rank methods or imply that
#' different output types or calendar periods are scientifically equivalent.
#' For standalone staged runs, case counts describe distinct cases with saved
#' outputs; the method is recovered from the result's morphing stage.
#' @param x A `ShiftBatch`, `ShiftRun`, or `ShiftPlan`; a saved run or batch ID
#'   is also accepted.
#' @param store Store used when `x` is a run or batch ID.
#' @param refresh Whether to reload saved workflow state before inspection.
#' @param weather Whether to read local EPWs and include hourly weather means.
#'   Missing files and read errors are counted explicitly. Missing EPW sentinel
#'   codes are excluded, and every mean includes its valid-hour denominator.
#' @param ui Presentation options from [shift_ui()] for optional EPW reads.
#' @return A [shift_table] object with one row per site (when supplied), method,
#'   model, scenario and period (and member/grid where applicable), counts,
#'   field roles and optional means. Call [data.table::as.data.table()] to strip
#'   the display wrapper.
#' @export
# shift_summary {{{
shift_summary <- function(
    x,
    store = NULL,
    refresh = TRUE,
    weather = FALSE,
    ui = shift_ui()
) {
    checkmate::assert_flag(refresh)
    checkmate::assert_flag(weather)
    resolved_from_id <- is.character(x)
    if (resolved_from_id) {
        x <- shift_get(x, store = store)
    }
    if (
        !S7::S7_inherits(x, ShiftBatch) &&
            !S7::S7_inherits(x, ShiftRun) &&
            !S7::S7_inherits(x, ShiftPlan)
    ) {
        cli::cli_abort(
            "`x` must be a ShiftBatch, ShiftRun, ShiftPlan, or saved run/batch ID."
        )
    }
    x <- shift_inspect__refresh_if_needed(
        x,
        if (resolved_from_id) FALSE else refresh
    )
    if (weather && is.null(shift_run__current_reporter())) {
        return(shift_reporter__ui_check(
            ui,
            "Summarize EPWs",
            function(reporter) {
                shift_run__with_reporter(
                    reporter,
                    shift_summary(x, refresh = FALSE, weather = TRUE, ui = ui)
                )
            }
        ))
    }
    if (S7::S7_inherits(x, ShiftBatch)) {
        columns <- c(
            "site_id",
            "child_key",
            "method",
            "scale",
            "reconstruction",
            "model"
        )
        manifest <- x@meta$manifest[, columns, with = FALSE]
        rows <- lapply(seq_along(x@meta$children), function(index) {
            identity <- lapply(manifest, `[[`, index)
            identity$batch_id <- x@ids$batch_id
            shift_inspect__summary_child(
                x@meta$children[[index]],
                identity,
                weather
            )
        })
        return(shift_table__new(
            data.table::rbindlist(rows, fill = TRUE),
            view = "summary"
        ))
    }
    spec <- if (S7::S7_inherits(x, ShiftPlan)) {
        shift_persist__plan_spec(x)
    } else {
        shift_run_store__decode_json(x@meta$run$spec_json, strict = TRUE)
    }
    transform <- spec$transform
    shift_table__new(
        shift_inspect__summary_child(
            x,
            list(
                method = state__chr1(transform$method),
                scale = state__chr1(transform$scale),
                reconstruction = state__chr1(transform$reconstruction),
                model = NA_character_,
                run_id = state__chr1(x@ids$run_id)
            ),
            weather
        ),
        view = "summary"
    )
}
# }}}

# shift_inspect__query_run {{{
shift_inspect__query_run <- function(store, query_id) {
    store$query(sprintf(
        "SELECT * FROM query_run WHERE query_id IN (%s)",
        shift_stage__query_ids(query_id)
    ))
}
# }}}

# Select each physical catalog row once, using the many-query membership table.
# Direct ownership covers untracked collections only; a stale or retracted
# tracked membership must never become current merely through that fallback.
# shift_inspect__file_membership_sql {{{
shift_inspect__file_membership_sql <- function(query_id) {
    ids <- shift_stage__query_ids(query_id)
    sprintf(
        paste0(
            "((file_catalog.query_id IN (%s) AND NOT EXISTS (",
            "SELECT 1 FROM esg_query_file AS owner_membership ",
            "WHERE owner_membership.file_key = file_catalog.file_key ",
            "AND owner_membership.query_id = file_catalog.query_id)) OR EXISTS (",
            "SELECT 1 FROM esg_query_file AS membership ",
            "WHERE membership.file_key = file_catalog.file_key ",
            "AND membership.query_id IN (%s) AND membership.status = 'current'))"
        ),
        ids,
        ids
    )
}
# }}}

# Read a query's catalog even after another query reused its physical files.
# shift_inspect__file_catalog {{{
shift_inspect__file_catalog <- function(store, query_id) {
    store$query(sprintf(
        "SELECT * FROM file_catalog WHERE %s",
        shift_inspect__file_membership_sql(query_id)
    ))
}
# }}}

# Summarize a persisted File catalog without materializing every record merely
# to print a ShiftFiles object.
# shift_inspect__file_catalog_summary {{{
shift_inspect__file_catalog_summary <- function(store, query_id) {
    store$query(sprintf(
        paste(
            "SELECT COUNT(*) AS file_count,",
            "COALESCE(SUM(size), 0) AS total_size",
            "FROM file_catalog WHERE %s"
        ),
        shift_inspect__file_membership_sql(query_id)
    ))
}
# }}}

# Read only the ordered rows needed for a console preview. An explicit infinite
# limit remains available for users who deliberately request the full print.
# shift_inspect__file_catalog_preview {{{
shift_inspect__file_catalog_preview <- function(store, query_id, n = 10L) {
    columns <- paste(
        c(
            "source_id",
            "experiment_id",
            "variable_id",
            "variant_label",
            "grid_label",
            "table_id",
            "datetime_start",
            "datetime_end",
            "size",
            "filename",
            "data_node"
        ),
        collapse = ", "
    )
    limit <- if (is.infinite(n)) "" else sprintf(" LIMIT %d", as.integer(n))
    store$query(sprintf(
        paste0(
            "SELECT ",
            columns,
            " FROM file_catalog WHERE %s",
            " ORDER BY source_id, experiment_id, variable_id, variant_label,",
            " grid_label, table_id, datetime_start, filename",
            limit
        ),
        shift_inspect__file_membership_sql(query_id)
    ))
}
# }}}

# shift_inspect__extraction_plan {{{
shift_inspect__extraction_plan <- function(store, plan_id) {
    store$query(sprintf(
        paste(
            "SELECT plan_id, query_id, file_key, site_id, variable_id,",
            "lon, lat, method, time_start, time_stop, status,",
            "available_time_count, attempt_count, last_error, created_at, updated_at",
            "FROM extraction_plan WHERE plan_id IN (%s)"
        ),
        shift_stage__query_ids(plan_id)
    ))
}
# }}}

# shift_inspect__extraction_result_rows {{{
shift_inspect__extraction_result_rows <- function(store, plan_id) {
    store$query(sprintf(
        paste(
            "SELECT r.*,",
            "p.site_id,",
            "f.source_id, f.experiment_id, f.variant_label, f.frequency,",
            "p.variable_id",
            "FROM extraction_result r",
            "LEFT JOIN extraction_plan p ON r.plan_id = p.plan_id",
            "LEFT JOIN file_catalog f ON p.query_id = f.query_id AND p.file_key = f.file_key",
            "WHERE r.plan_id IN (%s)",
            "ORDER BY p.variable_id, r.year, r.output_path"
        ),
        shift_stage__query_ids(plan_id)
    ))
}
# }}}

# shift_inspect__morph_plan {{{
shift_inspect__morph_plan <- function(store, morph_id) {
    store$query(sprintf(
        "SELECT * FROM epw_morph_plan WHERE morph_id IN (%s)",
        shift_stage__query_ids(morph_id)
    ))
}
# }}}

# shift_inspect__morph_rows {{{
shift_inspect__morph_rows <- function(
    store,
    table,
    morph_id,
    order_col,
    case_id = NULL
) {
    sql <- sprintf(
        "SELECT * FROM %s WHERE morph_id IN (%s)",
        table,
        shift_stage__query_ids(morph_id)
    )
    if (!is.null(case_id)) {
        sql <- paste(
            sql,
            sprintf("AND case_id IN (%s)", shift_stage__query_ids(case_id))
        )
    }
    store$query(sprintf("%s ORDER BY case_id, %s", sql, order_col))
}
# }}}

# shift_inspect__morph_result_rows {{{
shift_inspect__morph_result_rows <- function(store, morph_id, case_id = NULL) {
    shift_inspect__morph_rows(
        store,
        "epw_morph_result",
        morph_id,
        "output_path",
        case_id = case_id
    )
}
# }}}

# Select only requested EPW records and preserve deterministic case, sequence,
# chronological year, and path ordering even for external rows with path = NA.
# shift_inspect__epw_output_rows {{{
shift_inspect__epw_output_rows <- function(store, morph_id, case_id = NULL) {
    rows <- shift_inspect__morph_rows(
        store,
        "epw_output",
        morph_id,
        "path",
        case_id = case_id
    )
    if (!nrow(rows)) {
        return(rows)
    }
    rows <- data.table::as.data.table(rows)
    eff <- data.table::fifelse(
        !is.na(rows[["path"]]) & nzchar(rows[["path"]]),
        as.character(rows[["path"]]),
        if ("export_path" %in% names(rows)) {
            data.table::fifelse(
                !is.na(rows[["export_path"]]) & nzchar(rows[["export_path"]]),
                as.character(rows[["export_path"]]),
                ""
            )
        } else {
            rep.int("", nrow(rows))
        }
    )
    seq_key <- if ("sequence_id" %in% names(rows)) {
        data.table::fifelse(
            is.na(rows[["sequence_id"]]),
            "",
            as.character(rows[["sequence_id"]])
        )
    } else {
        rep.int("", nrow(rows))
    }
    yr_key <- if ("weather_year" %in% names(rows)) {
        suppressWarnings(as.integer(rows[["weather_year"]]))
    } else {
        rep.int(NA_integer_, nrow(rows))
    }
    ord <- order(
        as.character(rows[["case_id"]]),
        seq_key,
        yr_key,
        eff,
        as.character(rows[["output_id"]]),
        na.last = FALSE,
        method = "radix"
    )
    rows[ord]
}
# }}}

# Resolve a persisted delivery directory to an absolute root, recovering the
# original directory from recorded case export paths for older relative receipts.
# shift_inspect__resolve_target_dir_norm {{{
shift_inspect__resolve_target_dir_norm <- function(
    target_dir,
    target_layout = NULL,
    matched = NULL,
    cases = NULL
) {
    if (!grepl("^(/|[A-Za-z]:[/\\\\]|~)", target_dir)) {
        cand <- data.table::data.table()
        if (
            !is.null(cases) &&
                is.data.frame(cases) &&
                nrow(cases) &&
                "export_path" %in% names(cases)
        ) {
            exp_cases <- as.character(cases[["export_path"]])
            abs_idx <- collapse::whichv(
                !is.na(exp_cases) & grepl("^(/|[A-Za-z]:[/\\\\])", exp_cases),
                TRUE
            )
            if (length(abs_idx)) {
                c_dt <- data.table::as.data.table(
                    cases[abs_idx[1L], , drop = FALSE]
                )
                if (
                    !is.null(matched) &&
                        is.data.frame(matched) &&
                        nrow(matched) &&
                        "output_id" %in% names(c_dt) &&
                        "output_id" %in% names(matched)
                ) {
                    oid <- state__chr1(c_dt[["output_id"]][[1L]])
                    m_row <- matched[matched[["output_id"]] == oid]
                    if (nrow(m_row)) {
                        c_dt <- data.table::copy(m_row[1L])
                        data.table::set(
                            c_dt,
                            j = "export_path",
                            value = exp_cases[[abs_idx[1L]]]
                        )
                    }
                }
                cand <- c_dt
            }
        }
        if (
            !nrow(cand) &&
                !is.null(matched) &&
                is.data.frame(matched) &&
                nrow(matched) &&
                "export_path" %in% names(matched)
        ) {
            exp_out <- as.character(matched[["export_path"]])
            abs_idx <- collapse::whichv(
                !is.na(exp_out) & grepl("^(/|[A-Za-z]:[/\\\\])", exp_out),
                TRUE
            )
            if (length(abs_idx)) {
                cand <- data.table::as.data.table(
                    matched[abs_idx[1L], , drop = FALSE]
                )
            }
        }
        if (nrow(cand)) {
            abs_p <- sub(
                "/+$",
                "",
                normalizePath(
                    cand[["export_path"]][[1L]],
                    winslash = "/",
                    mustWork = FALSE
                )
            )
            layouts <- if (!is.null(target_layout)) {
                identical(target_layout, "nested")
            } else {
                c(TRUE, FALSE)
            }
            for (sep_flag in layouts) {
                suffix <- sub(
                    "^\\./+",
                    "",
                    shift_export__export_target_path(
                        cand,
                        dir = ".",
                        separate = sep_flag
                    )
                )
                if (
                    !is.na(suffix) &&
                        nzchar(suffix) &&
                        endsWith(abs_p, paste0("/", suffix))
                ) {
                    return(substr(
                        abs_p,
                        1L,
                        nchar(abs_p) - nchar(suffix) - 1L
                    ))
                }
            }
        }
    }
    sub(
        "/+$",
        "",
        shift_path__canonical_workflow_path(target_dir)
    )
}
# }}}

# Scope morph_id-wide epw_output rows to the specific run or delivery directory
# so writing another external delivery directory never hijacks earlier runs.
# shift_inspect__filter_run_outputs {{{
shift_inspect__filter_run_outputs <- function(
    outputs,
    run = NULL,
    cases = NULL,
    export_dir = NULL,
    output_ids = NULL
) {
    outputs <- data.table::as.data.table(outputs)
    if (!nrow(outputs)) {
        return(outputs)
    }
    outputs <- store_catalog__normalize_storage_state(
        outputs,
        default_state = "internal",
        include_export = TRUE
    )
    stage_oids <- state__chr_nonempty(output_ids)
    if (length(stage_oids) && "output_id" %in% names(outputs)) {
        stage_matched <- outputs[outputs[["output_id"]] %in% stage_oids]
        if (nrow(stage_matched)) {
            return(stage_matched)
        }
    }

    spec <- NULL
    target_dir <- state__nonempty_chr1(export_dir, default = NULL)
    if (!is.null(run)) {
        if (is.null(target_dir)) {
            run_dir <- if (S7::S7_inherits(run, ShiftRun)) {
                run@meta$run$output_dir[[1L]]
            } else if (S7::S7_inherits(run, ShiftOutputs)) {
                run@meta$export_dir
            } else if (is.data.frame(run) && "output_dir" %in% names(run)) {
                run[["output_dir"]][[1L]]
            } else {
                NULL
            }
            target_dir <- state__nonempty_chr1(run_dir, default = NULL)
        }
        spec_json <- if (S7::S7_inherits(run, ShiftRun)) {
            run@meta$run$spec_json[[1L]]
        } else if (is.data.frame(run) && "spec_json" %in% names(run)) {
            run[["spec_json"]][[1L]]
        } else {
            NULL
        }
        spec_raw <- state__nonempty_chr1(spec_json, default = NULL)
        if (!is.null(spec_raw)) {
            spec <- shift_run_store__decode_json(
                spec_raw,
                default = list(),
                strict = FALSE
            )
        }
    }
    target_layout <- if (!is.null(spec) && is.list(spec$control)) {
        state__nonempty_chr1(spec$control$output_layout, default = NULL)
    } else {
        NULL
    }
    internal_outputs_flag <- if (!is.null(spec) && is.list(spec$control)) {
        spec$control$internal_outputs
    } else {
        NULL
    }

    case_ids <- if (
        !is.null(cases) &&
            is.data.frame(cases) &&
            "output_id" %in% names(cases)
    ) {
        state__chr_nonempty(cases[["output_id"]])
    } else {
        character()
    }
    matched <- if (length(case_ids) && "output_id" %in% names(outputs)) {
        outputs[outputs[["output_id"]] %in% case_ids]
    } else {
        outputs[0L]
    }
    if (length(case_ids) && "output_id" %in% names(outputs)) {
        if (nrow(matched)) {
            matched_norm <- morph_store__normalize_result_manifest(matched)
            mc <- suppressWarnings(as.integer(matched_norm[["member_count"]]))
            if (all(!is.na(mc) & mc == 1L)) {
                return(matched)
            }
            if (any(matched[["storage_state"]] %in% c("internal", "pruned"))) {
                internal_rows <- outputs[
                    outputs[["storage_state"]] != "external"
                ]
                if (
                    "case_id" %in%
                        names(internal_rows) &&
                        "case_id" %in% names(matched)
                ) {
                    matched_cases <- state__chr_nonempty(matched[["case_id"]])
                    if (length(matched_cases)) {
                        internal_rows <- internal_rows[
                            internal_rows[["case_id"]] %in% matched_cases
                        ]
                    }
                }
                if (
                    !is.null(target_layout) &&
                        "path" %in% names(internal_rows) &&
                        nrow(internal_rows)
                ) {
                    separate_flag <- identical(target_layout, "nested")
                    matched_dt <- data.table::as.data.table(matched[
                        1L,
                        ,
                        drop = FALSE
                    ])
                    m_path <- sub(
                        "^\\./+",
                        "",
                        state__chr1(matched_dt[["path"]][[1L]])
                    )
                    m_suffix <- sub(
                        "^\\./+",
                        "",
                        shift_export__export_target_path(
                            matched_dt,
                            dir = ".",
                            separate = separate_flag
                        )
                    )
                    matched_root <- if (
                        !is.na(m_path) &&
                            nzchar(m_path) &&
                            !is.na(m_suffix) &&
                            nzchar(m_suffix) &&
                            endsWith(m_path, paste0("/", m_suffix))
                    ) {
                        substr(
                            m_path,
                            1L,
                            nchar(m_path) - nchar(m_suffix) - 1L
                        )
                    } else {
                        NA_character_
                    }
                    rel_paths <- sub(
                        "^\\./+",
                        "",
                        as.character(internal_rows[["path"]])
                    )
                    if (!is.na(matched_root) && nzchar(matched_root)) {
                        keep_layout <- vapply(
                            seq_len(nrow(internal_rows)),
                            function(k) {
                                expected_k <- sub(
                                    "^\\./+",
                                    "",
                                    shift_export__export_target_path(
                                        data.table::as.data.table(
                                            internal_rows[k, , drop = FALSE]
                                        ),
                                        dir = matched_root,
                                        separate = separate_flag
                                    )
                                )
                                identical(rel_paths[[k]], expected_k)
                            },
                            logical(1L)
                        )
                    } else {
                        internal_root <- if (
                            !is.null(spec) && is.list(spec$epw)
                        ) {
                            state__nonempty_chr1(
                                spec$epw$dir,
                                default = "outputs/future-epw"
                            )
                        } else {
                            "outputs/future-epw"
                        }
                        internal_root <- sub(
                            "^\\./+",
                            "",
                            sub("/+$", "", internal_root)
                        )
                        rel_dirs <- sub("/+$", "", dirname(rel_paths))
                        root_prefix <- paste0(internal_root, "/")
                        keep_layout <- if (identical(target_layout, "flat")) {
                            rel_dirs == internal_root
                        } else if (identical(target_layout, "nested")) {
                            startsWith(rel_paths, root_prefix) &
                                rel_dirs != internal_root
                        } else {
                            rep.int(TRUE, nrow(internal_rows))
                        }
                    }
                    if (any(keep_layout)) {
                        internal_rows <- internal_rows[keep_layout]
                    }
                }
                if (nrow(internal_rows)) {
                    return(internal_rows)
                }
            }
        }
    }

    if (!is.null(target_dir) && "export_path" %in% names(outputs)) {
        target_norm <- shift_inspect__resolve_target_dir_norm(
            target_dir,
            target_layout = target_layout,
            matched = matched,
            cases = cases
        )
        prefix <- paste0(target_norm, "/")
        exp_raw <- as.character(outputs[["export_path"]])
        in_dir <- rep.int(FALSE, nrow(outputs))
        non_empty <- collapse::whichv(!is.na(exp_raw) & nzchar(exp_raw), TRUE)
        if (length(non_empty)) {
            exp_norm <- vapply(
                exp_raw[non_empty],
                function(p) {
                    normalizePath(
                        path.expand(p),
                        winslash = "/",
                        mustWork = FALSE
                    )
                },
                character(1L)
            )
            in_dir[non_empty] <- if (identical(target_layout, "flat")) {
                dirname(exp_norm) == target_norm
            } else if (identical(target_layout, "nested")) {
                startsWith(exp_norm, prefix) & dirname(exp_norm) != target_norm
            } else {
                startsWith(exp_norm, prefix) | exp_norm == target_norm
            }
        }
        ext_in_dir <- outputs[
            outputs[["storage_state"]] == "external" & in_dir
        ]
        if (nrow(ext_in_dir)) {
            return(ext_in_dir)
        }
        if (isFALSE(internal_outputs_flag)) {
            return(ext_in_dir)
        }
        internal_rows <- outputs[outputs[["storage_state"]] != "external"]
        if (nrow(internal_rows)) {
            return(internal_rows)
        }
        return(outputs[0L])
    }

    if (isFALSE(internal_outputs_flag)) {
        return(outputs[outputs[["storage_state"]] == "external"])
    }
    internal_rows <- outputs[outputs[["storage_state"]] != "external"]
    if (nrow(internal_rows)) {
        return(internal_rows)
    }
    outputs
}
# }}}

# Read persisted download tasks for an optional session ID without failing
# callers that inspect incomplete or uninitialized download stages.
# shift_inspect__download_tasks {{{
shift_inspect__download_tasks <- function(store, session_id) {
    if (is.null(session_id) || !length(session_id) || is.na(session_id[[1L]])) {
        return(data.table::data.table())
    }
    tryCatch(
        store$download_status(session_id = session_id[[1L]]),
        error = function(e) data.table::data.table()
    )
}
# }}}

# shift_inspect__artifact_rows {{{
shift_inspect__artifact_rows <- function(store, artifact_id) {
    artifact_id <- unique(as.character(artifact_id))
    artifact_id <- artifact_id[!is.na(artifact_id) & nzchar(artifact_id)]
    if (!length(artifact_id)) {
        return(data.table::data.table())
    }
    store$query(sprintf(
        "SELECT * FROM artifact WHERE artifact_id IN (%s)",
        shift_stage__query_ids(artifact_id)
    ))
}
# }}}

# shift_inspect__relative_paths_exist {{{
shift_inspect__relative_paths_exist <- function(store, paths) {
    paths <- as.character(paths)
    paths <- paths[!is.na(paths) & nzchar(paths)]
    length(paths) > 0L && all(file.exists(file.path(store$path, paths)))
}
# }}}

# shift_inspect__data_limit {{{
shift_inspect__data_limit <- function(n) {
    if (is.null(n) || identical(n, Inf)) {
        return(Inf)
    }
    checkmate::assert_count(n, positive = FALSE)
    as.integer(n)
}
# }}}

# Read ordered Parquet artifact records in bounded DuckDB multi-file batches via
# store_parquet__read_chunks(), preserving record order, metadata attachment,
# column projection, and global row limits.
# shift_inspect__read_parquet_rows {{{
shift_inspect__read_parquet_rows <- function(
    store,
    records,
    n,
    columns = NULL,
    path_column,
    metadata = NULL,
    missing,
    stage,
    chunk_size = 1000L
) {
    n_records <- nrow(records)
    if (!n_records || identical(n, 0L) || n <= 0L) {
        return(data.table::data.table())
    }

    paths <- vapply(
        records[[path_column]],
        function(rel) store_abs_path(rel, root = store$path),
        character(1L)
    )
    missing_idx <- which(!file.exists(paths))
    if (length(missing_idx)) {
        cli::cli_abort(
            missing,
            .envir = list2env(
                list(path = paths[[missing_idx[[1L]]]]),
                parent = environment()
            )
        )
    }

    unique_paths <- collapse::funique(paths, sort = FALSE)
    has_dup_paths <- length(unique_paths) < n_records
    source_col <- "__source_file"
    need_source <- !is.null(metadata) || n_records > 1L
    parquet_cols <- if (is.null(metadata)) columns else NULL
    read_limit <- if (is.finite(n) && !has_dup_paths) n else NULL
    # Preserve deterministic record order when applying a finite LIMIT across
    # multiple Parquet files; multi-file DuckDB read_parquet() with LIMIT does
    # not guarantee file-list scan order.
    read_chunk_size <- if (
        is.finite(n) && length(unique_paths) > 1L && !has_dup_paths
    ) {
        1L
    } else {
        chunk_size
    }

    raw <- store_parquet__read_chunks(
        store,
        paths = unique_paths,
        columns = parquet_cols,
        limit = read_limit,
        chunk_size = read_chunk_size,
        include_source_file = need_source,
        source_file_col = source_col,
        union_by_name = TRUE
    )

    drop_source <- need_source && !(source_col %in% columns)
    if (!nrow(raw)) {
        if (drop_source && source_col %in% names(raw)) {
            data.table::set(raw, j = source_col, value = NULL)
        }
        if (!is.null(metadata)) {
            meta_first <- metadata(records, 1L)
            meta_names <- names(meta_first)
            for (name in meta_names) {
                data.table::set(raw, j = name, value = meta_first[[name]][0L])
            }
            data.table::setcolorder(
                raw,
                c(meta_names, setdiff(names(raw), meta_names))
            )
        }
        return(shift_inspect__select_data_columns(raw, columns, stage))
    }

    if (need_source) {
        g_src <- collapse::GRP(raw[[source_col]], sort = FALSE)
        src_splits <- collapse::gsplit(
            seq_len(nrow(raw)),
            g_src,
            use.g.names = FALSE
        )
        rec_pos <- collapse::fmatch(paths, g_src$groups[[1L]])
        valid_idx <- collapse::whichNA(rec_pos, invert = TRUE)
        if (!length(valid_idx)) {
            if (drop_source && source_col %in% names(raw)) {
                data.table::set(raw, j = source_col, value = NULL)
            }
            return(shift_inspect__select_data_columns(
                raw[0L],
                columns,
                stage
            ))
        }
        matched_splits <- src_splits[rec_pos[valid_idx]]
        row_order <- unlist(matched_splits, use.names = FALSE)
        dt <- if (!has_dup_paths && identical(row_order, seq_len(nrow(raw)))) {
            raw
        } else {
            collapse::ss(raw, row_order, check = FALSE)
        }
        if (drop_source && source_col %in% names(dt)) {
            data.table::set(dt, j = source_col, value = NULL)
        }
        if (!is.null(metadata)) {
            counts <- lengths(matched_splits)
            meta_rows <- lapply(valid_idx, function(i) metadata(records, i))
            meta_dt <- data.table::rbindlist(
                meta_rows,
                use.names = TRUE,
                fill = TRUE
            )
            meta_names <- names(meta_dt)
            expand_idx <- rep.int(seq_along(valid_idx), counts)
            for (name in meta_names) {
                data.table::set(
                    dt,
                    j = name,
                    value = meta_dt[[name]][expand_idx]
                )
            }
            data.table::setcolorder(
                dt,
                c(meta_names, setdiff(names(dt), meta_names))
            )
        }
    } else {
        dt <- raw
    }

    if (is.finite(n) && nrow(dt) > n) {
        dt <- collapse::ss(dt, seq_len(n), check = FALSE)
    }
    shift_inspect__select_data_columns(dt, columns, stage)
}
# }}}

# shift_inspect__select_data_columns {{{
shift_inspect__select_data_columns <- function(dt, columns, stage) {
    if (is.null(columns)) {
        return(dt)
    }
    unknown <- setdiff(columns, names(dt))
    if (length(unknown)) {
        cli::cli_abort("Unknown {stage} data column(s): {.val {unknown}}.")
    }
    dt[, columns, with = FALSE]
}
# }}}

# shift_inspect__add_constant_columns {{{
shift_inspect__add_constant_columns <- function(dt, values) {
    for (name in names(values)) {
        data.table::set(dt, j = name, value = values[[name]])
    }
    data.table::setcolorder(
        dt,
        c(names(values), setdiff(names(dt), names(values)))
    )
    dt
}
# }}}

# Read ordered artifact records under one global row allowance. When `reader`
# is NULL, Parquet artifacts are read in bounded multi-file DuckDB batches via
# store_parquet__read_chunks(); custom readers (e.g. EPW files) iterate per file.
# shift_inspect__read_artifact_rows {{{
shift_inspect__read_artifact_rows <- function(
    store,
    records,
    n,
    columns = NULL,
    path_column,
    reader = NULL,
    metadata = NULL,
    missing,
    stage
) {
    if (is.null(reader)) {
        return(shift_inspect__read_parquet_rows(
            store = store,
            records = records,
            n = n,
            columns = columns,
            path_column = path_column,
            metadata = metadata,
            missing = missing,
            stage = stage
        ))
    }
    pieces <- vector("list", nrow(records))
    remaining <- n
    for (i in seq_len(nrow(records))) {
        if (remaining <= 0L) {
            break
        }
        path <- store_abs_path(records[[path_column]][[i]], root = store$path)
        if (!file.exists(path)) {
            cli::cli_abort(missing)
        }

        dt <- data.table::as.data.table(reader(path, remaining, columns))
        if (!is.null(metadata)) {
            # Add record-level identity before selecting requested columns so
            # callers may request both stored and manifest-backed fields.
            dt <- shift_inspect__add_constant_columns(dt, metadata(records, i))
        }
        pieces[[i]] <- shift_inspect__select_data_columns(dt, columns, stage)
        remaining <- remaining - nrow(dt)
    }

    pieces <- Filter(Negate(is.null), pieces)
    if (!length(pieces)) {
        return(data.table::data.table())
    }
    data.table::rbindlist(pieces, use.names = TRUE, fill = TRUE)
}
# }}}

# Read morphed Parquet artifacts with their persisted result identity columns.
# shift_inspect__read_morph_data {{{
shift_inspect__read_morph_data <- function(store, results, n, columns) {
    results <- store_catalog__normalize_storage_state(
        results,
        default_state = "internal",
        include_export = FALSE
    )
    if (nrow(results)) {
        for (i in seq_len(nrow(results))) {
            if (
                !identical(
                    state__chr1(results[["storage_state"]][[i]]),
                    "pruned"
                )
            ) {
                next
            }
            rel_p <- state__chr1(results[["output_path"]][[i]])
            abs_p <- if (!is.na(rel_p) && nzchar(rel_p)) {
                store_abs_path(rel_p, root = store$path)
            } else {
                ""
            }
            if (!nzchar(abs_p) || !file.exists(abs_p)) {
                cli::cli_abort(
                    c(
                        "Morphed Parquet artifact has been pruned after EPW generation.",
                        "x" = "Missing pruned artifact for result {.val {results$result_id[[i]]}}.",
                        "i" = "Inspect final EPW data via {.fn shift_outputs} / {.fn shift_data}, or run {.fn shift_resume} to rebuild offline."
                    ),
                    class = "epwshiftr_artifact_pruned"
                )
            }
        }
    }
    shift_inspect__read_artifact_rows(
        store,
        results,
        n = n,
        columns = columns,
        path_column = "output_path",
        metadata = function(records, i) {
            list(
                result_id = records$result_id[[i]],
                morph_id = records$morph_id[[i]],
                case_id = records$case_id[[i]],
                output_path = records$output_path[[i]],
                output_type = records$output_type[[i]],
                sequence_id = records$sequence_id[[i]],
                weather_year = records$weather_year[[i]],
                calendar = records$calendar[[i]],
                stochastic_seed = records$stochastic_seed[[i]]
            )
        },
        missing = c(
            "Morphed Parquet data file is missing.",
            "x" = "{.path {path}}",
            "i" = "Run {.fn shift_morph} again or inspect `shift_inspect(..., \"diagnostics\")`."
        ),
        stage = "morphed"
    )
}
# }}}

# Extract non-empty output IDs persisted on a ShiftOutputs stage object.
# shift_inspect__stage_output_ids {{{
shift_inspect__stage_output_ids <- function(stage) {
    if (
        is.null(stage) ||
            !S7::S7_inherits(stage, ShiftOutputs) ||
            !is.data.frame(stage@meta$outputs) ||
            !nrow(stage@meta$outputs) ||
            !"output_id" %in% names(stage@meta$outputs)
    ) {
        return(character())
    }
    state__chr_nonempty(stage@meta$outputs$output_id)
}
# }}}

# Resolve one integrity-verified disk path and status ("ok", "missing",
# "pruned", or "corrupted") per epw_output row, preferring validated exports
# and safely falling back to verified store-internal EPW copies when present.
# shift_inspect__resolve_verified_epw_paths {{{
shift_inspect__resolve_verified_epw_paths <- function(outputs, store) {
    outputs <- store_catalog__normalize_storage_state(
        outputs,
        default_state = "internal",
        include_export = TRUE
    )
    n <- nrow(outputs)
    paths <- rep.int(NA_character_, n)
    status <- rep.int("missing", n)
    if (!n) {
        return(list(paths = paths, status = status))
    }
    store_path <- if (is.character(store)) {
        state__chr1(store)
    } else if (!is.null(store)) {
        state__chr1(store$path)
    } else {
        NA_character_
    }
    path_cols <- intersect(
        c("path", "output_path", "relative_path"),
        names(outputs)
    )
    int_col <- if (length(path_cols)) path_cols[[1L]] else NULL
    has_exp <- "export_path" %in% names(outputs)

    for (i in seq_len(n)) {
        row_i <- data.table::copy(outputs[i, , drop = FALSE])
        st <- state__chr1(row_i[["storage_state"]][[1L]])
        exp_raw <- if (has_exp) {
            state__chr1(row_i[["export_path"]][[1L]])
        } else {
            NA_character_
        }
        exp_abs <- if (!is.na(exp_raw) && nzchar(exp_raw)) {
            path.expand(exp_raw)
        } else {
            NA_character_
        }
        int_raw <- if (!is.null(int_col)) {
            state__chr1(row_i[[int_col]][[1L]])
        } else {
            NA_character_
        }
        int_abs <- if (
            !is.na(int_raw) &&
                nzchar(int_raw) &&
                !is.na(store_path) &&
                nzchar(store_path)
        ) {
            store_abs_path(int_raw, root = store_path)
        } else {
            NA_character_
        }

        if (identical(st, "external")) {
            if (is.na(exp_abs) || !file.exists(exp_abs)) {
                status[[i]] <- "missing"
            } else if (
                morph_store__export_file_valid(
                    row_i,
                    store,
                    export_path = exp_abs,
                    verify_hash = TRUE,
                    require_integrity = TRUE
                )
            ) {
                paths[[i]] <- exp_abs
                status[[i]] <- "ok"
            } else {
                status[[i]] <- "corrupted"
            }
            next
        }

        if (identical(st, "pruned")) {
            if (is.na(exp_abs) || !file.exists(exp_abs)) {
                status[[i]] <- "pruned"
            } else if (
                morph_store__export_file_valid(
                    row_i,
                    store,
                    export_path = exp_abs,
                    verify_hash = TRUE,
                    require_integrity = TRUE
                )
            ) {
                paths[[i]] <- exp_abs
                status[[i]] <- "ok"
            } else {
                status[[i]] <- "corrupted"
            }
            next
        }

        if (
            !is.na(exp_abs) &&
                file.exists(exp_abs) &&
                morph_store__export_file_valid(
                    row_i,
                    store,
                    export_path = exp_abs,
                    verify_hash = TRUE,
                    require_integrity = TRUE
                )
        ) {
            paths[[i]] <- exp_abs
            status[[i]] <- "ok"
            next
        }
        if (
            !is.na(int_abs) &&
                file.exists(int_abs) &&
                morph_store__epw_output_file_valid(
                    row_i,
                    store,
                    verify_hash = TRUE,
                    check_export = FALSE
                )
        ) {
            paths[[i]] <- int_abs
            status[[i]] <- "ok"
        } else if (
            (!is.na(int_abs) && file.exists(int_abs)) ||
                (!is.na(exp_abs) && file.exists(exp_abs))
        ) {
            status[[i]] <- "corrupted"
        } else {
            status[[i]] <- "missing"
        }
    }
    list(paths = paths, status = status)
}
# }}}

# Read EPW artifacts with output-manifest identity and bounded weather rows.
# shift_inspect__read_epw_output_data {{{
shift_inspect__read_epw_output_data <- function(store, outputs, n, columns) {
    outputs <- store_catalog__normalize_storage_state(
        outputs,
        default_state = "internal",
        include_export = TRUE
    )
    n_rows <- nrow(outputs)
    if (!n_rows || isTRUE(n <= 0L)) {
        return(data.table::data.table())
    }
    pieces <- vector("list", n_rows)
    remaining <- n
    for (i in seq_len(n_rows)) {
        if (remaining <= 0L) {
            break
        }
        row_i <- outputs[i, , drop = FALSE]
        resolved <- shift_inspect__resolve_verified_epw_paths(row_i, store)
        st_res <- resolved$status[[1L]]
        if (identical(st_res, "corrupted")) {
            cli::cli_abort(
                c(
                    "EPW output artifact failed integrity verification.",
                    "x" = "Corrupted artifact for output {.val {row_i$output_id[[1L]]}}.",
                    "i" = "Run {.fn shift_resume} or {.fn shift_write} with {.code overwrite = TRUE} to rebuild this EPW output."
                ),
                class = "epwshiftr_artifact_corrupted"
            )
        }
        if (identical(st_res, "pruned")) {
            cli::cli_abort(
                c(
                    "EPW output artifact has been pruned from store storage.",
                    "x" = "Missing pruned artifact for output {.val {row_i$output_id[[1L]]}}.",
                    "i" = "Run {.fn shift_resume} to rebuild this EPW output offline."
                ),
                class = "epwshiftr_artifact_pruned"
            )
        }
        if (!identical(st_res, "ok")) {
            cli::cli_abort(c(
                "EPW output file path is missing for output {.val {row_i$output_id[[1L]]}}.",
                "i" = "Run {.fn shift_write} or {.fn shift_resume} to rebuild this EPW output."
            ))
        }
        dt <- data.table::as.data.table(
            epw_file_read(resolved$paths[[1L]])$data()
        )
        if (!is.infinite(remaining)) {
            dt <- utils::head(dt, remaining)
        }
        dt <- shift_inspect__add_constant_columns(
            dt,
            list(
                output_id = row_i$output_id[[1L]],
                morph_id = row_i$morph_id[[1L]],
                case_id = row_i$case_id[[1L]],
                source_id = row_i$source_id[[1L]],
                experiment_id = row_i$experiment_id[[1L]],
                variant_label = row_i$variant_label[[1L]],
                period = row_i$period[[1L]],
                output_type = row_i$output_type[[1L]],
                sequence_id = row_i$sequence_id[[1L]],
                weather_year = row_i$weather_year[[1L]],
                calendar = row_i$calendar[[1L]],
                stochastic_seed = row_i$stochastic_seed[[1L]],
                path = row_i$path[[1L]],
                export_path = row_i$export_path[[1L]]
            )
        )
        pieces[[i]] <- shift_inspect__select_data_columns(
            dt,
            columns,
            "EPW output"
        )
        remaining <- remaining - nrow(dt)
    }
    pieces <- Filter(Negate(is.null), pieces)
    if (!length(pieces)) {
        return(data.table::data.table())
    }
    data.table::rbindlist(pieces, use.names = TRUE, fill = TRUE)
}
# }}}

# shift_inspect__stage_query_result {{{
shift_inspect__stage_query_result <- function(
    store,
    query_id,
    result_type = NULL
) {
    checkmate::assert_string(query_id, min.chars = 1L)
    checkmate::assert_choice(
        result_type,
        c("File", "Aggregation"),
        null.ok = TRUE
    )

    runs <- shift_inspect__query_run(store, query_id)
    if (!nrow(runs)) {
        cli::cli_abort(
            "No stored File query result was found for this shift stage."
        )
    }

    run <- runs[1L]
    if (
        !is.null(result_type) && !identical(run$result_type[[1L]], result_type)
    ) {
        cli::cli_abort(
            "The stored query result has type {.val {run$result_type[[1L]]}}, not {.val {result_type}}."
        )
    }

    query_file <- file.path(store$path, run$query_file[[1L]])
    if (!file.exists(query_file)) {
        cli::cli_abort(
            "The stored query result file no longer exists: {.path {query_file}}."
        )
    }

    schema <- switch(
        run$result_type[[1L]],
        File = schema__compiled("RESULT_FILE"),
        Aggregation = schema__compiled("RESULT_AGGREGATION"),
        cli::cli_abort(
            "Unsupported stored query result type: {.val {run$result_type[[1L]]}}."
        )
    )
    loaded <- query__load(query_file, schema)
    generator <- switch(
        run$result_type[[1L]],
        File = EsgResultFile,
        Aggregation = EsgResultAggregation
    )
    query_result__new(
        generator,
        index_node = loaded$index_node,
        params = loaded$parameter,
        result = loaded$response,
        context = loaded$context
    )
}
# }}}

# Refresh persisted batch/run handles when requested while leaving immutable
# stage and plan objects untouched.
# shift_inspect__refresh_if_needed {{{
shift_inspect__refresh_if_needed <- function(x, refresh = TRUE) {
    if (
        isTRUE(refresh) &&
            (S7::S7_inherits(x, ShiftBatch) || S7::S7_inherits(x, ShiftRun))
    ) {
        return(shift_inspect__refresh(x))
    }
    x
}
# }}}

# Validate stage input, optionally refresh persisted handles, and dispatch
# uniformly across ShiftBatch children or a single stage.
# shift_inspect__batch_or_stage {{{
shift_inspect__batch_or_stage <- function(x, fn, refresh = NULL) {
    shift_stage__assert_stage(x)
    if (!is.null(refresh)) {
        checkmate::assert_flag(refresh)
        x <- shift_inspect__refresh_if_needed(x, refresh)
    }
    if (S7::S7_inherits(x, ShiftBatch)) {
        return(shift_batch__inspect(
            x@meta$children,
            x@meta$manifest,
            fn
        ))
    }
    fn(x)
}
# }}}

# Compatibility wrapper retained for external callers outside shift-inspect.R
# (shift-persist.R, shift-run.R, shift-stage.R, test-shift-stage.R) while
# delegating lifecycle handling to shift_run_store__with_store().
# shift_inspect__with_store {{{
shift_inspect__with_store <- function(
    x,
    fn,
    create = FALSE,
    allow_error = FALSE,
    default = NULL
) {
    shift_run_store__with_store(
        x,
        fn,
        create = create,
        allow_error = allow_error,
        default = default,
        opener = shift_inspect__store
    )
}
# }}}

#' @keywords internal
#' @noRd
# shift_explain {{{
shift_explain <- function(x, ..., refresh = TRUE) {
    # Preserve method/model identity when explaining independent child plans
    # or runs restored from a batch receipt.
    shift_inspect__batch_or_stage(
        x,
        function(stage) {
            if (S7::S7_inherits(stage, ShiftPlan)) {
                return(shift_print__plan_explain(stage))
            }
            if (S7::S7_inherits(stage, ShiftRun)) {
                row <- stage@meta$run
                fields <- c(
                    "run_id",
                    "status",
                    "current_stage",
                    "spec_hash",
                    "output_dir",
                    "last_error"
                )
                out <- data.table::data.table(
                    field = fields,
                    value = as.character(unlist(
                        row[, fields, with = FALSE],
                        use.names = FALSE
                    ))
                )
                steps <- data.table::as.data.table(stage@meta$steps)
                if (nrow(steps)) {
                    out <- data.table::rbindlist(
                        list(
                            out,
                            data.table::data.table(
                                field = c(
                                    "steps",
                                    "latest_step",
                                    "latest_task"
                                ),
                                value = c(
                                    nrow(steps),
                                    steps$step_id[[nrow(steps)]],
                                    steps$task[[nrow(steps)]]
                                )
                            )
                        ),
                        use.names = TRUE
                    )
                }
                return(out)
            }
            cli::cli_abort(
                "{.fn shift_inspect} expects a {.cls ShiftPlan} or {.cls ShiftRun}."
            )
        },
        refresh = refresh
    )
}
# }}}

# internal stage inspectors
# shift_inspect__refresh {{{
shift_inspect__refresh <- function(x) {
    shift_stage__assert_stage(x)
    if (S7::S7_inherits(x, ShiftBatch)) {
        return(shift_batch__refresh(x))
    }
    if (S7::S7_inherits(x, ShiftRun)) {
        return(shift_run_get(x@ids$run_id, store = x@store_path))
    }
    if (S7::S7_inherits(x, ShiftRequest)) {
        return(x)
    }
    x@diagnostics <- shift_stage__diagnostics_empty()
    x@diagnostics <- shift_check(x, strict = FALSE)
    x
}
# }}}

# shift_inspect__ids {{{
shift_inspect__ids <- function(x, refresh = TRUE) {
    shift_stage__assert_stage(x)
    checkmate::assert_flag(refresh)
    shift_inspect__refresh_if_needed(x, refresh)@ids
}
# }}}

#' @keywords internal
#' @noRd
# shift_cases {{{
shift_cases <- function(x, refresh = TRUE) {
    shift_inspect__batch_or_stage(
        x,
        function(stage) {
            if (S7::S7_inherits(stage, ShiftPlan)) {
                return(data.table::as.data.table(data.table::copy(
                    stage@meta$expected_cases
                )))
            }
            if (S7::S7_inherits(stage, ShiftRun)) {
                return(data.table::as.data.table(data.table::copy(
                    stage@meta$cases
                )))
            }
            data.table::data.table()
        },
        refresh = refresh
    )
}
# }}}

#' @keywords internal
#' @noRd
# shift_missing {{{
shift_missing <- function(x, refresh = TRUE) {
    cases <- shift_cases(x, refresh = refresh)
    if (!nrow(cases)) {
        return(cases)
    }
    cases[required %in% TRUE & !status %in% "completed"]
}
# }}}

# Share read-only run inspection while allowing batch history to request only
# its own runs. Locked stores use the same saved live snapshots as public history.
# shift_inspect__runs {{{
shift_inspect__runs <- function(store, run_ids = NULL) {
    shift_run_store__runs(store, run_ids = run_ids)
}
# }}}

#' @rdname shift_api
#' @export
# shift_id {{{
shift_id <- function(x) {
    shift_stage__assert_stage(x)
    if (S7::S7_inherits(x, ShiftBatch)) {
        return(state__nonempty_chr1(x@ids$batch_id, default = NA_character_))
    }
    if (S7::S7_inherits(x, ShiftRun)) {
        return(state__nonempty_chr1(x@ids$run_id, default = NA_character_))
    }
    ids <- x@ids
    if (!is.list(ids) || !length(ids)) {
        return(NA_character_)
    }
    priority <- c(
        "batch_id",
        "run_id",
        "morph_id",
        "plan_id",
        "session_id",
        "query_id",
        "request_id"
    )
    for (key in priority) {
        val <- state__nonempty_chr1(ids[[key]], default = NULL)
        if (!is.null(val)) {
            return(val)
        }
    }
    NA_character_
}
# }}}

#' @rdname shift_api
#' @export
# shift_get {{{
shift_get <- function(id, store = NULL) {
    if (S7::S7_inherits(id, ShiftBatch)) {
        return(shift_batch_get(
            id@ids$batch_id,
            store = shift_stage__coalesce(store, id@store_path)
        ))
    }
    if (
        S7::S7_inherits(id, ShiftStage) ||
            inherits(id, "EsgResultDataset")
    ) {
        return(shift_run_store__run_get(id, store = store))
    }
    checkmate::assert_string(id, min.chars = 1L)
    if (grepl("^[A-Za-z0-9_-]+$", id)) {
        root <- shift_batch__store_root(store)
        is_direct_batch_root <- identical(basename(root), id)
        batch_root <- if (is_direct_batch_root) {
            root
        } else {
            file.path(root, "batches", id)
        }
        if (
            file.exists(shift_batch__receipt_path(batch_root)) ||
                (!is_direct_batch_root && dir.exists(batch_root))
        ) {
            return(shift_batch_get(id, store = store))
        }
    }
    shift_run_store__run_get(id, store = store)
}
# }}}

# Resolve a stage/run/batch handle or a saved run/batch ID consistently.
# shift_inspect__resolve_target {{{
shift_inspect__resolve_target <- function(x, store = NULL) {
    if (is.character(x)) {
        return(shift_get(x, store = store))
    }
    x
}
# }}}

#' @rdname shift_api
#' @param what Diagnostic or troubleshooting view to inspect in
#'   [shift_inspect()]: `"diagnostics"`, `"cases"`, `"missing"`, `"coverage"`,
#'   `"selection"`, `"explain"`, `"logs"`, or `"files"`. On CMIP6
#'   `subset_blocks` extractions, `"coverage"` reports per-source `status`,
#'   `acquisition_method` (`"opendap"` or `"http"`), `gap_kind`, and
#'   `retry_after`.
#' @param severity Optional diagnostic severities to keep when
#'   `what = "diagnostics"`.
#' @param tail Maximum number of trailing execution log lines to return when
#'   `what = "logs"`.
#' @export
# shift_inspect {{{
shift_inspect <- function(
    x,
    what = c(
        "diagnostics",
        "cases",
        "missing",
        "coverage",
        "selection",
        "explain",
        "logs",
        "files"
    ),
    store = NULL,
    refresh = TRUE,
    severity = NULL,
    tail = 100L,
    ...
) {
    what <- match.arg(what)
    checkmate::assert_flag(refresh)
    resolved_from_id <- is.character(x)
    target <- shift_inspect__resolve_target(x, store = store)
    effective_refresh <- if (resolved_from_id) FALSE else refresh
    res <- switch(
        what,
        diagnostics = shift_diagnostics(
            target,
            severity = severity,
            refresh = effective_refresh
        ),
        cases = shift_cases(
            target,
            refresh = effective_refresh
        ),
        missing = shift_missing(
            target,
            refresh = effective_refresh
        ),
        coverage = shift_coverage(
            target,
            refresh = effective_refresh
        ),
        selection = shift_selection(
            target,
            store = store,
            refresh = effective_refresh
        ),
        explain = shift_explain(
            target,
            refresh = effective_refresh,
            ...
        ),
        logs = shift_logs(
            target,
            store = store,
            tail = tail,
            refresh = effective_refresh
        ),
        files = shift_files(
            target
        )
    )
    if (
        what %in%
            c(
                "diagnostics",
                "cases",
                "missing",
                "coverage",
                "explain",
                "logs"
            )
    ) {
        return(shift_table__new(res, view = what))
    }
    res
}
# }}}

#' @keywords internal
#' @noRd
# shift_run_get {{{
shift_run_get <- function(run_id, store = NULL) {
    shift_run_store__run_get(run_id, store = store)
}
# }}}

# Reconstruct the latest completed standalone result from its persisted stage
# reference. Future EPW runs continue to return their existing output stage
# when it is available on the in-process handle, or rebuild ShiftOutputs from
# persisted epw_output rows after reopening.
# shift_inspect__result {{{
shift_inspect__result <- function(x, store = NULL) {
    output_stage <- if (
        S7::S7_inherits(x, ShiftRun) &&
            S7::S7_inherits(x@meta$output_stage, ShiftStage)
    ) {
        x@meta$output_stage
    } else {
        NULL
    }
    run <- if (S7::S7_inherits(x, ShiftRun)) {
        shift_inspect__refresh(x)
    } else {
        shift_run_get(x, store = store)
    }
    if (S7::S7_inherits(run@meta$output_stage, ShiftStage)) {
        return(shift_run__datasets_unwrap(run@meta$output_stage))
    }
    if (S7::S7_inherits(output_stage, ShiftStage)) {
        return(shift_run__datasets_unwrap(output_stage))
    }
    stage <- shift_run_store__with_store(run, function(opened) {
        step <- shift_run_store__latest_step(
            opened,
            run@ids$run_id,
            completed = TRUE
        )
        if (!nrow(step)) {
            morph_id <- state__chr1(run@ids$morph_id)
            if (
                identical(
                    as.character(run@meta$run$task[[1L]]),
                    "future_epw"
                ) &&
                    !is.na(morph_id) &&
                    nzchar(morph_id)
            ) {
                outputs <- shift_inspect__epw_output_rows(opened, morph_id)
                cases <- shift_run_store__cases_read(opened, run@ids$run_id)
                outputs <- shift_inspect__filter_run_outputs(
                    outputs,
                    run = run,
                    cases = cases
                )
                outputs <- shift_outputs_enrich__attach_run_export_paths(
                    outputs,
                    run = run,
                    cases = cases
                )
                if (nrow(outputs)) {
                    export_dir <- state__chr1(run@meta$run$output_dir[[1L]])
                    if (is.na(export_dir) || !nzchar(export_dir)) {
                        export_dir <- NULL
                    }
                    outputs <- shift_outputs_enrich__epw_outputs(
                        store = opened,
                        outputs = outputs,
                        run = run,
                        cases = run@meta$cases,
                        stage = run
                    )
                    return(shift_stage__new(
                        ShiftOutputs,
                        "outputs",
                        store_path = run@store_path,
                        ids = run@ids,
                        meta = list(
                            format = "epw",
                            outputs = outputs,
                            paths = shift_stage__effective_output_paths(
                                outputs
                            ),
                            export_dir = export_dir
                        )
                    ))
                }
            }
            cli::cli_abort(
                "Shift run {.val {run@ids$run_id}} has no completed stage result."
            )
        }
        ref <- shift_run_store__decode_json(
            step$output_stage_json,
            simplify = FALSE,
            strict = TRUE
        )
        shift_persist__stage_from_ref(ref)
    })
    shift_run__datasets_unwrap(stage)
}
# }}}

#' @keywords internal
#' @noRd
# shift_logs {{{
shift_logs <- function(x, store = NULL, tail = 100L, refresh = TRUE) {
    checkmate::assert_count(tail, positive = FALSE)
    checkmate::assert_flag(refresh)
    if (S7::S7_inherits(x, ShiftBatch)) {
        x <- shift_inspect__refresh_if_needed(x, refresh)
        job <- shift_batch_execution__job_read(x@store_path)
        if (!is.null(job) && isTRUE(job$background)) {
            # The coordinator captures shared reads and child stdout together;
            # return it once instead of repeating it for every child.
            path <- file.path(x@store_path, paste0(job$id, ".log"))
            lines <- if (file.exists(path)) {
                utils::tail(readLines(path, warn = FALSE), tail)
            } else {
                character()
            }
            return(data.table::data.table(
                job_id = rep(job$id, length(lines)),
                source = rep("process", length(lines)),
                line = seq_along(lines),
                message = lines
            ))
        }
        return(shift_batch__inspect(
            x@meta$children,
            x@meta$manifest,
            function(child) {
                if (S7::S7_inherits(child, ShiftPlan)) {
                    return(data.table::data.table())
                }
                shift_logs(child, tail = tail, refresh = FALSE)
            }
        ))
    }
    run <- if (S7::S7_inherits(x, ShiftRun) && !isTRUE(refresh)) {
        x
    } else {
        shift_run_store__run_get(x, store = store)
    }
    downloader_logs <- shift_run_store__with_store(run, function(run_store) {
        download_context <- shift_run_store__background_download_context(
            run_store,
            run@ids$run_id,
            active_only = FALSE
        )
        if (is.null(download_context) || !nrow(download_context$jobs)) {
            return(NULL)
        }
        downloader_job_id <- as.character(download_context$jobs$job_id[[
            nrow(download_context$jobs)
        ]])
        logs <- data.table::as.data.table(
            download_context$downloader$job_logs(downloader_job_id, tail = tail)
        )
        if (!nrow(logs)) {
            return(NULL)
        }
        data.table::set(logs, j = "source", value = "downloader")
        # Character column selection avoids data.table's NSE here so R CMD
        # check does not mistake Downloader log fields for global symbols.
        logs[, c("job_id", "source", "line", "message"), with = FALSE]
    })
    if (!is.null(downloader_logs)) {
        return(downloader_logs)
    }
    jobs <- data.table::as.data.table(run@meta$jobs)
    job <- if (nrow(jobs)) jobs[which.max(jobs[["attempt"]])] else jobs
    if (!nrow(job)) {
        return(data.table::data.table())
    }
    path <- as.character(job$log_path[[1L]])
    has_file_log <- !is.na(path) && nzchar(path) && file.exists(path)
    foreground_events <- identical(as.character(job$mode[[1L]]), "foreground")
    lines <- if (has_file_log) {
        readLines(path, warn = FALSE)
    } else if (foreground_events) {
        # Foreground attempts have no redirected stdout file. Their durable
        # workflow events remain a useful execution log and make the failure
        # hint valid for both foreground and background runs.
        event_rows <- data.table::as.data.table(run@meta$events)
        if (tail == 0L || !nrow(event_rows)) {
            character()
        } else {
            event_rows <- utils::tail(event_rows, tail)
            ui_spec <- shift_run_store__decode_json(
                job$ui_json,
                default = list()
            )
            detail <- as.character(shift_stage__coalesce(
                ui_spec$detail,
                "normal"
            ))
            vapply(
                seq_len(nrow(event_rows)),
                function(i) {
                    shift_ui_view__ui_persisted_event_line(
                        event_rows[i],
                        detail = detail,
                        width = NULL
                    )
                },
                character(1L)
            )
        }
    } else {
        character()
    }
    if (has_file_log) {
        lines <- utils::tail(lines, tail)
    }
    data.table::data.table(
        job_id = rep(job$job_id[[1L]], length(lines)),
        source = rep(if (has_file_log) "process" else "event", length(lines)),
        line = seq_along(lines),
        message = lines
    )
}
# }}}

#' @keywords internal
#' @noRd
# shift_files {{{
shift_files <- function(x) {
    shift_stage__assert_stage(x)
    ids <- shift_inspect__ids(x)
    if (
        is.null(ids$query_id) ||
            !length(ids$query_id) ||
            is.na(ids$query_id[[1L]])
    ) {
        cli::cli_abort(
            "No File result is available before {.fn shift_collect}."
        )
    }

    shift_run_store__with_store(x, function(store) {
        shift_inspect__stage_query_result(
            store,
            ids$query_id[[1L]],
            result_type = "File"
        )
    })
}
# }}}

#' @rdname shift_api
#' @param n Maximum number of data rows to read. Use `Inf` to read all rows.
#' @param case_id Optional morphing case IDs to read from morphed or EPW output
#'   stages.
#' @param columns Optional data columns to keep.
#' @param refresh In [shift_control()], whether to refresh remote catalogs and
#'   service addresses instead of resuming persisted inputs. In [shift_ui()],
#'   minimum seconds between visual animation frames. In `ShiftRun` inspectors,
#'   whether to reload persisted state first.
#' @param experiments Optional experiment ID filter (e.g., `"historical"`,
#'   `"ssp585"`) when reading CMIP6 subset data via [shift_data()].
#' @param spatial Spatial representation when reading CMIP6 `subset_blocks`
#'   data via [shift_data()]: `"raw_neighborhood"` returns raw 2x2 native GCM
#'   grid corner values, while `"nearest"`, `"bilinear"`, `"idw"`, and `"mean"`
#'   resample stored neighborhoods into point time series.
#' @export
# shift_data {{{
shift_data <- function(
    x,
    n = 100L,
    variables = NULL,
    sites = NULL,
    experiments = NULL,
    spatial = c("raw_neighborhood", "nearest", "bilinear", "idw", "mean"),
    case_id = NULL,
    columns = NULL,
    store = NULL,
    refresh = TRUE
) {
    spatial <- match.arg(spatial)
    out <- shift_inspect__data_impl(
        x = x,
        n = n,
        variables = variables,
        sites = sites,
        experiments = experiments,
        spatial = spatial,
        case_id = case_id,
        columns = columns,
        store = store,
        refresh = refresh
    )
    shift_table__new(out, view = "data")
}
# }}}

# Internal unboxed worker for shift_data() so recursive batch and child calls
# avoid redundant shift_table wrapping before final return.
# shift_inspect__data_impl {{{
shift_inspect__data_impl <- function(
    x,
    n = 100L,
    variables = NULL,
    sites = NULL,
    experiments = NULL,
    spatial = "raw_neighborhood",
    case_id = NULL,
    columns = NULL,
    store = NULL,
    refresh = TRUE
) {
    checkmate::assert_character(
        variables,
        any.missing = FALSE,
        min.len = 1L,
        null.ok = TRUE
    )
    checkmate::assert_character(
        experiments,
        any.missing = FALSE,
        min.len = 1L,
        null.ok = TRUE
    )
    checkmate::assert_character(
        case_id,
        any.missing = FALSE,
        min.len = 1L,
        null.ok = TRUE
    )
    checkmate::assert_character(
        columns,
        any.missing = FALSE,
        min.len = 1L,
        unique = TRUE,
        null.ok = TRUE
    )
    n <- shift_inspect__data_limit(n)
    if (inherits(x, "EsgStore")) {
        if (identical(n, 0L)) {
            return(data.table::data.table())
        }
        dt <- subset_adapter__read_table(
            store = x,
            sites = sites,
            variables = variables,
            experiments = experiments,
            spatial = spatial,
            case_id = case_id,
            n = n
        )
        if (nrow(dt) && !is.null(columns)) {
            keep <- intersect(columns, names(dt))
            dt <- dt[, keep, with = FALSE]
        }
        return(dt[])
    }

    resolved_from_id <- is.character(x)
    x <- shift_inspect__resolve_target(x, store = store)
    shift_stage__assert_stage(x)
    checkmate::assert_flag(refresh)
    x <- shift_inspect__refresh_if_needed(
        x,
        if (resolved_from_id) FALSE else refresh
    )
    if (S7::S7_inherits(x, ShiftBatch)) {
        # Read independent child stores with one overall row limit. Identity
        # columns belong to the batch manifest, not the child Parquet schema.
        identity <- c(
            "site_id",
            "child_key",
            "method",
            "scale",
            "reconstruction",
            "model",
            "member",
            "grid"
        )
        child_columns <- if (is.null(columns)) {
            NULL
        } else {
            setdiff(columns, identity)
        }
        if (!length(child_columns)) {
            child_columns <- NULL
        }
        rows <- list()
        remaining <- n
        for (index in seq_along(x@meta$children)) {
            if (remaining <= 0) {
                break
            }
            child <- x@meta$children[[index]]
            if (S7::S7_inherits(child, ShiftPlan)) {
                next
            }
            value <- shift_inspect__data_impl(
                child,
                n = remaining,
                variables = variables,
                case_id = case_id,
                columns = child_columns,
                refresh = FALSE
            )
            value <- shift_batch__attach_identity_cols(
                value,
                x@meta$manifest[index]
            )
            if (nrow(value) && !is.null(columns)) {
                value <- value[,
                    intersect(c(identity, columns), names(value)),
                    with = FALSE
                ]
            }
            rows[[index]] <- value
            remaining <- remaining - nrow(value)
        }
        return(data.table::rbindlist(rows, use.names = TRUE, fill = TRUE))
    }
    if (S7::S7_inherits(x, ShiftRun)) {
        if (
            isTRUE(x@meta$live) &&
                shift_status(x, refresh = FALSE) %in% STATE_ACTIVE_STATUSES
        ) {
            return(data.table::data.table())
        }
        if (!identical(as.character(x@meta$run$task[[1L]]), "future_epw")) {
            stage <- tryCatch(shift_inspect__result(x), error = function(e) {
                NULL
            })
            supported <- !is.null(stage) &&
                any(vapply(
                    list(ShiftClimate, ShiftMorphed, ShiftOutputs),
                    function(class) S7::S7_inherits(stage, class),
                    logical(1L)
                ))
            if (!isTRUE(supported)) {
                return(data.table::data.table())
            }
            return(shift_inspect__data_impl(
                stage,
                n = n,
                variables = variables,
                sites = sites,
                experiments = experiments,
                spatial = spatial,
                case_id = case_id,
                columns = columns,
                refresh = FALSE
            ))
        }
        stage <- x@meta$output_stage
        if (!S7::S7_inherits(stage, ShiftOutputs)) {
            morph_id <- x@ids$morph_id
            if (is.na(morph_id) || !nzchar(morph_id)) {
                return(data.table::data.table())
            }
            stage <- shift_stage__new(
                ShiftOutputs,
                "epw",
                store_path = x@store_path,
                ids = list(morph_id = morph_id),
                meta = list(
                    outputs = shift_outputs(x),
                    export_dir = state__nonempty_chr1(
                        x@meta$run$output_dir[[1L]],
                        default = NULL
                    )
                )
            )
        }
        return(shift_inspect__data_impl(
            stage,
            n = n,
            variables = variables,
            case_id = case_id,
            columns = columns,
            refresh = FALSE
        ))
    }
    if (
        !S7::S7_inherits(x, ShiftClimate) &&
            !S7::S7_inherits(x, ShiftMorphed) &&
            !S7::S7_inherits(x, ShiftOutputs)
    ) {
        cli::cli_abort(
            "{.fn shift_data} reads data from {.cls ShiftClimate}, {.cls ShiftMorphed}, or {.cls ShiftOutputs} stages."
        )
    }
    if (identical(n, 0L)) {
        return(data.table::data.table())
    }

    ids <- shift_inspect__ids(x)
    shift_run_store__with_store(x, function(store) {
        if (S7::S7_inherits(x, ShiftClimate)) {
            if (identical(x@meta$storage, "subset_blocks")) {
                dt <- subset_adapter__read_table(
                    store = store,
                    sites = sites,
                    variables = variables,
                    experiments = experiments,
                    source_keys = ids$source_keys,
                    spatial = spatial,
                    case_id = case_id,
                    n = n
                )
                if (nrow(dt) && !is.null(columns)) {
                    keep <- intersect(columns, names(dt))
                    dt <- dt[, keep, with = FALSE]
                }
                return(dt[])
            }
            if (!is.null(case_id)) {
                cli::cli_abort(
                    "`case_id` is only supported for morphed and EPW output stages."
                )
            }
            if (!length(ids$plan_id)) {
                return(data.table::data.table())
            }
            results <- shift_inspect__extraction_result_rows(store, ids$plan_id)
            if (!is.null(variables)) {
                results <- results[results[["variable_id"]] %in% variables]
            }
            if (!is.null(experiments) && "experiment_id" %in% names(results)) {
                results <- results[results[["experiment_id"]] %in% experiments]
            }
            if (!is.null(sites) && "site_id" %in% names(results)) {
                sf <- subset_adapter__normalize_site_filter(sites)
                results <- results[results[["site_id"]] %in% sf$site_id]
            }
            if (!nrow(results)) {
                return(data.table::data.table())
            }
            # Multi-year plans share one Parquet file across annual summary rows.
            results <- unique(results, by = "output_path")

            # Keep Parquet projection in DuckDB across bounded multi-file batches
            # while preserving record ordering and the cross-file row allowance.
            return(shift_inspect__read_artifact_rows(
                store,
                results,
                n = n,
                columns = columns,
                path_column = "output_path",
                missing = c(
                    "Extracted Parquet data file is missing.",
                    "x" = "{.path {path}}",
                    "i" = "Run {.fn shift_extract} again or inspect `shift_inspect(..., \"coverage\")`."
                ),
                stage = "extracted"
            ))
        }

        if (!is.null(variables)) {
            cli::cli_abort(
                "`variables` is only supported for extracted climate stages."
            )
        }

        if (S7::S7_inherits(x, ShiftMorphed)) {
            if (!length(ids$morph_id)) {
                return(data.table::data.table())
            }
            results <- shift_inspect__morph_result_rows(
                store,
                ids$morph_id,
                case_id = case_id
            )
            if (!nrow(results)) {
                return(data.table::data.table())
            }
            return(shift_inspect__read_morph_data(
                store,
                results,
                n = n,
                columns = columns
            ))
        }

        if (S7::S7_inherits(x, ShiftOutputs)) {
            if (!length(ids$morph_id)) {
                return(data.table::data.table())
            }
            outputs <- shift_inspect__epw_output_rows(
                store,
                ids$morph_id,
                case_id = case_id
            )
            stage_oids <- shift_inspect__stage_output_ids(x)
            outputs <- shift_inspect__filter_run_outputs(
                outputs,
                run = x,
                export_dir = x@meta$export_dir,
                output_ids = stage_oids
            )
            if (is.data.frame(x@meta$outputs) && nrow(x@meta$outputs)) {
                outputs <- shift_outputs_enrich__attach_export_path(
                    outputs,
                    x@meta$outputs,
                    overwrite = TRUE
                )
            }
            outputs <- shift_outputs_enrich__strip_secondary_exports(
                outputs,
                x
            )
            if (!nrow(outputs)) {
                return(data.table::data.table())
            }
            return(shift_inspect__read_epw_output_data(
                store,
                outputs,
                n = n,
                columns = columns
            ))
        }

        data.table::data.table()
    })
}
# }}}

#' @keywords internal
#' @noRd
# shift_diagnostics {{{
shift_diagnostics <- function(x, severity = NULL, refresh = TRUE) {
    shift_stage__assert_stage(x)
    checkmate::assert_flag(refresh)
    checkmate::assert_character(
        severity,
        any.missing = FALSE,
        min.len = 1L,
        unique = TRUE,
        null.ok = TRUE
    )
    if (S7::S7_inherits(x, ShiftBatch)) {
        return(shift_batch__diagnostics(
            x@meta$children,
            x@meta$manifest,
            severity = severity,
            refresh = refresh,
            shared_failure = x@meta[["shared_failure"]]
        ))
    }
    x <- shift_inspect__refresh_if_needed(x, refresh)
    out <- shift_stage__diagnostics_normalize(x@diagnostics)
    if (!is.null(severity)) {
        out <- out[out$severity %in% severity]
    }
    out[]
}
# }}}

# shift_inspect__store {{{
shift_inspect__store <- function(x, create = FALSE) {
    shift_run_store__open(x, create = create)
}
# }}}

# shift_inspect__target {{{
shift_inspect__target <- function(x) {
    if (S7::S7_inherits(x, ShiftSite)) {
        return(x)
    }
    shift_stage__assert_stage(x)
    if (S7::S7_inherits(x, ShiftBatch)) {
        return(shift_inspect__target(x@meta$children[[1L]]))
    }
    meta <- x@meta
    if (S7::S7_inherits(meta$site, ShiftSite)) {
        return(meta$site)
    }
    for (name in c("download", "files", "climate", "morphed")) {
        value <- meta[[name]]
        if (S7::S7_inherits(value, ShiftStage)) {
            target <- tryCatch(
                shift_inspect__target(value),
                error = function(e) NULL
            )
            if (!is.null(target)) {
                return(target)
            }
        }
    }
    cli::cli_abort("No shift site target was found for this stage.")
}
# }}}

# Return an empty typed schema for subset_blocks ShiftClimate coverage inspection,
# matching opendap__coverage_status() column names and types plus DRS metadata.
# shift_inspect__empty_subset_coverage {{{
shift_inspect__empty_subset_coverage <- function() {
    data.table::data.table(
        request_id = character(),
        case_id = character(),
        source_key = character(),
        site_id = character(),
        lon = numeric(),
        lat = numeric(),
        time_start = character(),
        time_stop = character(),
        source_id = character(),
        experiment_id = character(),
        variant_label = character(),
        grid_label = character(),
        table_id = character(),
        frequency = character(),
        variable_id = character(),
        demand_id = character(),
        complete = logical(),
        axis_known = logical(),
        expected_native_values = numeric(),
        available_native_values = numeric(),
        corner_count = integer(),
        status = character(),
        acquisition_method = character(),
        gap_kind = character(),
        retryable = logical(),
        retry_after = numeric(),
        job_status = character(),
        error = character()
    )
}
# }}}

# Read persisted subset_blocks acquisition coverage and DRS metadata for a
# ShiftClimate stage via a read-only DuckDB connection, returning explicit
# status, acquisition_method, and retry diagnostics per source without mutating
# or hiding store errors.
# shift_inspect__subset_coverage {{{
shift_inspect__subset_coverage <- function(stage) {
    store_path <- stage@store_path
    if (
        is.null(store_path) ||
            length(store_path) != 1L ||
            is.na(store_path) ||
            !nzchar(store_path)
    ) {
        cli::cli_abort("This shift stage is not associated with an EsgStore.")
    }
    manifest_path <- file.path(path.expand(store_path), "manifest.duckdb")
    if (!file.exists(manifest_path)) {
        cli::cli_abort(
            "Acquisition manifest not found at {.path {manifest_path}}."
        )
    }
    conn <- subset_adapter__connect_read_only(manifest_path)
    on.exit(ddb_disconnect(conn), add = TRUE)

    empty_dt <- shift_inspect__empty_subset_coverage()
    if (!"subset_links" %in% ddb_list_tables(conn)) {
        return(empty_dt)
    }

    sk <- collapse::funique(
        collapse::na_rm(as.character(stage@ids$source_keys)),
        sort = FALSE
    )
    req_ids <- collapse::funique(
        collapse::na_rm(as.character(stage@ids$request_id)),
        sort = FALSE
    )
    cov_parts <- list()
    if (length(sk)) {
        cov_m <- opendap__coverage_status(conn, source_key = sk)
        if (length(req_ids) && nrow(cov_m)) {
            cov_m <- cov_m[cov_m$request_id %in% req_ids]
        }
        if (nrow(cov_m)) {
            cov_parts[[length(cov_parts) + 1L]] <- cov_m
        }
    }
    if (length(req_ids)) {
        unm_links <- data.table::as.data.table(ddb_query(
            conn,
            sprintf(
                "SELECT * FROM subset_links WHERE source_key IS NULL AND request_id IN (%s)",
                paste(ddb_literal(conn, req_ids), collapse = ",")
            )
        ))
        if (nrow(unm_links)) {
            empty_dem <- subset_store__read_source_rows(
                conn,
                "subset_demands",
                character()
            )
            empty_mem <- subset_store__read_source_rows(
                conn,
                "subset_neighborhoods",
                character()
            )
            empty_blk <- subset_store__read_source_rows(
                conn,
                "subset_blocks",
                character()
            )
            unm_cov <- opendap__coverage(
                unm_links,
                empty_dem,
                empty_mem,
                empty_blk
            )
            n_u <- nrow(unm_links)
            cov_u <- dataset__set_cols(
                data.table::copy(unm_links),
                c(
                    as.list(unm_cov),
                    list(
                        status = rep("unmatched", n_u),
                        acquisition_method = rep(NA_character_, n_u),
                        gap_kind = rep("unmatched", n_u),
                        retryable = rep(FALSE, n_u),
                        retry_after = rep(NA_real_, n_u),
                        job_status = rep(NA_character_, n_u),
                        error = rep(NA_character_, n_u)
                    )
                )
            )
            cov_parts[[length(cov_parts) + 1L]] <- cov_u
        }
    } else if (!length(sk)) {
        cov_all <- opendap__coverage_status(conn, source_key = NULL)
        if (nrow(cov_all)) {
            cov_parts[[length(cov_parts) + 1L]] <- cov_all
        }
    }

    cov <- if (length(cov_parts)) {
        data.table::rbindlist(cov_parts, use.names = TRUE, fill = TRUE)
    } else {
        opendap__coverage_status(conn, source_key = character())
    }
    drs_cols <- c(
        "source_id",
        "experiment_id",
        "variant_label",
        "grid_label",
        "table_id",
        "frequency",
        "variable_id"
    )
    n_cov <- nrow(cov)
    drs_vals <- stats::setNames(
        lapply(drs_cols, function(...) rep(NA_character_, n_cov)),
        drs_cols
    )
    if (n_cov) {
        cov_keys <- collapse::funique(
            collapse::na_rm(cov$source_key),
            sort = FALSE
        )
        if (length(cov_keys)) {
            sources <- subset_store__read_sources(conn, cov_keys)
            if (nrow(sources)) {
                pos <- collapse::fmatch(
                    cov$source_key,
                    sources$source_key
                )
                hit <- collapse::whichNA(pos, invert = TRUE)
                if (length(hit)) {
                    for (col in drs_cols) {
                        if (col %in% names(sources)) {
                            drs_vals[[col]][hit] <- as.character(
                                sources[[col]][pos[hit]]
                            )
                        }
                    }
                }
            }
        }
    }
    dataset__set_cols(cov, drs_vals)
    col_order <- c(
        intersect(names(empty_dt), names(cov)),
        setdiff(names(cov), names(empty_dt))
    )
    cov[, col_order, with = FALSE][]
}
# }}}

# Resolve a persisted subset_blocks extract step from a ShiftRun without
# constructing downstream results or reading non-extract stages.
# shift_inspect__run_subset_climate {{{
shift_inspect__run_subset_climate <- function(run) {
    steps <- data.table::as.data.table(run@meta$steps)
    if (!nrow(steps) && !is.null(run@store_path) && nzchar(run@store_path)) {
        manifest_path <- file.path(
            path.expand(run@store_path),
            "manifest.duckdb"
        )
        if (file.exists(manifest_path)) {
            conn <- tryCatch(
                ddb_connect(manifest_path, read_only = TRUE),
                error = function(e) NULL
            )
            if (!is.null(conn)) {
                on.exit(ddb_disconnect(conn), add = TRUE)
                if ("shift_run_step" %in% ddb_list_tables(conn)) {
                    steps <- data.table::as.data.table(ddb_query(
                        conn,
                        sprintf(
                            "SELECT * FROM shift_run_step WHERE run_id = %s",
                            ddb_literal(conn, run@ids$run_id)
                        )
                    ))
                }
            }
        }
    }
    if (
        !nrow(steps) ||
            !all(
                c("task", "status", "ordinal", "output_stage_json") %in%
                    names(steps)
            )
    ) {
        return(NULL)
    }
    steps <- steps[
        steps$task == "extract" &
            steps$status %in% c("completed", "partial") &
            !is.na(steps$output_stage_json) &
            nzchar(steps$output_stage_json)
    ]
    if (!nrow(steps)) {
        return(NULL)
    }
    step <- steps[which.max(steps$ordinal)]
    ref <- shift_run_store__decode_json(
        step$output_stage_json[[1L]],
        default = NULL
    )
    if (
        !is.list(ref) ||
            !identical(ref$stage, "climate") ||
            !is.list(ref$meta) ||
            !identical(ref$meta$storage, "subset_blocks")
    ) {
        return(NULL)
    }
    shift_persist__stage_from_ref(ref)
}
# }}}

#' @keywords internal
#' @noRd
# shift_coverage {{{
shift_coverage <- function(x, refresh = TRUE) {
    shift_inspect__batch_or_stage(
        x,
        function(stage) {
            if (S7::S7_inherits(stage, ShiftClimate)) {
                if (identical(stage@meta$storage, "subset_blocks")) {
                    return(shift_inspect__subset_coverage(stage))
                }
                return(data.table::as.data.table(shift_stage__coalesce(
                    stage@meta$coverage,
                    data.table::data.table()
                )))
            }
            ids <- shift_inspect__ids(stage)
            if (is.null(ids$plan_id) || !length(ids$plan_id)) {
                if (S7::S7_inherits(stage, ShiftRun)) {
                    climate_stage <- shift_inspect__run_subset_climate(stage)
                    if (!is.null(climate_stage)) {
                        return(shift_inspect__subset_coverage(climate_stage))
                    }
                }
                return(data.table::data.table())
            }
            shift_run_store__with_store(stage, function(store) {
                store$coverage(plan_id = ids$plan_id)
            })
        },
        refresh = refresh
    )
}
# }}}

#' @param aggregated Logical; when `TRUE` and `x` is a `ShiftBatch` run with
#'   `shift_epw_future(..., aggregate = ...)`, return the aggregated EPW
#'   manifest produced by [shift_epw_aggregate()] (including `product_id`,
#'   `sha256`, `file_size`, `package_version`, and write-time QA columns)
#'   instead of individual annual outputs.
#' @rdname shift_api
#' @export
# shift_outputs {{{
shift_outputs <- function(x, store = NULL, refresh = TRUE, aggregated = FALSE) {
    checkmate::assert_flag(aggregated)
    out <- shift_inspect__outputs_impl(
        x = x,
        store = store,
        refresh = refresh,
        aggregated = aggregated
    )
    shift_table__new(
        out,
        view = if (isTRUE(aggregated)) "outputs_aggregated" else "outputs"
    )
}
# }}}

# Internal unboxed worker for shift_outputs() so batch/stage recursion works on
# plain data.tables before wrapping at the public boundary.
# shift_inspect__outputs_impl {{{
shift_inspect__outputs_impl <- function(
    x,
    store = NULL,
    refresh = TRUE,
    aggregated = FALSE
) {
    resolved_from_id <- is.character(x)
    x <- shift_inspect__resolve_target(x, store = store)
    if (isTRUE(aggregated)) {
        if (S7::S7_inherits(x, ShiftBatch)) {
            agg <- x@meta$aggregated
            if (is.data.frame(agg)) {
                return(shift_outputs_enrich__normalize_aggregated(agg))
            }
        }
        return(shift_outputs_enrich__normalize_aggregated(
            data.table::data.table()
        ))
    }
    shift_inspect__batch_or_stage(
        x,
        function(stage) {
            if (S7::S7_inherits(stage, ShiftRun)) {
                if (
                    !identical(
                        as.character(stage@meta$run$task[[1L]]),
                        "future_epw"
                    )
                ) {
                    result <- tryCatch(
                        shift_inspect__result(stage),
                        error = function(e) NULL
                    )
                    if (!S7::S7_inherits(result, ShiftOutputs)) {
                        return(shift_outputs_enrich__empty_epw_outputs())
                    }
                    return(shift_outputs_enrich__outputs_for_stage(
                        result,
                        run = stage
                    ))
                }
                morph_id <- stage@ids$morph_id
                if (is.na(morph_id) || !nzchar(morph_id)) {
                    return(shift_outputs_enrich__empty_epw_outputs())
                }
                cases <- shift_cases(stage, refresh = FALSE)
                in_mem_outputs <- if (
                    S7::S7_inherits(stage@meta$output_stage, ShiftOutputs) &&
                        is.data.frame(stage@meta$output_stage@meta$outputs)
                ) {
                    stage@meta$output_stage@meta$outputs
                } else {
                    NULL
                }
                return(shift_run_store__with_store(
                    stage,
                    function(run_store) {
                        raw <- shift_inspect__epw_output_rows(
                            run_store,
                            morph_id
                        )
                        raw <- shift_inspect__filter_run_outputs(
                            raw,
                            run = stage,
                            cases = cases
                        )
                        shift_outputs_enrich__attach_export_path(
                            raw,
                            in_mem_outputs,
                            overwrite = FALSE
                        )
                        shift_outputs_enrich__epw_outputs(
                            store = run_store,
                            outputs = raw,
                            run = stage,
                            cases = cases,
                            stage = stage
                        )
                    },
                    allow_error = TRUE,
                    default = shift_outputs_enrich__epw_outputs(
                        store = NULL,
                        outputs = data.table::as.data.table(
                            shift_stage__coalesce(
                                in_mem_outputs,
                                shift_stage__coalesce(
                                    stage@meta$outputs,
                                    data.table::data.table()
                                )
                            )
                        ),
                        run = stage,
                        cases = cases,
                        stage = stage
                    )
                ))
            }
            if (S7::S7_inherits(stage, ShiftOutputs)) {
                return(shift_outputs_enrich__outputs_for_stage(stage))
            }
            ids <- shift_inspect__ids(stage)
            if (is.null(ids$morph_id)) {
                return(shift_outputs_enrich__empty_epw_outputs())
            }
            shift_run_store__with_store(stage, function(store) {
                raw <- shift_inspect__epw_output_rows(store, ids$morph_id)
                shift_outputs_enrich__epw_outputs(
                    store = store,
                    outputs = raw,
                    stage = stage
                )
            })
        },
        refresh = if (resolved_from_id) FALSE else refresh
    )
}
# }}}

#' @rdname shift_api
#' @export
# shift_status {{{
shift_status <- function(x, store = NULL, refresh = TRUE) {
    resolved_from_id <- is.character(x)
    x <- shift_inspect__resolve_target(x, store = store)
    shift_stage__assert_stage(x)
    checkmate::assert_flag(refresh)
    effective_refresh <- if (resolved_from_id) FALSE else refresh

    if (S7::S7_inherits(x, ShiftBatch)) {
        return(shift_batch__status(x, refresh = effective_refresh))
    }

    if (S7::S7_inherits(x, ShiftRun)) {
        x <- shift_inspect__refresh_if_needed(x, effective_refresh)
        return(as.character(x@meta$run$status[[1L]]))
    }

    if (shift_stage__has_errors(x@diagnostics)) {
        return("blocked")
    }
    if (S7::S7_inherits(x, ShiftRequest)) {
        return("new")
    }
    if (S7::S7_inherits(x, ShiftPlan)) {
        return("planned")
    }

    ids <- shift_inspect__ids(x)
    shift_run_store__with_store(
        x,
        function(store) {
            if (S7::S7_inherits(x, ShiftDatasets)) {
                path <- store_abs_path(x@meta$result_path, root = store$path)
                count <- as.integer(shift_stage__coalesce(
                    x@meta$dataset_count,
                    0L
                ))
                return(
                    if (file.exists(path) && count > 0L) {
                        "collected"
                    } else {
                        "partial"
                    }
                )
            }

            if (S7::S7_inherits(x, ShiftFiles)) {
                files <- shift_inspect__file_catalog(store, ids$query_id)
                return(if (nrow(files)) "collected" else "partial")
            }

            if (S7::S7_inherits(x, ShiftDownload)) {
                files <- shift_inspect__file_catalog(store, ids$query_id)
                if (!nrow(files)) {
                    return("partial")
                }
                if ("local_path" %in% names(files)) {
                    has_path <- !is.na(files$local_path) &
                        nzchar(files$local_path)
                    if (
                        any(has_path) &&
                            all(file.exists(file.path(
                                store$path,
                                files$local_path[has_path]
                            )))
                    ) {
                        return("downloaded")
                    }
                }
                tasks <- shift_inspect__download_tasks(store, ids$session_id)
                if (
                    nrow(tasks) &&
                        any(tasks$status %in% STATE_DOWNLOAD_RETRYABLE_STATUSES)
                ) {
                    return("failed")
                }
                return("partial")
            }

            if (S7::S7_inherits(x, ShiftClimate)) {
                if (identical(x@meta$storage, "subset_blocks")) {
                    conn <- store__conn(store)
                    if ("subset_jobs" %in% ddb_list_tables(conn)) {
                        sk <- ids$source_keys
                        jobs <- if (length(sk)) {
                            subset_store__read_source_rows(
                                conn,
                                "subset_jobs",
                                sk
                            )
                        } else {
                            data.table::as.data.table(ddb_query(
                                conn,
                                "SELECT * FROM subset_jobs"
                            ))
                        }
                        if (nrow(jobs) && "status" %in% names(jobs)) {
                            if (all(jobs$status %in% "done")) {
                                unmatched <- x@meta$unmatched_requests
                                if (
                                    is.null(unmatched) ||
                                        !is.data.frame(unmatched) ||
                                        !nrow(unmatched)
                                ) {
                                    return("extracted")
                                }
                                return("partial")
                            }
                            if (all(jobs$status %in% "failed")) {
                                return("failed")
                            }
                            return("partial")
                        }
                    }
                    if (isTRUE(x@meta$complete)) {
                        return("extracted")
                    }
                    jobs <- x@meta$jobs
                    if (
                        is.data.frame(jobs) &&
                            nrow(jobs) &&
                            "status" %in% names(jobs) &&
                            all(jobs$status %in% "failed")
                    ) {
                        return("failed")
                    }
                    return("partial")
                }
                if (isFALSE(x@meta$complete)) {
                    has_persisted <- length(ids$plan_id) > 0L
                    acq_n <- as.integer(state__coalesce(
                        x@meta$acquired_series,
                        0L
                    ))
                    reuse_n <- as.integer(state__coalesce(
                        x@meta$reused_series,
                        0L
                    ))
                    if (
                        !has_persisted &&
                            is.list(x@meta$reanalysis_store) &&
                            identical(acq_n + reuse_n, 0L)
                    ) {
                        acq_n <- as.integer(state__coalesce(
                            x@meta$reanalysis_store$acquired_series,
                            0L
                        ))
                        reuse_n <- as.integer(state__coalesce(
                            x@meta$reanalysis_store$reused_series,
                            0L
                        ))
                    }
                    if (has_persisted || (acq_n + reuse_n) > 0L) {
                        return("partial")
                    }
                    return("failed")
                }
                coverage <- tryCatch(
                    store$coverage(plan_id = ids$plan_id),
                    error = function(e) data.table::data.table()
                )
                if (!nrow(coverage)) {
                    return("partial")
                }
                if (any(coverage$status %in% "failed")) {
                    return("failed")
                }
                if (all(coverage$complete %in% TRUE)) {
                    return("extracted")
                }
                return("partial")
            }

            if (S7::S7_inherits(x, ShiftMorphed)) {
                plans <- shift_inspect__morph_plan(store, ids$morph_id)
                if (!nrow(plans)) {
                    return("partial")
                }
                status <- unique(plans$status)
                if (any(status %in% "failed")) {
                    return("failed")
                }
                if (any(status %in% "blocked")) {
                    return("blocked")
                }
                if (all(status %in% c("result_done", "epw_written"))) {
                    return("morphed")
                }
                return("partial")
            }

            if (S7::S7_inherits(x, ShiftOutputs)) {
                outputs <- shift_outputs(x)
                path_col <- intersect(
                    c("path", "output_path", "relative_path"),
                    names(outputs)
                )
                if (
                    length(path_col) &&
                        shift_inspect__relative_paths_exist(
                            store,
                            outputs[[path_col[[1L]]]]
                        )
                ) {
                    return("written")
                }
                if (
                    "status" %in%
                        names(outputs) &&
                        any(outputs$status %in% "failed")
                ) {
                    return("failed")
                }
                return(if (nrow(outputs)) "written" else "partial")
            }

            "partial"
        },
        allow_error = TRUE,
        default = "partial"
    )
}
# }}}

# S7::method(summary, ShiftStage) {{{
S7::method(summary, ShiftStage) <- function(object, ...) {
    data.table::data.table(
        class = class(object)[[1L]],
        stage = object@stage,
        status = tryCatch(shift_status(object), error = function(e) "unknown"),
        diagnostic_count = nrow(shift_diagnostics(object))
    )
}
# }}}

# Convert a ShiftSite specification into a single-row inspection table.
# shift_inspect__site_as_data_table {{{
shift_inspect__site_as_data_table <- function(x, ...) {
    data.table::data.table(
        id = x@id,
        lon = x@lon,
        lat = x@lat,
        label = shift_stage__coalesce(x@label, NA_character_),
        has_epw = !is.null(x@epw)
    )
}
# }}}

# Convert a ShiftSites collection into a tabular summary of all sites.
# shift_inspect__sites_as_data_table {{{
shift_inspect__sites_as_data_table <- function(x, ...) {
    sites <- x@sites
    n <- length(sites)
    id <- character(n)
    label <- rep(NA_character_, n)
    lon <- rep(NA_real_, n)
    lat <- rep(NA_real_, n)
    timezone <- rep(NA_real_, n)
    elevation <- rep(NA_real_, n)
    state <- rep(NA_character_, n)
    country <- rep(NA_character_, n)
    epw <- rep(NA_character_, n)

    for (i in seq_len(n)) {
        site <- sites[[i]]
        meta <- site@metadata
        id[[i]] <- site@id
        if (!is.null(site@label) && nzchar(site@label)) {
            label[[i]] <- site@label
        }
        lon[[i]] <- as.numeric(site@lon)
        lat[[i]] <- as.numeric(site@lat)
        tz_val <- meta$timezone
        if (
            is.numeric(tz_val) &&
                length(tz_val) == 1L &&
                is.finite(tz_val)
        ) {
            timezone[[i]] <- as.numeric(tz_val)
        }
        elev_val <- meta$elevation
        if (
            is.numeric(elev_val) &&
                length(elev_val) == 1L &&
                is.finite(elev_val)
        ) {
            elevation[[i]] <- as.numeric(elev_val)
        }
        state_val <- meta$state
        if (
            is.character(state_val) &&
                length(state_val) == 1L &&
                !is.na(state_val) &&
                nzchar(state_val)
        ) {
            state[[i]] <- state_val
        }
        country_val <- meta$country
        if (
            is.character(country_val) &&
                length(country_val) == 1L &&
                !is.na(country_val) &&
                nzchar(country_val)
        ) {
            country[[i]] <- country_val
        }
        if (!is.null(site@epw)) {
            epw_val <- if (is.character(site@epw) && length(site@epw) == 1L) {
                site@epw
            } else if (shift_spec__is_epw_object(site@epw)) {
                tryCatch(
                    epw_file_coerce(site@epw)$path(),
                    error = function(e) NA_character_
                )
            } else {
                NA_character_
            }
            if (
                is.character(epw_val) &&
                    length(epw_val) == 1L &&
                    !is.na(epw_val)
            ) {
                epw[[i]] <- epw_val
            }
        }
    }

    data.table::data.table(
        id = id,
        label = label,
        lon = lon,
        lat = lat,
        timezone = timezone,
        elevation = elevation,
        state = state,
        country = country,
        epw = epw
    )
}
# }}}

# shift_inspect__stage_as_data_table {{{
shift_inspect__stage_as_data_table <- function(x, ...) {
    if (S7::S7_inherits(x, ShiftRequest)) {
        filters <- x@meta$filters
        return(data.table::data.table(
            provider = x@meta$provider,
            project = shift_stage__coalesce(x@meta$project, NA_character_),
            source = paste(
                shift_stage__coalesce(x@meta$source, character()),
                collapse = ","
            ),
            experiment = paste(
                shift_stage__coalesce(x@meta$experiment, character()),
                collapse = ","
            ),
            variant = paste(
                shift_stage__coalesce(x@meta$variant, character()),
                collapse = ","
            ),
            variables = paste(
                shift_stage__coalesce(x@meta$variables, character()),
                collapse = ","
            ),
            frequency = paste(
                shift_stage__coalesce(x@meta$frequency, character()),
                collapse = ","
            ),
            filter_count = length(filters)
        ))
    }

    if (S7::S7_inherits(x, ShiftPlan)) {
        cases <- shift_cases(x, refresh = FALSE)
        if (nrow(cases)) {
            return(shift_table__unwrap(cases))
        }
        return(shift_table__unwrap(shift_summary(x, refresh = FALSE)))
    }

    if (S7::S7_inherits(x, ShiftBatch) || S7::S7_inherits(x, ShiftRun)) {
        outputs <- shift_outputs(x, refresh = FALSE)
        if (nrow(outputs)) {
            return(shift_table__unwrap(outputs))
        }
        cases <- shift_cases(x, refresh = FALSE)
        if (nrow(cases)) {
            return(shift_table__unwrap(cases))
        }
        return(tryCatch(
            shift_table__unwrap(shift_summary(x, refresh = FALSE)),
            error = function(e) summary(x)
        ))
    }

    if (S7::S7_inherits(x, ShiftOutputs)) {
        return(shift_table__unwrap(shift_outputs(x, refresh = FALSE)))
    }

    ids <- shift_inspect__ids(x)
    shift_run_store__with_store(
        x,
        function(store) {
            if (S7::S7_inherits(x, ShiftFiles)) {
                return(shift_inspect__file_catalog(store, ids$query_id))
            }
            if (S7::S7_inherits(x, ShiftDownload)) {
                return(shift_inspect__download_tasks(store, ids$session_id))
            }
            if (S7::S7_inherits(x, ShiftClimate)) {
                return(store$coverage(plan_id = ids$plan_id))
            }
            if (S7::S7_inherits(x, ShiftMorphed)) {
                return(shift_inspect__morph_plan(store, ids$morph_id))
            }
            data.table::data.table()
        },
        allow_error = TRUE,
        default = data.table::data.table()
    )
}
# }}}

# Derive terminal facts from persisted cases and output manifests. A method's
# multi-year files never inflate the number of completed scientific cases.
# shift_inspect__completion {{{
shift_inspect__completion <- function(cases, outputs, diagnostics) {
    warnings <- diagnostics[diagnostics$severity == "warning"]
    roles <- if (nrow(outputs) && "provenance_json" %in% names(outputs)) {
        shift_run_store__decode_json(
            outputs$provenance_json,
            default = list()
        )$weather_field_roles
    } else {
        NULL
    }
    list(
        result_summary = sprintf(
            "%d/%d cases completed \u00b7 %d EPW files \u00b7 %d warnings",
            sum(cases$status == "completed"),
            nrow(cases),
            nrow(outputs),
            nrow(warnings)
        ),
        warning_messages = unique(warnings$message),
        field_summary = if (is.null(roles)) {
            NULL
        } else {
            sprintf(
                "%d transformed \u00b7 %d derived \u00b7 %d physically closed \u00b7 %d inherited",
                length(roles$transformed_fields),
                length(roles$derived_fields),
                length(roles$physically_closed_fields),
                length(roles$inherited_fields)
            )
        }
    )
}
# }}}

# vim: fdm=marker :
