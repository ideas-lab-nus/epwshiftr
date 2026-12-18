#' @include shift-stage.R
NULL

# Persist shift workflow runs, cases, events, jobs, steps, live sidecar
# snapshots, and lock-fallback reconciliation. All reads and writes to the five
# shift_run* DuckDB tables and logs/shift/*.live.json / *.cancel.json sidecars
# live here so shift-job.R, shift-inspect.R, shift-run.R, and shift-execution.R
# are strictly one-way callers.

# Store opening, lock detection, and JSON helpers {{{

# Open an EsgStore from an existing store handle, store path, or ShiftStage.
# shift_run_store__open {{{
shift_run_store__open <- function(x, create = FALSE) {
    checkmate::assert_flag(create)
    if (inherits(x, "EsgStore")) {
        return(x)
    }
    if (is.character(x) && length(x) == 1L) {
        return(EsgStore$new(x, create = create))
    }
    shift_stage__assert_stage(x)
    path <- x@store_path
    if (is.null(path) || !nzchar(path)) {
        cli::cli_abort("This shift stage is not associated with an EsgStore.")
    }
    EsgStore$new(path, create = create)
}
# }}}

# Execute a callback against an open EsgStore, closing newly opened handles on
# exit while leaving caller-supplied EsgStore instances open.
# shift_run_store__with_store {{{
shift_run_store__with_store <- function(
    x,
    fn,
    create = FALSE,
    allow_error = FALSE,
    default = NULL,
    opener = shift_run_store__open
) {
    store <- if (isTRUE(allow_error)) {
        tryCatch(
            opener(x, create = create),
            error = function(e) NULL
        )
    } else {
        opener(x, create = create)
    }
    if (is.null(store)) {
        return(default)
    }
    if (!inherits(x, "EsgStore")) {
        on.exit(try(store$close(), silent = TRUE), add = TRUE)
    }
    fn(store)
}
# }}}

# Sidecar fallback is only valid for DuckDB's expected cross-process lock
# conflict; schema, corruption, and path errors must remain visible.
# shift_run_store__manifest_locked {{{
shift_run_store__manifest_locked <- function(error) {
    inherits(error, "error") &&
        grepl(
            # Windows reports sharing violations while opening the file, before
            # reaching the POSIX lock path. Some DuckDB builds omit the owner
            # diagnostic, so also recognize Windows' explicit sharing error.
            # Generic file-open, permission and corruption errors stay visible.
            paste0(
                "Could not set lock|Conflicting lock|",
                "Cannot open file[\\s\\S]*(?:File is already open in|",
                "The process cannot access the file because it is being used by another process\\.)"
            ),
            conditionMessage(error),
            ignore.case = TRUE,
            perl = TRUE
        )
}
# }}}

# Resolve a store path, open it when available, and fall back to live sidecar
# readers strictly on DuckDB cross-process lock errors.
# shift_run_store__with_store_or_locked {{{
shift_run_store__with_store_or_locked <- function(
    store,
    fn,
    on_locked,
    check_live = NULL
) {
    store_value <- shift_stage__coalesce(store, esg_store_dir(init = FALSE))
    store_path <- if (inherits(store_value, "EsgStore")) {
        store_value$path
    } else {
        normalizePath(path.expand(store_value), winslash = "/", mustWork = TRUE)
    }
    if (!is.null(check_live) && !inherits(store_value, "EsgStore")) {
        live <- check_live(store_path)
        if (!is.null(live)) {
            return(live)
        }
    }
    opened <- tryCatch(
        shift_run_store__open(store_value, create = FALSE),
        error = function(e) e
    )
    if (inherits(opened, "error")) {
        if (!shift_run_store__manifest_locked(opened)) {
            stop(opened)
        }
        fallback <- on_locked(store_path, opened)
        if (!is.null(fallback)) {
            return(fallback)
        }
        stop(opened)
    }
    if (!inherits(store_value, "EsgStore")) {
        on.exit(try(opened$close(), silent = TRUE), add = TRUE)
    }
    fn(opened, store_path)
}
# }}}

# Retry a DuckDB open callback with bounded waits only when an OS cross-process
# manifest lock error is observed; all other errors propagate immediately.
# shift_run_store__retry_locked {{{
shift_run_store__retry_locked <- function(
    fn,
    timeout = 60,
    interval = 0.1,
    now_fn = Sys.time,
    sleep_fn = Sys.sleep
) {
    checkmate::assert_function(fn)
    checkmate::assert_number(timeout, lower = 0, finite = TRUE)
    checkmate::assert_number(interval, lower = 0.01, finite = TRUE)
    checkmate::assert_function(now_fn)
    checkmate::assert_function(sleep_fn)
    started <- now_fn()
    repeat {
        opened <- tryCatch(fn(), error = identity)
        if (!inherits(opened, "error")) {
            return(opened)
        }
        elapsed <- as.numeric(difftime(now_fn(), started, units = "secs"))
        if (!shift_run_store__manifest_locked(opened) || elapsed >= timeout) {
            stop(opened)
        }
        sleep_fn(interval)
    }
}
# }}}

# Open the worker manifest with bounded retries because an immediate status or
# cancel call may briefly own DuckDB between process launch and worker startup.
# shift_run_store__open_with_retry {{{
shift_run_store__open_with_retry <- function(
    store_path,
    create = FALSE,
    timeout = 60,
    interval = 0.1
) {
    checkmate::assert_flag(create)
    shift_run_store__retry_locked(
        function() shift_run_store__open(store_path, create = create),
        timeout = timeout,
        interval = interval
    )
}
# }}}

# Decode one persisted JSON string or sidecar path with consistent empty/error
# handling across durable manifest rows and live snapshots.
# shift_run_store__decode_json {{{
shift_run_store__decode_json <- function(
    x,
    default = list(),
    simplify = TRUE,
    simplify_df = simplify,
    strict = FALSE
) {
    if (
        is.null(x) ||
            !length(x) ||
            is.na(x[[1L]]) ||
            !nzchar(as.character(x[[1L]]))
    ) {
        return(default)
    }
    parse <- function() {
        jsonlite::fromJSON(
            as.character(x[[1L]]),
            simplifyVector = simplify,
            simplifyDataFrame = simplify_df
        )
    }
    if (isTRUE(strict)) {
        return(parse())
    }
    tryCatch(parse(), error = function(e) default)
}
# }}}

# Read only the requested identity rows from an open store; lifecycle errors
# surface directly from store__conn() rather than becoming empty results.
# shift_run_store__rows {{{
shift_run_store__rows <- function(store, table, key, ids) {
    store_catalog__read_in(store, table, key, ids)
}
# }}}

# Update a validated record in place, quoting identifiers and scalar values
# through DuckDB so timestamps, missing values and strings retain their types.
# shift_run_store__update_row {{{
shift_run_store__update_row <- function(store, table, key, row, fields) {
    conn <- store__conn(store)
    values <- vapply(
        fields,
        function(field) ddb_literal(conn, row[[field]]),
        character(1L)
    )
    sql <- sprintf(
        "UPDATE %s SET %s WHERE %s = %s",
        ddb_ident(conn, table),
        paste(
            paste(ddb_ident(conn, fields), values, sep = " = "),
            collapse = ", "
        ),
        ddb_ident(conn, key),
        ddb_literal(conn, row[[key]])
    )
    ddb_exec(conn, sql)
    invisible(row)
}
# }}}

# Validate and update one keyed manifest record in place, then refresh the
# sidecar snapshot when requested.
# shift_run_store__table_update {{{
shift_run_store__table_update <- function(
    store,
    table,
    key,
    id,
    label,
    updates,
    snapshot = TRUE,
    ui_state = NULL,
    urgent = FALSE
) {
    row <- shift_run_store__rows(store, table, key, id)
    if (!nrow(row)) {
        cli::cli_abort("Shift {label} {.val {id}} was not found.")
    }
    unknown <- setdiff(names(updates), names(row))
    if (length(unknown)) {
        cli::cli_abort("Unknown shift {label} field(s): {.field {unknown}}.")
    }
    for (name in names(updates)) {
        data.table::set(row, j = name, value = updates[[name]])
    }
    data.table::set(row, j = "updated_at", value = state__now_utc())
    shift_run_store__update_row(
        store,
        table,
        key,
        row,
        unique(c(names(updates), "updated_at"))
    )
    if (isTRUE(snapshot)) {
        shift_run_store__live_snapshot(
            store,
            row$run_id[[1L]],
            ui_state = ui_state,
            urgent = isTRUE(urgent) || "status" %in% names(updates)
        )
    }
    invisible(row)
}
# }}}

# }}}

# Run, case, event, job, and step persistence {{{

# Read the cached status directly from an in-memory ShiftRun handle.
# shift_run_store__run_status {{{
shift_run_store__run_status <- function(run) {
    as.character(run@meta$run$status[[1L]])
}
# }}}

# Normalize shift_run rows so manifests or live snapshots missing nullable
# metadata columns retain typed defaults without mutating caller inputs or
# distorting 0-row tables.
# shift_run_store__normalize_run_rows {{{
shift_run_store__normalize_run_rows <- function(rows) {
    rows <- data.table::as.data.table(data.table::copy(rows))
    n_rows <- nrow(rows)
    defaults <- list(
        environment_json = NA_character_,
        write_lock = NA
    )
    for (name in names(defaults)) {
        if (!name %in% names(rows)) {
            data.table::set(
                rows,
                j = name,
                value = rep(defaults[[name]], n_rows)
            )
        }
    }
    rows[]
}
# }}}

# Read one shift_run row by run_id.
# shift_run_store__read_run {{{
shift_run_store__read_run <- function(store, run_id) {
    shift_run_store__normalize_run_rows(
        shift_run_store__rows(store, "shift_run", "run_id", run_id)
    )
}
# }}}

# Read shift_run rows matching a task and set of spec hashes, newest first.
# shift_run_store__find_runs_by_spec {{{
shift_run_store__find_runs_by_spec <- function(store, task, spec_hashes) {
    runs <- store_catalog__read_in(
        store__conn(store),
        "shift_run",
        "spec_hash",
        spec_hashes
    )
    runs <- runs[runs[["task"]] == task]
    if (nrow(runs)) {
        data.table::setorderv(runs, "updated_at", order = -1L, na.last = TRUE)
    }
    runs
}
# }}}

# Read shift_run rows from DuckDB or fall back to logs/shift/*.live.json
# sidecar snapshots when another process owns DuckDB's write lock.
# shift_run_store__runs {{{
shift_run_store__runs <- function(store, run_ids = NULL) {
    shift_run_store__with_store_or_locked(
        store,
        fn = function(opened, store_path) {
            rows <- if (is.null(run_ids)) {
                store__read_table(opened, "shift_run")
            } else {
                shift_run_store__rows(opened, "shift_run", "run_id", run_ids)
            }
            rows <- shift_run_store__normalize_run_rows(rows)
            data.table::setorderv(rows, "started_at", -1L, na.last = TRUE)
            rows
        },
        on_locked = function(store_path, error) {
            live <- list.files(
                file.path(store_path, "logs", "shift"),
                pattern = "[.]live[.]json$",
                full.names = TRUE
            )
            if (!is.null(run_ids)) {
                live <- live[basename(live) %in% paste0(run_ids, ".live.json")]
            }
            rows <- lapply(live, function(path) {
                value <- shift_run_store__decode_json(path, default = NULL)
                if (is.null(value)) {
                    NULL
                } else {
                    shift_run_store__live_table(value$run)
                }
            })
            rows <- Filter(function(x) !is.null(x) && nrow(x), rows)
            if (!length(rows)) {
                return(NULL)
            }
            out <- shift_run_store__normalize_run_rows(
                data.table::rbindlist(rows, use.names = TRUE, fill = TRUE)
            )
            data.table::setorderv(out, "started_at", -1L, na.last = TRUE)
            out
        }
    )
}
# }}}

# Register a generic stage run before its first side effect. UI preferences are
# intentionally absent from the spec so changing presentation never alters
# deterministic task identity.
# shift_run_store__task_run_register {{{
shift_run_store__task_run_register <- function(
    store,
    task,
    spec = list(),
    status = c("queued", "waiting"),
    write_lock = FALSE
) {
    status <- match.arg(status)
    checkmate::assert_string(task, min.chars = 1L)
    checkmate::assert_list(spec)
    checkmate::assert_flag(write_lock)
    # Workflow specs already carry a canonical schema, including explicit NULLs.
    # Keep their serialization byte-identical for persisted run reuse.
    if (task != "future_epw") {
        spec <- utils::modifyList(
            list(version = STATE_SHIFT_JOB_SPEC_VERSION, task = task),
            spec
        )
    }
    spec_json <- shift_persist__spec_json(spec)
    spec_hash <- state__hash(spec_json)
    now <- state__now_utc()
    run_id <- paste0(
        "run_",
        substr(
            state__hash(
                spec_hash,
                now,
                stats::runif(1L)
            ),
            1L,
            24L
        )
    )
    row <- data.table::data.table(
        run_id = run_id,
        task = task,
        spec_hash = spec_hash,
        spec_json = spec_json,
        resolved_spec_json = NA_character_,
        status = status,
        current_stage = if (identical(status, "waiting")) {
            "waiting"
        } else {
            "planned"
        },
        query_id = NA_character_,
        reference_query_id = NA_character_,
        plan_ids_json = NA_character_,
        reference_plan_ids_json = NA_character_,
        morph_id = NA_character_,
        output_dir = {
            raw_out_dir <- state__nonempty_chr1(
                if (task == "future_epw") {
                    spec$stages$epw$export_dir
                } else {
                    spec$output_dir
                },
                default = NULL
            )
            if (is.null(raw_out_dir)) {
                NA_character_
            } else {
                store_normalize_path(raw_out_dir)
            }
        },
        package_version = as.character(utils::packageVersion("epwshiftr")),
        environment_json = shift_persist__spec_json(repro__environment()),
        write_lock = isTRUE(write_lock),
        started_at = now,
        updated_at = now,
        completed_at = as.POSIXct(NA, tz = "UTC"),
        last_error = NA_character_
    )
    store__append_new_rows(store, "shift_run", row, "run_id")
    shift_run_store__event_append(
        store,
        run_id,
        row$current_stage[[1L]],
        status,
        if (task == "future_epw") {
            "Workflow run registered."
        } else {
            sprintf("%s task registered.", task)
        }
    )
    run_id
}
# }}}

# Register workflow intent through the shared run writer, then save its cases
# and any shared catalog selection evidence.
# shift_run_store__run_register {{{
shift_run_store__run_register <- function(plan) {
    store <- shift_run_store__open(plan, create = TRUE)
    on.exit(try(store$close(), silent = TRUE), add = TRUE)
    run_id <- shift_run_store__task_run_register(
        store,
        "future_epw",
        shift_persist__plan_spec(plan),
        write_lock = isTRUE(plan@meta$control@write_lock)
    )
    shift_run_store__cases_write(store, run_id, plan@meta$expected_cases)
    # Shared catalog checks belong to every consuming child and survive fresh
    # worker sessions even though they are excluded from the plan hash.
    records <- plan@meta$shared_inputs$selection_records
    n_records <- length(records)
    if (n_records) {
        event_ids <- character(n_records)
        details_json <- character(n_records)
        for (i in seq_len(n_records)) {
            record <- records[[i]]
            evidence <- if (is.character(record)) {
                jsonlite::fromJSON(record, simplifyVector = FALSE)
            } else {
                record
            }
            event_ids[[i]] <- state__hash(
                run_id,
                "input_selection",
                shift_persist__spec_json(evidence)
            )
            details_json[[i]] <- shift_persist__spec_json(list(
                kind = "input_selection",
                evidence = evidence
            ))
        }
        shift_run_store__events_append(
            store,
            run_id,
            data.table::data.table(
                event_id = event_ids,
                stage = rep("resolve", n_records),
                status = rep("selection", n_records),
                message = rep("Recorded input selection evidence.", n_records),
                details_json = details_json
            ),
            snapshot = FALSE
        )
    }
    run_id
}
# }}}

# Update a run row after a state transition while leaving the original spec
# and unique run identity unchanged.
# shift_run_store__run_update {{{
shift_run_store__run_update <- function(store, run_id, ..., snapshot = TRUE) {
    shift_run_store__table_update(
        store,
        "shift_run",
        "run_id",
        run_id,
        "run",
        list(...),
        snapshot = snapshot
    )
}
# }}}

# Finish one run through a single terminal-state boundary so every completed,
# partial, failed, or cancelled row freezes its elapsed time consistently.
# shift_run_store__run_finish {{{
shift_run_store__run_finish <- function(store, run_id, status, ...) {
    checkmate::assert_choice(
        status,
        STATE_TERMINAL_STATUSES
    )
    updates <- list(...)
    if ("completed_at" %in% names(updates)) {
        cli::cli_abort(
            "`completed_at` is owned by `shift_run_store__run_finish()`."
        )
    }
    do.call(
        shift_run_store__run_update,
        c(
            list(
                store = store,
                run_id = run_id,
                status = status,
                completed_at = state__now_utc()
            ),
            updates
        )
    )
}
# }}}

# Normalize shift_run_case rows so manifests or live snapshots missing nullable
# metadata columns retain typed defaults without mutating caller inputs or
# distorting 0-row tables.
# shift_run_store__normalize_case_rows {{{
shift_run_store__normalize_case_rows <- function(rows) {
    rows <- data.table::as.data.table(data.table::copy(rows))
    if (!"exports_json" %in% names(rows)) {
        data.table::set(
            rows,
            j = "exports_json",
            value = rep(NA_character_, nrow(rows))
        )
    } else if (!is.character(rows[["exports_json"]])) {
        data.table::set(
            rows,
            j = "exports_json",
            value = as.character(rows[["exports_json"]])
        )
    }
    rows[]
}
# }}}

# Encode per-member (output_id, export_path) pairs for one shift_run_case row
# as stable JSON arrays so multi-year cases retain every annual export path.
# shift_run_store__encode_case_exports {{{
shift_run_store__encode_case_exports <- function(output_id, export_path) {
    ids <- as.character(output_id)
    paths <- as.character(export_path)
    if (!length(ids) || length(ids) != length(paths)) {
        return(NA_character_)
    }
    valid <- !is.na(ids) & nzchar(ids)
    if (!any(valid)) {
        return(NA_character_)
    }
    shift_persist__spec_json(list(
        output_id = I(ids[valid]),
        export_path = I(paths[valid])
    ))
}
# }}}

# Decode one shift_run_case.exports_json payload into a typed
# data.table(output_id, export_path), preserving positional NAs.
# shift_run_store__decode_case_exports {{{
shift_run_store__decode_case_exports <- function(exports_json) {
    empty <- data.table::data.table(
        output_id = character(),
        export_path = character()
    )
    raw <- state__nonempty_chr1(exports_json, default = NULL)
    if (is.null(raw)) {
        return(empty)
    }
    parsed <- shift_run_store__decode_json(
        raw,
        default = NULL,
        simplify = FALSE
    )
    if (
        !is.list(parsed) ||
            !all(c("output_id", "export_path") %in% names(parsed))
    ) {
        return(empty)
    }
    to_chr <- function(v) {
        if (is.null(v)) {
            character()
        } else if (is.list(v)) {
            vapply(v, state__chr1, character(1L))
        } else {
            as.character(v)
        }
    }
    ids <- to_chr(parsed[["output_id"]])
    paths <- to_chr(parsed[["export_path"]])
    if (!length(ids) || length(ids) != length(paths)) {
        return(empty)
    }
    keep <- !is.na(ids) & nzchar(ids)
    if (!any(keep)) {
        return(empty)
    }
    data.table::data.table(
        output_id = ids[keep],
        export_path = paths[keep]
    )
}
# }}}

# Read persisted case rows for one run.
# shift_run_store__cases_read {{{
shift_run_store__cases_read <- function(store, run_id) {
    shift_run_store__normalize_case_rows(
        shift_run_store__rows(store, "shift_run_case", "run_id", run_id)
    )
}
# }}}

# Persist the current case matrix as the authoritative fulfilment contract for
# this run. Each run owns independent rows even when its spec hash is reused.
# shift_run_store__cases_write {{{
shift_run_store__cases_write <- function(store, run_id, cases) {
    cases <- shift_run_store__normalize_case_rows(cases)
    rows <- data.table::data.table(
        run_case_id = vapply(
            cases$case_id,
            function(value) state__hash(run_id, value),
            character(1L)
        ),
        run_id = run_id,
        case_id = cases$case_id,
        source_id = cases$source_id,
        experiment_id = cases$experiment_id,
        variant_label = cases$variant_label,
        grid_label = cases$grid_label,
        period = cases$period,
        years_json = vapply(
            cases$years,
            function(value) shift_persist__spec_json(as.integer(value)),
            character(1L)
        ),
        required = as.logical(cases$required),
        status = cases$status,
        output_id = cases$output_id,
        export_path = cases$export_path,
        exports_json = cases$exports_json,
        missing_reason = cases$missing_reason,
        updated_at = state__now_utc()
    )
    store__delete_by_key(store, "shift_run_case", "run_id", run_id)
    store__append_new_rows(store, "shift_run_case", rows, "run_case_id")
    # The case matrix is rewritten as a whole and the run's terminal update
    # follows it, so this write may coalesce.
    shift_run_store__live_snapshot(store, run_id)
    invisible(cases)
}
# }}}

# Batch-append immutable run events in one manifest write and at most one live
# sidecar snapshot flush. Intra-batch duplicate event_ids keep the first row to
# match idempotent per-row append semantics.
# shift_run_store__events_append {{{
shift_run_store__events_append <- function(
    store,
    run_id,
    events_dt,
    snapshot = TRUE
) {
    checkmate::assert_string(run_id, min.chars = 1L)
    checkmate::assert_flag(snapshot)
    empty_events <- function() {
        data.table::data.table(
            event_id = character(),
            run_id = character(),
            step_id = character(),
            stage = character(),
            status = character(),
            message = character(),
            details_json = character(),
            created_at = as.POSIXct(character(), tz = "UTC")
        )
    }
    if (is.null(events_dt)) {
        return(invisible(empty_events()))
    }
    checkmate::assert_data_frame(events_dt)
    n_rows <- nrow(events_dt)
    if (!n_rows) {
        return(invisible(empty_events()))
    }

    dt_names <- names(events_dt)
    stage <- as.character(events_dt[["stage"]])
    status <- as.character(events_dt[["status"]])
    now <- state__now_utc()
    created_at <- if ("created_at" %in% dt_names) {
        as.POSIXct(events_dt[["created_at"]], tz = "UTC")
    } else {
        rep(now, n_rows)
    }
    step_id <- if ("step_id" %in% dt_names) {
        val <- events_dt[["step_id"]]
        if (is.list(val)) {
            vapply(val, state__chr1, character(1L))
        } else {
            as.character(val)
        }
    } else {
        rep(NA_character_, n_rows)
    }
    message <- if ("message" %in% dt_names) {
        val <- events_dt[["message"]]
        if (is.list(val)) {
            vapply(val, state__chr1, character(1L))
        } else {
            as.character(val)
        }
    } else {
        rep(NA_character_, n_rows)
    }
    details_json <- if ("details_json" %in% dt_names) {
        as.character(events_dt[["details_json"]])
    } else if ("details" %in% dt_names) {
        vapply(
            events_dt[["details"]],
            function(item) {
                if (is.null(item)) {
                    NA_character_
                } else {
                    shift_persist__spec_json(item)
                }
            },
            character(1L)
        )
    } else {
        rep(NA_character_, n_rows)
    }
    event_id <- if ("event_id" %in% dt_names) {
        as.character(events_dt[["event_id"]])
    } else {
        rep(NA_character_, n_rows)
    }
    missing_id <- which(is.na(event_id) | !nzchar(event_id))
    if (length(missing_id)) {
        rand <- stats::runif(length(missing_id))
        for (k in seq_along(missing_id)) {
            idx <- missing_id[[k]]
            event_id[[idx]] <- state__hash(
                run_id,
                stage[[idx]],
                status[[idx]],
                created_at[[idx]],
                rand[[k]]
            )
        }
    }

    rows <- data.table::data.table(
        event_id = event_id,
        run_id = rep(run_id, n_rows),
        step_id = step_id,
        stage = stage,
        status = status,
        message = message,
        details_json = details_json,
        created_at = created_at
    )
    keep <- !duplicated(rows$event_id)
    if (!all(keep)) {
        rows <- collapse::ss(rows, which(keep), check = FALSE)
    }
    store__append_new_rows(store, "shift_run_event", rows, "event_id")
    if (isTRUE(snapshot)) {
        # A terminal event must reach observers at once; others may coalesce.
        shift_run_store__live_snapshot(
            store,
            run_id,
            urgent = any(rows$status %in% STATE_TERMINAL_STATUSES)
        )
    }
    invisible(rows)
}
# }}}

# Append one immutable run event for status displays and recovery diagnostics.
# Reporter callers may defer the sidecar snapshot until their paired heartbeat
# update so a single milestone does not rewrite the same live state twice.
# shift_run_store__event_append {{{
shift_run_store__event_append <- function(
    store,
    run_id,
    stage,
    status,
    message = NA_character_,
    details = NULL,
    snapshot = TRUE,
    step_id = NULL,
    event_id = NULL
) {
    now <- state__now_utc()
    event_id <- shift_stage__coalesce(
        event_id,
        state__hash(run_id, stage, status, now, stats::runif(1L))
    )
    row <- data.table::data.table(
        event_id = event_id,
        run_id = run_id,
        step_id = state__chr1(step_id),
        stage = stage,
        status = status,
        message = state__chr1(message),
        details_json = if (is.null(details)) {
            NA_character_
        } else {
            shift_persist__spec_json(details)
        },
        created_at = now
    )
    shift_run_store__events_append(store, run_id, row, snapshot = snapshot)
}
# }}}

# Persist stage diagnostics as idempotent run events so warnings and
# informational scientific decisions survive refresh and cross-session resume.
# shift_run_store__diagnostics_record {{{
shift_run_store__diagnostics_record <- function(store, run_id, diagnostics) {
    diagnostics <- shift_stage__diagnostics_normalize(diagnostics)
    n_diag <- nrow(diagnostics)
    if (!n_diag) {
        return(invisible(diagnostics))
    }
    event_ids <- character(n_diag)
    details_json <- character(n_diag)
    for (i in seq_len(n_diag)) {
        row_list <- as.list(diagnostics[i])
        event_ids[[i]] <- state__hash(
            run_id,
            "scientific-diagnostic",
            row_list
        )
        details_json[[i]] <- shift_persist__spec_json(c(
            list(kind = "scientific_diagnostic"),
            row_list
        ))
    }
    shift_run_store__events_append(
        store,
        run_id,
        data.table::data.table(
            event_id = event_ids,
            stage = diagnostics$stage,
            status = rep("diagnostic", n_diag),
            message = diagnostics$message,
            details_json = details_json
        ),
        snapshot = TRUE
    )
    invisible(diagnostics)
}
# }}}

# Create one durable execution attempt for a run. Foreground attempts use the
# current PID; background attempts fill their PID when the worker starts.
# shift_run_store__job_create {{{
shift_run_store__job_create <- function(
    store,
    run_id,
    mode = c("foreground", "process"),
    ui = shift_ui(),
    step_id = NULL
) {
    mode <- match.arg(mode)
    if (!S7::S7_inherits(ui, ShiftUiOptions)) {
        cli::cli_abort("`ui` must be created by {.fn shift_ui}.")
    }
    attempts <- shift_run_store__rows(
        store,
        "shift_run_job",
        "run_id",
        run_id
    )$attempt
    attempt <- if (length(attempts)) max(attempts, na.rm = TRUE) + 1L else 1L
    now <- state__now_utc()
    job_id <- paste0(
        "shift-job-",
        substr(state__hash(run_id, attempt, now, stats::runif(1L)), 1L, 20L)
    )
    log_dir <- file.path(store$path, "logs", "shift")
    dir.create(log_dir, recursive = TRUE, showWarnings = FALSE)
    row <- data.table::data.table(
        job_id = job_id,
        run_id = run_id,
        step_id = state__chr1(step_id),
        attempt = as.integer(attempt),
        mode = mode,
        status = if (identical(mode, "process")) "queued" else "running",
        pid = if (identical(mode, "foreground")) {
            as.integer(Sys.getpid())
        } else {
            NA_integer_
        },
        hostname = unname(shift_stage__coalesce(
            Sys.info()[["nodename"]],
            "localhost"
        )),
        log_path = if (identical(mode, "process")) {
            file.path(log_dir, paste0(job_id, ".log"))
        } else {
            NA_character_
        },
        ui_json = shift_persist__spec_json(list(
            progress = ui@progress,
            detail = ui@detail,
            motion = ui@motion,
            refresh = ui@refresh,
            heartbeat = ui@heartbeat,
            execution = shift_execution__options()
        )),
        cancel_requested_at = as.POSIXct(NA, tz = "UTC"),
        started_at = if (identical(mode, "foreground")) {
            now
        } else {
            as.POSIXct(NA, tz = "UTC")
        },
        heartbeat_at = if (identical(mode, "foreground")) {
            now
        } else {
            as.POSIXct(NA, tz = "UTC")
        },
        completed_at = as.POSIXct(NA, tz = "UTC"),
        exit_code = NA_integer_,
        last_error = NA_character_,
        created_at = now,
        updated_at = now
    )
    # A resumed attempt owns a new cancellation boundary; remove any marker
    # left by the preceding failed or cancelled attempt before registering it.
    unlink(
        shift_run_store__live_path(store$path, run_id, suffix = "cancel.json"),
        force = TRUE
    )
    store__append_new_rows(store, "shift_run_job", row, "job_id")
    # A new attempt decides whether observers see an active run: write now, and
    # drop any reporter state a previous attempt in this process left behind.
    shift_run_store__snapshot_reset(store, run_id)
    shift_run_store__live_snapshot(store, run_id, urgent = TRUE)
    row
}
# }}}

# Read one shift_run_job row by job_id.
# shift_run_store__job_read {{{
shift_run_store__job_read <- function(store, job_id) {
    shift_run_store__rows(store, "shift_run_job", "job_id", job_id)
}
# }}}

# Update a job row after a process/status transition while preserving the
# immutable run, attempt, and job identities.
# shift_run_store__job_update {{{
shift_run_store__job_update <- function(
    store,
    job_id,
    ...,
    .snapshot = TRUE,
    .ui_state = NULL,
    .urgent = FALSE
) {
    shift_run_store__table_update(
        store,
        "shift_run_job",
        "job_id",
        job_id,
        "job",
        list(...),
        snapshot = .snapshot,
        ui_state = .ui_state,
        urgent = .urgent
    )
}
# }}}

# Update the worker heartbeat only at reporter callbacks and workflow
# boundaries; this is deliberately separate from transient Console animation.
# shift_run_store__job_touch {{{
shift_run_store__job_touch <- function(
    store,
    job_id,
    ui_state = NULL,
    urgent = FALSE
) {
    shift_run_store__job_update(
        store,
        job_id,
        heartbeat_at = state__now_utc(),
        .ui_state = ui_state,
        .urgent = urgent
    )
}
# }}}

# Return all attempts for a run in deterministic attempt order.
# shift_run_store__run_jobs {{{
shift_run_store__run_jobs <- function(store, run_id) {
    jobs <- shift_run_store__rows(store, "shift_run_job", "run_id", run_id)
    jobs[order(jobs[["attempt"]])]
}
# }}}

# Read the most recent attempt, which is authoritative for cancellation,
# logging, and stale-process reconciliation.
# shift_run_store__latest_job {{{
shift_run_store__latest_job <- function(store, run_id) {
    jobs <- shift_run_store__run_jobs(store, run_id)
    if (!nrow(jobs)) jobs else jobs[which.max(jobs[["attempt"]])]
}
# }}}

# Cooperative cancellation is checked at every stage and business-unit
# boundary so partial artifacts remain resumable and manifest-consistent.
# shift_run_store__job_cancel_requested {{{
shift_run_store__job_cancel_requested <- function(store, job_id) {
    row <- shift_run_store__rows(store, "shift_run_job", "job_id", job_id)
    nrow(row) &&
        (!is.na(row$cancel_requested_at[[1L]]) ||
            row$status[[1L]] %in% c("stopping", "cancelled") ||
            shift_run_store__cancel_request_exists(
                store$path,
                row$run_id[[1L]],
                job_id
            ))
}
# }}}

# Abort with a dedicated condition after persisting a user cancellation request.
# shift_run_store__job_check_cancel {{{
shift_run_store__job_check_cancel <- function(store, run_id, job_id, stage) {
    if (
        !is.null(job_id) && shift_run_store__job_cancel_requested(store, job_id)
    ) {
        cli::cli_abort(
            "Future EPW workflow run {.val {run_id}} was cancelled during {.val {stage}}.",
            class = "epwshiftr_shift_cancelled",
            run_id = run_id,
            job_id = job_id,
            stage = stage
        )
    }
    invisible(FALSE)
}
# }}}

# Create one ordered task step under a run. The immutable input/spec fields are
# written before execution so even an early interrupt remains diagnosable.
# shift_run_store__step_create {{{
shift_run_store__step_create <- function(
    store,
    run_id,
    task,
    spec,
    input_stage = NULL,
    resumable = TRUE,
    nonresumable_reason = NULL
) {
    checkmate::assert_string(task, min.chars = 1L)
    checkmate::assert_flag(resumable)
    previous <- shift_run_store__rows(
        store,
        "shift_run_step",
        "run_id",
        run_id
    )$ordinal
    ordinal <- if (length(previous)) max(previous, na.rm = TRUE) + 1L else 1L
    spec_json <- shift_persist__spec_json(spec)
    now <- state__now_utc()
    step_id <- paste0(
        "step_",
        substr(
            state__hash(
                run_id,
                ordinal,
                spec_json
            ),
            1L,
            24L
        )
    )
    row <- data.table::data.table(
        step_id = step_id,
        run_id = run_id,
        ordinal = as.integer(ordinal),
        task = task,
        spec_hash = state__hash(spec_json),
        spec_json = spec_json,
        input_stage_json = if (is.null(input_stage)) {
            NA_character_
        } else {
            shift_persist__spec_json(shift_persist__stage_ref(input_stage))
        },
        output_stage_json = NA_character_,
        status = "running",
        resumable = resumable,
        nonresumable_reason = state__chr1(nonresumable_reason),
        started_at = now,
        updated_at = now,
        completed_at = as.POSIXct(NA, tz = "UTC"),
        last_error = NA_character_
    )
    store__append_new_rows(store, "shift_run_step", row, "step_id")
    row
}
# }}}

# Read one shift_run_step row by step_id.
# shift_run_store__step_read {{{
shift_run_store__step_read <- function(store, step_id) {
    shift_run_store__rows(store, "shift_run_step", "step_id", step_id)
}
# }}}

# Read all shift_run_step rows for a run in ordinal order.
# shift_run_store__run_steps {{{
shift_run_store__run_steps <- function(store, run_id) {
    steps <- shift_run_store__rows(store, "shift_run_step", "run_id", run_id)
    steps[order(steps[["ordinal"]])]
}
# }}}

# Update mutable step state while preserving its stable task specification.
# shift_run_store__step_update {{{
shift_run_store__step_update <- function(store, step_id, ..., snapshot = TRUE) {
    shift_run_store__table_update(
        store,
        "shift_run_step",
        "step_id",
        step_id,
        "step",
        list(...),
        snapshot = snapshot
    )
}
# }}}

# Close one step independently from its object-carried workflow run.
# shift_run_store__step_finish {{{
shift_run_store__step_finish <- function(
    store,
    step_id,
    status,
    output_stage = NULL,
    last_error = NULL,
    snapshot = TRUE
) {
    checkmate::assert_choice(
        status,
        STATE_TERMINAL_STATUSES
    )
    updates <- list(
        completed_at = state__now_utc(),
        last_error = state__chr1(last_error),
        status = status
    )
    # Failure after queueing must retain the checkpoint already written by the
    # download method. A fresh step without a checkpoint remains empty.
    if (!is.null(output_stage)) {
        updates$output_stage_json <- shift_persist__spec_json(
            shift_persist__stage_ref(output_stage)
        )
    }
    do.call(
        shift_run_store__step_update,
        c(list(store, step_id, snapshot = snapshot), updates)
    )
}
# }}}

# Return the latest step for resume, result reconstruction, and task-aware
# inspectors without assuming that every run is a Future EPW workflow.
# shift_run_store__latest_step {{{
shift_run_store__latest_step <- function(store, run_id, completed = FALSE) {
    steps <- shift_run_store__rows(store, "shift_run_step", "run_id", run_id)
    if (isTRUE(completed)) {
        steps <- steps[
            steps[["status"]] %in%
                c("completed", "partial") &
                !is.na(steps[["output_stage_json"]])
        ]
    }
    if (!nrow(steps)) steps else steps[which.max(steps[["ordinal"]])]
}
# }}}

# Derive the terminal run outcome from every durable step rather than only the
# last artifact. A later successful morph or export must not hide an upstream
# partial extraction or download.
# shift_run_store__run_completion_status {{{
shift_run_store__run_completion_status <- function(store, run_id) {
    steps <- shift_run_store__rows(store, "shift_run_step", "run_id", run_id)
    if (nrow(steps) && any(steps[["status"]] == "partial")) {
        "partial"
    } else {
        "completed"
    }
}
# }}}

# Publish one workflow result as correlated run, event and optional step/job
# records. The lists use the row helpers' fields; this module owns terminal
# timestamps, the transaction, and the single post-commit snapshot.
# shift_run_store__publish_result {{{
shift_run_store__publish_result <- function(
    store,
    run_id,
    run,
    event,
    step = NULL,
    job = NULL,
    expected_step = NULL,
    snapshot = TRUE
) {
    published <- store__with_store_lock(store, {
        # Background download observers may have read the same result before
        # taking the lock. Preserve its original completed step when repairing
        # an older interrupted publication, and publish that result only once.
        if (!is.null(expected_step)) {
            latest <- shift_run_store__latest_step(store, run_id)
            if (
                !identical(latest$step_id, expected_step$step_id) ||
                    !identical(latest$status, expected_step$status) ||
                    (identical(expected_step$status, "completed") &&
                        !shift_run_store__unpublished_download(
                            store,
                            run_id,
                            latest
                        ))
            ) {
                return(invisible(FALSE))
            }
        }
        store_catalog__with_tx(store__conn(store), {
            if (!is.null(step)) {
                if (identical(step$status, "running")) {
                    step$output_stage_json <- shift_persist__spec_json(
                        shift_persist__stage_ref(step$output_stage)
                    )
                    step$output_stage <- NULL
                    step$completed_at <- as.POSIXct(NA, tz = "UTC")
                    do.call(
                        shift_run_store__step_update,
                        c(list(store = store, snapshot = FALSE), step)
                    )
                } else {
                    do.call(
                        shift_run_store__step_finish,
                        c(list(store = store, snapshot = FALSE), step)
                    )
                }
            }
            update_run <- if (run$status %in% STATE_TERMINAL_STATUSES) {
                shift_run_store__run_finish
            } else {
                shift_run_store__run_update
            }
            do.call(
                update_run,
                c(
                    list(store = store, run_id = run_id, snapshot = FALSE),
                    run
                )
            )
            if (!is.null(job)) {
                if (job$status %in% c("cancelled", "stale")) {
                    job$completed_at <- state__now_utc()
                }
                do.call(
                    shift_run_store__job_update,
                    c(list(store = store, .snapshot = FALSE), job)
                )
            }
            do.call(
                shift_run_store__event_append,
                c(
                    list(store = store, run_id = run_id, snapshot = FALSE),
                    event
                )
            )
        })
        TRUE
    })
    if (!isTRUE(published)) {
        return(invisible(FALSE))
    }
    if (isTRUE(snapshot)) {
        # The mutable sidecar must never expose a partially committed result.
        shift_run_store__live_snapshot(store, run_id, urgent = TRUE)
    }
    invisible(TRUE)
}
# }}}

# }}}

# Run diagnostics and ShiftRun handle assembly {{{

# Rebuild one actionable ShiftRun diagnostic from its persisted terminal event.
# Resolver coverage failures recommend changing intent, while transient and
# later-stage errors retain resume as the recovery action.
# shift_run_store__event_diagnostic {{{
shift_run_store__event_diagnostic <- function(event, run_id, store_path) {
    details <- shift_run_store__decode_json(
        event$details_json,
        default = list()
    )
    if (identical(as.character(details$kind), "scientific_diagnostic")) {
        field <- function(name) state__chr1(details[[name]])
        return(shift_stage__diagnostic(
            field("stage"),
            field("severity"),
            field("code"),
            field("message"),
            query_id = field("query_id"),
            session_id = field("session_id"),
            plan_id = field("plan_id"),
            summary_id = field("summary_id"),
            baseline_id = field("baseline_id"),
            morph_id = field("morph_id"),
            case_id = field("case_id"),
            variable_id = field("variable_id"),
            epw_field = field("epw_field"),
            period = field("period"),
            month = field("month"),
            action = field("action")
        ))
    }
    missing <- as.character(shift_stage__coalesce(details$missing, character()))
    missing <- missing[!is.na(missing) & nzchar(missing)]
    message <- as.character(shift_stage__coalesce(
        details$cause,
        shift_stage__coalesce(
            details$error_summary,
            term__error_summary(event$message[[1L]])
        )
    ))[[1L]]
    if (length(missing)) {
        message <- paste0(
            message,
            " First missing requirement: ",
            missing[[1L]],
            "."
        )
    }
    recovery <- as.character(shift_stage__coalesce(details$recovery, "retry"))[[
        1L
    ]]
    action <- switch(
        recovery,
        change_request = paste(
            "Adjust the CMIP6 selection or reference before retrying;",
            "resuming unchanged will repeat this coverage failure."
        ),
        inspect = paste(
            "Inspect the per-node diagnostics; retry only after confirming",
            "that a transient node failure could change the result."
        ),
        sprintf(
            "Run %s.",
            shift_print__run_command(
                "shift_resume",
                run_id,
                store_path
            )
        )
    )
    shift_stage__diagnostic(
        event$stage[[1L]],
        "error",
        if (identical(details$kind, "resolver_exhausted")) {
            "shift_resolver_exhausted"
        } else {
            "shift_run_error"
        },
        message,
        action = action
    )
}
# }}}

# Interpret the same run events from either DuckDB or the live JSON snapshot.
# The binder already supplies the typed empty diagnostics when no event qualifies.
# shift_run_store__run_diagnostics {{{
shift_run_store__run_diagnostics <- function(events, run_id, store_path) {
    diagnostic_events <- events[
        events[["status"]] %in% c("failed", "error", "diagnostic")
    ]
    do.call(
        shift_stage__bind_diagnostics,
        lapply(seq_len(nrow(diagnostic_events)), function(i) {
            shift_run_store__event_diagnostic(
                diagnostic_events[i],
                run_id,
                store_path
            )
        })
    )
}
# }}}

# Assemble one lightweight ShiftRun handle from either DuckDB rows or a live
# sidecar snapshot so both channels keep identical IDs, metadata and years.
# shift_run_store__build_run_handle {{{
shift_run_store__build_run_handle <- function(
    store_path,
    run_id,
    row,
    cases,
    events,
    jobs,
    steps,
    extra_meta = list()
) {
    row <- shift_run_store__normalize_run_rows(row)
    cases <- shift_run_store__normalize_case_rows(cases)
    if (nrow(cases) && "years_json" %in% names(cases)) {
        years <- lapply(cases$years_json, function(value) {
            as.integer(shift_run_store__decode_json(
                value,
                default = integer(),
                strict = TRUE
            ))
        })
        data.table::set(cases, j = "years", value = years)
    }
    shift_stage__new(
        ShiftRun,
        "run",
        store_path = store_path,
        ids = list(
            run_id = run_id,
            query_id = state__chr1(row$query_id[[1L]]),
            reference_query_id = state__chr1(row$reference_query_id[[1L]]),
            morph_id = state__chr1(row$morph_id[[1L]])
        ),
        meta = c(
            list(
                run = row[1L],
                cases = cases,
                events = events,
                jobs = jobs,
                steps = steps
            ),
            extra_meta
        ),
        diagnostics = shift_run_store__run_diagnostics(
            events,
            run_id,
            store_path
        )
    )
}
# }}}

# Materialize a lightweight ShiftRun handle from persisted tables.
# shift_run_store__run_handle {{{
shift_run_store__run_handle <- function(
    store,
    run_id,
    output_stage = NULL,
    plan = NULL
) {
    conn <- store__conn(store)
    row <- shift_run_store__normalize_run_rows(
        store_catalog__read_in(conn, "shift_run", "run_id", run_id)
    )
    if (!nrow(row)) {
        cli::cli_abort(
            "Shift run {.val {run_id}} was not found in {.path {store$path}}."
        )
    }
    cases <- store_catalog__read_in(
        conn,
        "shift_run_case",
        "run_id",
        run_id
    )
    events <- store_catalog__read_in(
        conn,
        "shift_run_event",
        "run_id",
        run_id
    )
    events <- events[order(events[["created_at"]])]
    jobs <- store_catalog__read_in(conn, "shift_run_job", "run_id", run_id)
    jobs <- jobs[order(jobs[["attempt"]])]
    steps <- store_catalog__read_in(
        conn,
        "shift_run_step",
        "run_id",
        run_id
    )
    steps <- steps[order(steps[["ordinal"]])]
    shift_run_store__build_run_handle(
        store$path,
        run_id,
        row,
        cases,
        events,
        jobs,
        steps,
        extra_meta = list(output_stage = output_stage, plan = plan)
    )
}
# }}}

# }}}

# Live sidecar snapshots and cancel markers {{{

# Use atomic sidecar snapshots as the live read channel while a detached worker
# owns DuckDB's cross-process write lock. DuckDB remains the durable authority.
# shift_run_store__live_path {{{
shift_run_store__live_path <- function(
    store_path,
    run_id,
    suffix = "live.json"
) {
    file.path(store_path, "logs", "shift", sprintf("%s.%s", run_id, suffix))
}
# }}}

# Persist a live sidecar payload with consistent JSON serialization options.
# shift_run_store__write_live_json {{{
shift_run_store__write_live_json <- function(payload, path) {
    state__write_json_atomic(
        payload,
        path,
        auto_unbox = TRUE,
        dataframe = "rows",
        null = "null",
        na = "null",
        POSIXt = "ISO8601",
        digits = 15
    )
}
# }}}

# Serialize the latest run tables after each durable milestone. Keeping only a
# bounded event tail prevents frequent progress snapshots from growing without
# bound during large workflows.
# shift_run_store__live_snapshot_write {{{
shift_run_store__live_snapshot_write <- function(
    store,
    run_id,
    event_limit = 200L,
    ui_state = NULL
) {
    # Verify the store once. The reads below run back to back in this
    # single-threaded step, so re-checking the connection before each one only
    # repeats the same answer; a connection failure still surfaces from DuckDB.
    conn <- store__conn(store)
    rows <- function(table, key, ids) {
        store_catalog__read_in(conn, table, key, ids)
    }
    run <- rows("shift_run", "run_id", run_id)
    if (!nrow(run)) {
        return(invisible(NULL))
    }
    cases <- rows("shift_run_case", "run_id", run_id)
    checkmate::assert_count(event_limit, positive = FALSE)
    events <- data.table::as.data.table(ddb_query(
        conn,
        sprintf(
            paste(
                "SELECT * FROM (SELECT * FROM shift_run_event WHERE run_id = %s",
                "ORDER BY created_at DESC LIMIT %d) ORDER BY created_at"
            ),
            ddb_literal(conn, run_id),
            as.integer(event_limit)
        )
    ))
    jobs <- rows("shift_run_job", "run_id", run_id)
    jobs <- jobs[order(jobs[["attempt"]])]
    steps <- rows("shift_run_step", "run_id", run_id)
    steps <- steps[order(steps[["ordinal"]])]
    outputs <- data.table::data.table()
    morph_id <- state__chr1(run$morph_id[[1L]])
    if (!is.na(morph_id) && nzchar(morph_id)) {
        outputs <- shift_inspect__filter_run_outputs(
            rows("epw_output", "morph_id", morph_id),
            run = run,
            cases = cases
        )
        outputs <- shift_outputs_enrich__attach_run_export_paths(
            outputs,
            run = run[1L],
            cases = cases
        )
    }
    payload <- list(
        version = STATE_SHIFT_LIVE_SNAPSHOT_VERSION,
        run_id = run_id,
        store_path = store$path,
        written_at = state__now_utc(),
        run = run,
        cases = cases,
        events = events,
        jobs = jobs,
        steps = steps,
        outputs = outputs,
        ui_state = ui_state
    )
    shift_run_store__write_live_json(
        payload,
        shift_run_store__live_path(store$path, run_id)
    )
    invisible(payload)
}
# }}}

# Minimum seconds between two non-urgent snapshot writes of one run in one
# process. A function rather than a constant so tests can set it to zero.
# shift_run_store__snapshot_interval {{{
shift_run_store__snapshot_interval <- function() 1
# }}}

# Per-process coalescing state, keyed by store path and run id. Each entry holds
# the monotonic time of the last write, whether a skipped write is pending, and
# the last reporter ui_state. It is an environment so no namespace binding needs
# unlocking, and each R process (including workers) starts with its own empty
# state. Nothing here is a source of truth: every write regenerates the payload
# from the DuckDB tables, so skipping one only delays the sidecar.
shift_run_store__snapshot_state <- new.env(parent = emptyenv())

# Forget the coalescing state of one run, so a new attempt neither inherits the
# previous attempt's reporter state nor waits out its interval.
# shift_run_store__snapshot_reset {{{
shift_run_store__snapshot_reset <- function(store, run_id) {
    key <- paste(store$path, run_id, sep = "|")
    if (
        exists(key, envir = shift_run_store__snapshot_state, inherits = FALSE)
    ) {
        rm(list = key, envir = shift_run_store__snapshot_state)
    }
    invisible(NULL)
}
# }}}

# Write the live snapshot now, or defer it when a write for the same run just
# happened. Urgent calls (terminal states, status changes, new attempts) always
# write. A deferred call marks the run pending, and
# shift_run_store__live_snapshot_flush() or the next due call writes it.
# Passing ui_state = NULL keeps the last one instead of erasing it, because
# only reporter calls carry transient UI state.
# shift_run_store__live_snapshot {{{
shift_run_store__live_snapshot <- function(
    store,
    run_id,
    ui_state = NULL,
    urgent = FALSE
) {
    key <- paste(store$path, run_id, sep = "|")
    state <- shift_run_store__snapshot_state[[key]]
    now <- proc.time()[["elapsed"]]
    ui <- if (is.null(ui_state)) state$ui_state else ui_state
    due <- isTRUE(urgent) ||
        is.null(state) ||
        (now - state$last) >= shift_run_store__snapshot_interval()
    if (!due) {
        shift_run_store__snapshot_state[[key]] <- list(
            last = state$last,
            pending = TRUE,
            ui_state = ui
        )
        return(invisible(FALSE))
    }
    shift_run_store__live_snapshot_write(store, run_id, ui_state = ui)
    # Record the write only after it succeeded, so a failed write stays pending.
    shift_run_store__snapshot_state[[key]] <- list(
        last = now,
        pending = FALSE,
        ui_state = ui
    )
    invisible(TRUE)
}
# }}}

# Write a snapshot that an earlier call deferred, once the interval has passed.
# Cheap when nothing is pending, so a reporter can call it on every poll.
# shift_run_store__live_snapshot_flush {{{
shift_run_store__live_snapshot_flush <- function(store, run_id) {
    key <- paste(store$path, run_id, sep = "|")
    state <- shift_run_store__snapshot_state[[key]]
    if (!isTRUE(state$pending)) {
        return(invisible(FALSE))
    }
    if (
        (proc.time()[["elapsed"]] - state$last) <
            shift_run_store__snapshot_interval()
    ) {
        return(invisible(FALSE))
    }
    shift_run_store__live_snapshot(store, run_id)
}
# }}}

# Parse the ISO timestamps written by jsonlite without allowing base R to
# accept only the date prefix. Keep fractional seconds and explicit offsets.
# shift_run_store__live_time {{{
shift_run_store__live_time <- function(x) {
    if (inherits(x, "POSIXt") || inherits(x, "Date")) {
        return(as.POSIXct(x, tz = "UTC"))
    }
    if (is.numeric(x) || is.logical(x)) {
        return(as.POSIXct(x, origin = "1970-01-01", tz = "UTC"))
    }
    value <- gsub("T", " ", trimws(as.character(x)), fixed = TRUE)
    value <- sub("Z$", "+0000", value)
    value <- sub("([+-][0-9]{2}):([0-9]{2})$", "\\1\\2", value)
    offset <- !is.na(value) & grepl("[+-][0-9]{4}$", value)
    date_only <- !is.na(value) & grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", value)
    out <- as.POSIXct(value, format = "%Y-%m-%d %H:%M:%OS", tz = "UTC")
    # Parse offsets separately so mixed offset/no-offset columns stay valid.
    out[offset] <- as.POSIXct(
        value[offset],
        format = "%Y-%m-%d %H:%M:%OS%z",
        tz = "UTC"
    )
    out[date_only] <- as.POSIXct(
        value[date_only],
        format = "%Y-%m-%d",
        tz = "UTC"
    )
    out
}
# }}}

# Normalize JSON rows back to data.table form and restore timestamp columns
# needed by status age calculations and watch rendering.
# shift_run_store__live_table {{{
shift_run_store__live_table <- function(x) {
    if (!length(x)) {
        return(data.table::data.table())
    }
    out <- data.table::as.data.table(x)
    time_columns <- intersect(
        c(
            "started_at",
            "updated_at",
            "completed_at",
            "created_at",
            "heartbeat_at",
            "cancel_requested_at"
        ),
        names(out)
    )
    for (name in time_columns) {
        data.table::set(
            out,
            j = name,
            value = shift_run_store__live_time(out[[name]])
        )
    }
    out
}
# }}}

# Rebuild the same lightweight ShiftRun shape from a live sidecar when opening
# the manifest fails specifically because the background worker owns its lock.
# shift_run_store__live_run_get {{{
shift_run_store__live_run_get <- function(run_id, store_path) {
    path <- shift_run_store__live_path(store_path, run_id)
    if (!file.exists(path)) {
        return(NULL)
    }
    snapshot <- shift_run_store__decode_json(path, default = NULL)
    if (
        is.null(snapshot) || !identical(as.character(snapshot$run_id), run_id)
    ) {
        return(NULL)
    }
    row <- shift_run_store__live_table(snapshot$run)
    if (!nrow(row)) {
        return(NULL)
    }
    shift_run_store__build_run_handle(
        store_path,
        run_id,
        row,
        cases = shift_run_store__live_table(snapshot$cases),
        events = shift_run_store__live_table(snapshot$events),
        jobs = shift_run_store__live_table(snapshot$jobs),
        steps = shift_run_store__live_table(snapshot$steps),
        extra_meta = list(
            outputs = shift_run_store__live_table(snapshot$outputs),
            ui_state = shift_stage__coalesce(snapshot$ui_state, list()),
            live = TRUE
        )
    )
}
# }}}

# Decide whether an atomic live snapshot is safe to serve without opening
# DuckDB. Dead PIDs and launch attempts older than the grace period fall back
# to manifest reconciliation so stale runs still become failed.
# shift_run_store__live_process_is_active {{{
shift_run_store__live_process_is_active <- function(run, startup_grace = 60) {
    if (!S7::S7_inherits(run, ShiftRun)) {
        return(FALSE)
    }
    status <- shift_run_store__run_status(run)
    if (!status %in% STATE_ACTIVE_STATUSES) {
        return(FALSE)
    }
    jobs <- data.table::as.data.table(run@meta$jobs)
    if (!nrow(jobs)) {
        return(FALSE)
    }
    job <- jobs[which.max(jobs[["attempt"]])]
    if (!identical(job$mode[[1L]], "process")) {
        return(FALSE)
    }
    pid <- suppressWarnings(as.integer(job$pid[[1L]]))
    if (!is.na(pid)) {
        return(state__pid_alive(pid))
    }
    age <- as.numeric(difftime(
        Sys.time(),
        job$created_at[[1L]],
        units = "secs"
    ))
    is.finite(age) && age <= startup_grace
}
# }}}

# Persist a cooperative cancellation request outside DuckDB so a watcher can
# signal a worker even while the manifest is exclusively locked.
# shift_run_store__cancel_request_write {{{
shift_run_store__cancel_request_write <- function(
    store_path,
    run_id,
    job_id,
    force = FALSE
) {
    state__write_json_atomic(
        list(
            run_id = run_id,
            job_id = job_id,
            force = force,
            requested_at = format(
                state__now_utc(),
                "%Y-%m-%dT%H:%M:%OSZ",
                tz = "UTC"
            )
        ),
        shift_run_store__live_path(store_path, run_id, suffix = "cancel.json"),
        auto_unbox = TRUE,
        null = "null"
    )
}
# }}}

# Reflect cancellation in the lock-free snapshot immediately; the worker will
# subsequently persist the authoritative terminal state in DuckDB.
# shift_run_store__live_cancel_mark {{{
shift_run_store__live_cancel_mark <- function(
    store_path,
    run_id,
    job_id,
    status
) {
    path <- shift_run_store__live_path(store_path, run_id)
    snapshot <- shift_run_store__decode_json(path, default = NULL)
    if (is.null(snapshot)) {
        return(NULL)
    }
    snapshot$run$status[[1L]] <- status
    snapshot$run$last_error[[1L]] <- "Cancellation requested by user."
    if (length(snapshot$ui_state)) {
        snapshot$ui_state$status <- status
    }
    now_iso <- format(state__now_utc(), "%Y-%m-%dT%H:%M:%OSZ", tz = "UTC")
    if (!is.null(snapshot$jobs) && nrow(snapshot$jobs)) {
        hit <- which(snapshot$jobs$job_id %in% job_id)
        if (length(hit)) {
            snapshot$jobs$status[hit] <- status
            snapshot$jobs$last_error[hit] <- "Cancellation requested by user."
            snapshot$jobs$cancel_requested_at[hit] <- now_iso
        }
    }
    snapshot$written_at <- now_iso
    shift_run_store__write_live_json(snapshot, path)
    shift_run_store__live_run_get(run_id, store_path)
}
# }}}

# Read only cancellation requests for the current attempt; stale markers from
# a previous attempt cannot cancel a resumed job.
# shift_run_store__cancel_request_exists {{{
shift_run_store__cancel_request_exists <- function(store_path, run_id, job_id) {
    path <- shift_run_store__live_path(
        store_path,
        run_id,
        suffix = "cancel.json"
    )
    if (!file.exists(path)) {
        return(FALSE)
    }
    request <- shift_run_store__decode_json(path, default = NULL)
    !is.null(request) &&
        identical(as.character(request$job_id), as.character(job_id))
}
# }}}

# }}}

# Lock-fallback reconciliation and durable run lookup {{{

# Recognize an interrupted publication only for a completed background download
# step whose matching workflow attempt has already returned.
# shift_run_store__unpublished_download {{{
shift_run_store__unpublished_download <- function(store, run_id, step) {
    if (!identical(step$status, "completed")) {
        return(FALSE)
    }
    run <- shift_run_store__read_run(store, run_id)
    if (
        !identical(run$status, "running") ||
            !identical(run$current_stage, "download")
    ) {
        return(FALSE)
    }
    job <- shift_run_store__latest_job(store, run_id)
    if (
        !identical(job$status, "completed") ||
            !identical(job$step_id, step$step_id)
    ) {
        return(FALSE)
    }
    spec <- shift_run_store__decode_json(step$spec_json, default = NULL)
    is.list(spec) && isTRUE(spec$background)
}
# }}}

# Resolve the Downloader session that owns an open standalone download step.
# The returned context joins the shift run identity to the existing persistent
# downloader manifest without duplicating its task or process tables.
# shift_run_store__background_download_context {{{
shift_run_store__background_download_context <- function(
    store,
    run_id,
    active_only = TRUE,
    recover_completed = FALSE
) {
    checkmate::assert_flag(active_only)
    step <- shift_run_store__latest_step(store, run_id)
    if (
        !nrow(step) ||
            !identical(step$task[[1L]], "download") ||
            is.na(step$output_stage_json[[1L]]) ||
            !nzchar(step$output_stage_json[[1L]])
    ) {
        return(NULL)
    }
    if (
        isTRUE(active_only) &&
            !identical(step$status, "running") &&
            !(recover_completed &&
                shift_run_store__unpublished_download(store, run_id, step))
    ) {
        return(NULL)
    }
    ref <- shift_run_store__decode_json(
        step$output_stage_json,
        default = NULL,
        simplify = FALSE
    )
    if (is.null(ref)) {
        return(NULL)
    }
    stage <- shift_persist__stage_from_ref(ref)
    session_id <- state__chr1(stage@ids$session_id)
    if (is.na(session_id) || !nzchar(session_id)) {
        return(NULL)
    }

    downloader <- store$downloader()
    sessions <- data.table::as.data.table(downloader$sessions())
    wanted_session_id <- session_id
    session <- sessions[sessions[["session_id"]] == wanted_session_id]
    jobs <- data.table::as.data.table(downloader$jobs())
    if ("session_id" %in% names(jobs)) {
        jobs <- jobs[jobs[["session_id"]] == wanted_session_id]
    } else {
        jobs <- jobs[0]
    }
    if (nrow(jobs) && "created_at" %in% names(jobs)) {
        jobs <- jobs[order(jobs[["created_at"]])]
    }
    list(
        step = step,
        stage = stage,
        session_id = session_id,
        session = session,
        jobs = jobs,
        downloader = downloader
    )
}
# }}}

# Reconcile an existing Downloader process into the shared ShiftRun lifecycle.
# Polling is read-only while work is active; only terminal downloader states
# create shift step/run events, so watch refreshes do not become heartbeat spam.
# shift_run_store__reconcile_background_download {{{
shift_run_store__reconcile_background_download <- function(store, run_id) {
    context <- shift_run_store__background_download_context(
        store,
        run_id,
        recover_completed = TRUE
    )
    if (is.null(context)) {
        return(invisible(NULL))
    }
    session_status <- if (nrow(context$session)) {
        as.character(context$session$status[[nrow(context$session)]])
    } else {
        NA_character_
    }
    job_status <- if (nrow(context$jobs)) {
        as.character(context$jobs$status[[nrow(context$jobs)]])
    } else {
        NA_character_
    }
    status <- if (job_status %in% c("error", "cancelled", "stale")) {
        job_status
    } else if (!is.na(session_status) && nzchar(session_status)) {
        session_status
    } else {
        job_status
    }
    if (
        is.na(status) ||
            status %in% c("queued", "running", "downloading", "stopping")
    ) {
        return(invisible(context))
    }

    step_id <- context$step$step_id[[1L]]
    details <- list(
        phase = "operation",
        stage = "download",
        step_id = step_id,
        session_id = context$session_id,
        downloader_status = status
    )
    done <- identical(status, "done")
    step_completed <- identical(context$step$status, "completed")
    if (step_completed && !done) {
        return(invisible(context))
    }
    if (done) {
        # The Downloader owns its transfer manifest. Sync its completed files
        # before opening the separate transaction for workflow state.
        store$sync_downloads(context$downloader)
    }
    step_status <- if (done) {
        "completed"
    } else if (identical(status, "cancelled")) {
        "cancelled"
    } else {
        "failed"
    }
    run_status <- if (done) "waiting" else step_status
    message <- switch(
        step_status,
        completed = "Background download completed; ready for the next stage.",
        cancelled = "Background download was cancelled.",
        failed = sprintf("Background download failed with status %s.", status)
    )
    last_error <- if (done) NA_character_ else message

    shift_run_store__publish_result(
        store,
        run_id,
        run = list(
            status = run_status,
            current_stage = "download",
            last_error = last_error
        ),
        event = list(
            stage = "download",
            status = run_status,
            message = message,
            details = c(details, list(outcome = step_status)),
            step_id = step_id
        ),
        step = if (!step_completed) {
            list(
                step_id = step_id,
                status = step_status,
                output_stage = if (done) context$stage,
                last_error = last_error
            )
        },
        expected_step = context$step
    )
    invisible(context)
}
# }}}

# Reconcile both foreground and detached owners that exit before persisting a
# terminal state. Host/PID evidence is required before a new process can resume.
# shift_run_store__reconcile_run_job {{{
shift_run_store__reconcile_run_job <- function(
    store,
    run_id,
    startup_grace = 60
) {
    job <- shift_run_store__latest_job(store, run_id)
    if (!nrow(job) || !job$status[[1L]] %in% STATE_ACTIVE_STATUSES) {
        return(invisible(job))
    }
    now <- state__now_utc()
    pid <- suppressWarnings(as.integer(job$pid[[1L]]))
    stale <- FALSE
    reason <- NA_character_
    if (is.na(pid)) {
        age <- as.numeric(difftime(now, job$created_at[[1L]], units = "secs"))
        stale <- identical(job$mode[[1L]], "process") &&
            is.finite(age) &&
            age > startup_grace
        if (stale) {
            reason <- sprintf(
                "Background worker did not report a PID within %d seconds.",
                as.integer(startup_grace)
            )
        }
    } else if (
        job$mode[[1L]] %in%
            c("foreground", "process") &&
            state__local_pid_absent(pid, job$hostname[[1L]])
    ) {
        stale <- TRUE
        reason <- sprintf(
            "%s worker PID %d is not running.",
            if (identical(job$mode[[1L]], "foreground")) {
                "Foreground"
            } else {
                "Background"
            },
            pid
        )
    }
    if (!isTRUE(stale)) {
        return(invisible(job))
    }
    cancelled <- shift_run_store__cancel_request_exists(
        store$path,
        run_id,
        job$job_id[[1L]]
    )
    if (isTRUE(cancelled)) {
        reason <- "Background worker stopped after cancellation was requested."
    }
    status <- if (cancelled) "cancelled" else "failed"
    job_status <- if (cancelled) "cancelled" else "stale"
    shift_run_store__publish_result(
        store,
        run_id,
        run = list(status = status, last_error = reason),
        event = list(
            stage = "worker",
            status = status,
            message = reason,
            details = list(
                job_id = job$job_id[[1L]],
                pid = pid,
                outcome = job_status
            )
        ),
        job = list(
            job_id = job$job_id[[1L]],
            status = job_status,
            exit_code = if (cancelled) 130L else 1L,
            last_error = reason
        )
    )
    invisible(shift_run_store__latest_job(store, run_id))
}
# }}}

# Read a persisted ShiftRun handle from an ID, ShiftStage, ShiftRun, or
# EsgResultDataset, reconciling stale/background jobs or serving active/locked
# live sidecar snapshots.
# shift_run_store__run_get {{{
shift_run_store__run_get <- function(run_id, store = NULL) {
    if (inherits(run_id, "EsgResultDataset")) {
        result <- run_id
        value <- attr(result, "epwshiftr.run_id", exact = TRUE)
        if (
            is.null(value) ||
                !length(value) ||
                is.na(value[[1L]]) ||
                !nzchar(value[[1L]])
        ) {
            cli::cli_abort(
                "This Dataset result is not associated with a persisted shift run."
            )
        }
        store <- shift_stage__coalesce(
            store,
            attr(result, "epwshiftr.store", exact = TRUE)
        )
        run_id <- as.character(value[[1L]])
    }
    if (S7::S7_inherits(run_id, ShiftStage)) {
        stage <- run_id
        value <- stage@ids$run_id
        if (
            is.null(value) ||
                !length(value) ||
                is.na(value[[1L]]) ||
                !nzchar(value[[1L]])
        ) {
            cli::cli_abort(
                "This shift stage is not associated with a persisted run."
            )
        }
        store <- shift_stage__coalesce(store, stage@store_path)
        run_id <- as.character(value[[1L]])
    }
    checkmate::assert_string(run_id, min.chars = 1L)
    shift_run_store__with_store_or_locked(
        store,
        check_live = function(store_path) {
            live <- shift_run_store__live_run_get(run_id, store_path)
            if (shift_run_store__live_process_is_active(live)) {
                # Active process jobs publish authoritative live state. Avoiding a
                # speculative DuckDB read here also prevents status/watch calls
                # from racing a newly launched worker for the manifest lock.
                return(live)
            }
            NULL
        },
        fn = function(opened, store_path) {
            shift_run_store__reconcile_background_download(opened, run_id)
            shift_run_store__reconcile_run_job(opened, run_id)
            shift_run_store__run_handle(opened, run_id)
        },
        on_locked = function(store_path, error) {
            shift_run_store__live_run_get(run_id, store_path)
        }
    )
}
# }}}

# }}}

# vim: fdm=marker :
