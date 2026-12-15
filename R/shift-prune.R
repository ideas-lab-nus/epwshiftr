#' @include shift-run.R
NULL

# Store pruning & compaction helpers for unified 3.0.0 EsgStore roots,
# ShiftRun handles, and ShiftBatch handles.

SHIFT_PRUNE_DEFAULT_SCOPES <- c(
    "shared_acquisitions",
    "morph_parquet",
    "exported_outputs",
    "tmp",
    "orphan_records"
)

SHIFT_PRUNE_OPTIN_SCOPES <- c(
    "morph_process",
    "untracked_files",
    "extracts"
)

SHIFT_PRUNE_ALL_SCOPES <- c(
    SHIFT_PRUNE_DEFAULT_SCOPES,
    SHIFT_PRUNE_OPTIN_SCOPES
)

#' Reclaim and compact store-managed temporary and redundant artifacts
#'
#' @description
#' `shift_prune()` inspects or reclaims recoverable intermediate files,
#' superseded internal EPW copies, temporary staging files, orphaned catalog
#' links, and optional heavyweight caches in a `3.0.0` [EsgStore] root while
#' keeping provenance tables and active workflows intact.
#'
#' @param x Target to prune: `NULL` (uses the existing default store without
#'        creating an empty store), a store directory path, an [EsgStore], a
#'        `ShiftRun`, or a `ShiftBatch`.
#' @param scope Character vector of prune scopes. Safe defaults are
#'        `"shared_acquisitions"`, `"morph_parquet"`, `"exported_outputs"`,
#'        `"tmp"`, and `"orphan_records"`. Opt-in scopes are
#'        `"morph_process"`, `"untracked_files"`, and `"extracts"`.
#' @param dry_run Logical; when `TRUE` (the default), report candidates without
#'        deleting files or mutating the manifest.
#' @param older_than Optional modification-time filter. Accepts numeric seconds
#'        before now, a [difftime], a [POSIXt] cutoff timestamp, or a character
#'        duration/date string (e.g. `"24h"`, `"7d"`, `"2026-01-01"`).
#' @param compact Logical; when `TRUE` and `dry_run = FALSE`, run DuckDB
#'        `CHECKPOINT` under the store lock after pruning.
#'
#' @return An S3 list of class `"shift_prune_result"` containing `store_path`,
#'         `target`, `scope`, `dry_run`, `older_than`, `compacted`,
#'         `skipped_active`, `db_bytes_before`, `db_bytes_after`, `summary`,
#'         and `items`.
#' @export
# shift_prune {{{
shift_prune <- function(
    x = NULL,
    scope = c(
        "shared_acquisitions",
        "morph_parquet",
        "exported_outputs",
        "tmp",
        "orphan_records"
    ),
    dry_run = TRUE,
    older_than = NULL,
    compact = TRUE
) {
    checkmate::assert_character(scope, any.missing = FALSE, min.len = 1L)
    bad_scopes <- setdiff(scope, SHIFT_PRUNE_ALL_SCOPES)
    if (length(bad_scopes)) {
        cli::cli_abort(
            c(
                "Unsupported prune scope(s): {.val {bad_scopes}}.",
                "i" = "Allowed scopes: {.val {SHIFT_PRUNE_ALL_SCOPES}}."
            )
        )
    }
    scope <- collapse::funique(scope, sort = FALSE)
    checkmate::assert_flag(dry_run)
    checkmate::assert_flag(compact)
    cutoff <- shift_prune__parse_cutoff(older_than)

    target <- shift_prune__resolve_target(x, dry_run = dry_run)
    shift_prune__execute(
        target = target,
        scope = scope,
        dry_run = dry_run,
        cutoff = cutoff,
        compact = compact
    )
}
# }}}

# Execute pruning or dry-run inspection against an already-resolved target and
# release owned read-only or read-write store handles on exit.
# shift_prune__execute {{{
shift_prune__execute <- function(target, scope, dry_run, cutoff, compact) {
    scope <- collapse::funique(scope, sort = FALSE)
    store <- target$store
    conn <- target$conn
    on.exit(
        {
            if (isTRUE(target$close_store) && !is.null(store)) {
                try(store$close(), silent = TRUE)
            } else if (isTRUE(target$close_conn) && !is.null(conn)) {
                try(ddb_disconnect(conn, shutdown = TRUE), silent = TRUE)
            }
        },
        add = TRUE
    )

    store_path <- normalizePath(
        target$store_path,
        winslash = "/",
        mustWork = TRUE
    )
    db_path <- file.path(store_path, "manifest.duckdb")
    db_bytes_before <- if (file.exists(db_path)) {
        as.numeric(file.info(db_path, extra_cols = FALSE)$size)
    } else {
        NA_real_
    }

    tables <- ddb_list_tables(conn)
    active <- shift_prune__active_state(
        conn,
        tables,
        store_path,
        target = target
    )
    target_ids <- shift_prune__target_ids(conn, tables, target)
    protected_paths_cache <- NULL
    get_protected_paths <- function() {
        if (is.null(protected_paths_cache)) {
            protected_paths_cache <<- shift_prune__protected_paths(
                conn,
                tables,
                store_path
            )
        }
        protected_paths_cache
    }
    now <- state__now_utc()

    skipped_active <- 0L
    item_list <- vector("list", length(scope))
    summary_rows <- vector("list", length(scope))
    scheduled_sa_paths <- character()

    # Evaluate shared_acquisitions before exported_outputs if both are present
    # so any directory scheduled for deletion can never validate as an external
    # deliverable in the same prune pass, while preserving caller scope order.
    sa_first <- "shared_acquisitions" %in%
        scope &&
        "exported_outputs" %in% scope &&
        match("exported_outputs", scope) < match("shared_acquisitions", scope)
    exec_order <- if (sa_first) {
        c(
            "shared_acquisitions",
            scope[scope != "shared_acquisitions"]
        )
    } else {
        scope
    }

    for (sc in exec_order) {
        i <- match(sc, scope)
        res <- switch(
            sc,
            shared_acquisitions = shift_prune__scope_shared_acquisitions(
                store_path = store_path,
                target = target,
                dry_run = dry_run,
                cutoff = cutoff,
                active = active,
                get_protected_paths = get_protected_paths
            ),
            morph_parquet = shift_prune__scope_morph_parquet(
                store = store,
                conn = conn,
                tables = tables,
                store_path = store_path,
                target_ids = target_ids,
                dry_run = dry_run,
                cutoff = cutoff,
                active = active,
                now = now
            ),
            exported_outputs = shift_prune__scope_exported_outputs(
                store = store,
                conn = conn,
                tables = tables,
                store_path = store_path,
                target_ids = target_ids,
                dry_run = dry_run,
                cutoff = cutoff,
                active = active,
                now = now,
                blocked_export_paths = scheduled_sa_paths
            ),
            tmp = shift_prune__scope_tmp(
                store_path = store_path,
                target = target,
                dry_run = dry_run,
                cutoff = cutoff,
                active = active,
                get_protected_paths = get_protected_paths
            ),
            orphan_records = shift_prune__scope_orphan_records(
                store = store,
                conn = conn,
                tables = tables,
                store_path = store_path,
                target = target,
                dry_run = dry_run,
                cutoff = cutoff,
                active = active,
                now = now
            ),
            morph_process = shift_prune__scope_morph_process(
                store = store,
                conn = conn,
                tables = tables,
                store_path = store_path,
                target_ids = target_ids,
                dry_run = dry_run,
                cutoff = cutoff,
                active = active,
                now = now
            ),
            untracked_files = shift_prune__scope_untracked_files(
                conn = conn,
                tables = tables,
                store_path = store_path,
                target = target,
                dry_run = dry_run,
                cutoff = cutoff,
                active = active,
                get_protected_paths = get_protected_paths
            ),
            extracts = shift_prune__scope_extracts(
                store = store,
                conn = conn,
                tables = tables,
                store_path = store_path,
                target_ids = target_ids,
                dry_run = dry_run,
                cutoff = cutoff,
                active = active,
                now = now
            )
        )
        dt_i <- res$items
        if (identical(sc, "shared_acquisitions") && nrow(dt_i)) {
            scheduled_sa_paths <- state__chr_nonempty(dt_i[["path"]])
        }
        skipped_active <- skipped_active + as.integer(res$skipped_active)
        item_list[[i]] <- dt_i
        sizes <- suppressWarnings(as.numeric(dt_i[["size"]]))
        sizes[is.na(sizes)] <- 0
        pruned_flag <- dt_i[["pruned"]] %in% TRUE
        summary_rows[[i]] <- data.table::data.table(
            scope = sc,
            items = as.integer(nrow(dt_i)),
            bytes = as.numeric(sum(sizes)),
            pruned_items = as.integer(sum(pruned_flag)),
            pruned_bytes = as.numeric(sum(sizes[pruned_flag]))
        )
    }

    compacted <- FALSE
    if (!isTRUE(dry_run) && isTRUE(compact) && !is.null(store)) {
        store__with_store_lock(store, {
            ddb_exec(store__conn(store), "CHECKPOINT")
        })
        compacted <- TRUE
    }

    db_bytes_after <- if (file.exists(db_path)) {
        as.numeric(file.info(db_path, extra_cols = FALSE)$size)
    } else {
        NA_real_
    }

    items <- data.table::rbindlist(item_list, use.names = TRUE, fill = TRUE)
    if (!nrow(items)) {
        items <- shift_prune__empty_items()
    }
    summary <- data.table::rbindlist(
        summary_rows,
        use.names = TRUE,
        fill = TRUE
    )

    out <- list(
        store_path = store_path,
        target = target$label,
        scope = scope,
        dry_run = isTRUE(dry_run),
        older_than = cutoff,
        compacted = compacted,
        skipped_active = skipped_active,
        db_bytes_before = db_bytes_before,
        db_bytes_after = db_bytes_after,
        summary = summary[],
        items = items[]
    )
    class(out) <- c("shift_prune_result", "list")
    out
}
# }}}

#' @rdname shift_prune
#' @param ... Unused; present for S3 method compatibility.
#' @exportS3Method print shift_prune_result
# print.shift_prune_result {{{
print.shift_prune_result <- function(x, ...) {
    mode_label <- if (isTRUE(x$dry_run)) "dry-run" else "applied"
    cat(sprintf(
        "<shift_prune_result> [%s] (%s)\n",
        mode_label,
        x$target
    ))
    cat(sprintf("Store: %s\n", x$store_path))
    cat(sprintf(
        "Compacted: %s | Skipped active: %d\n",
        if (isTRUE(x$compacted)) "TRUE" else "FALSE",
        as.integer(x$skipped_active)
    ))
    if (is.data.frame(x$summary) && nrow(x$summary)) {
        print(x$summary, row.names = FALSE)
    }
    invisible(x)
}
# }}}

# Return a zero-row typed item manifest shared across all prune scopes.
# shift_prune__empty_items {{{
shift_prune__empty_items <- function() {
    data.table::data.table(
        scope = character(),
        action = character(),
        path = character(),
        relative_path = character(),
        id = character(),
        artifact_id = character(),
        size = numeric(),
        pruned = logical(),
        dry_run = logical()
    )
}
# }}}

# Parse numeric seconds, difftime, POSIXt, or strict duration/ISO strings into
# a UTC POSIXct mtime cutoff, failing clearly on unrecognized or out-of-range
# values.
# shift_prune__parse_cutoff {{{
shift_prune__parse_cutoff <- function(older_than = NULL) {
    if (is.null(older_than)) {
        return(NULL)
    }
    if (inherits(older_than, "POSIXt")) {
        if (length(older_than) != 1L || is.na(older_than)) {
            cli::cli_abort("`older_than` must be a non-missing timestamp.")
        }
        # Convert to POSIXct before changing the display timezone so POSIXlt
        # instances in non-UTC timezones keep their exact physical instant.
        ct <- as.POSIXct(older_than)
        attr(ct, "tzone") <- "UTC"
        return(ct)
    }
    if (inherits(older_than, "difftime")) {
        if (length(older_than) != 1L) {
            cli::cli_abort("`older_than` difftime must have length 1.")
        }
        secs <- as.numeric(older_than, units = "secs")
        if (!is.finite(secs) || secs < 0) {
            cli::cli_abort("`older_than` difftime must be finite and >= 0.")
        }
        return(as.POSIXct(Sys.time() - secs, tz = "UTC"))
    }
    if (is.numeric(older_than)) {
        checkmate::assert_number(older_than, lower = 0, finite = TRUE)
        return(as.POSIXct(Sys.time() - older_than, tz = "UTC"))
    }
    if (is.character(older_than) && length(older_than) == 1L) {
        txt <- trimws(older_than)
        if (!nzchar(txt) || is.na(txt)) {
            cli::cli_abort("`older_than` must not be empty or NA.")
        }
        if (grepl("^[0-9]+(\\.[0-9]+)?$", txt)) {
            secs <- as.numeric(txt)
            return(as.POSIXct(Sys.time() - secs, tz = "UTC"))
        }
        low <- tolower(txt)
        dur <- regmatches(
            low,
            regexec("^([0-9]+(?:\\.[0-9]+)?)([smhd])$", low)
        )[[1L]]
        if (length(dur) == 3L) {
            mult <- switch(
                dur[[3L]],
                s = 1,
                m = 60,
                h = 3600,
                d = 86400
            )
            secs <- as.numeric(dur[[2L]]) * mult
            return(as.POSIXct(Sys.time() - secs, tz = "UTC"))
        }
        date_m <- regmatches(
            txt,
            regexec("^([0-9]{4})-([0-9]{2})-([0-9]{2})$", txt)
        )[[1L]]
        if (length(date_m) == 4L) {
            ct <- as.POSIXct(strptime(txt, "%Y-%m-%d", tz = "UTC"), tz = "UTC")
            if (
                !is.na(ct) &&
                    identical(format(ct, "%Y-%m-%d", tz = "UTC"), txt)
            ) {
                return(ct)
            }
            cli::cli_abort(
                "Invalid `older_than` specification: {.val {older_than}}."
            )
        }
        dt_re <- paste0(
            "^([0-9]{4})-([0-9]{2})-([0-9]{2})[T ]",
            "([0-9]{2}):([0-9]{2}):([0-9]{2})",
            "(?:\\.([0-9]+))?",
            "(Z|z|([+-])([0-9]{2}):?([0-9]{2}))?$"
        )
        dt_m <- regmatches(txt, regexec(dt_re, txt))[[1L]]
        if (length(dt_m) >= 7L) {
            mo <- as.integer(dt_m[[3L]])
            dy <- as.integer(dt_m[[4L]])
            hr <- as.integer(dt_m[[5L]])
            mn <- as.integer(dt_m[[6L]])
            sc <- as.integer(dt_m[[7L]])
            valid_fields <- mo >= 1L &&
                mo <= 12L &&
                dy >= 1L &&
                dy <= 31L &&
                hr >= 0L &&
                hr <= 23L &&
                mn >= 0L &&
                mn <= 59L &&
                sc >= 0L &&
                sc <= 59L
            if (valid_fields) {
                base_str <- sprintf(
                    "%s-%s-%s %s:%s:%s",
                    dt_m[[2L]],
                    dt_m[[3L]],
                    dt_m[[4L]],
                    dt_m[[5L]],
                    dt_m[[6L]],
                    dt_m[[7L]]
                )
                base <- as.POSIXct(
                    strptime(base_str, "%Y-%m-%d %H:%M:%S", tz = "UTC"),
                    tz = "UTC"
                )
                if (
                    !is.na(base) &&
                        identical(
                            format(base, "%Y-%m-%d %H:%M:%S", tz = "UTC"),
                            base_str
                        )
                ) {
                    frac <- if (length(dt_m) >= 8L && nzchar(dt_m[[8L]])) {
                        as.numeric(paste0("0.", dt_m[[8L]]))
                    } else {
                        0
                    }
                    offset_secs <- 0
                    tz_tok <- if (length(dt_m) >= 9L) dt_m[[9L]] else ""
                    if (nzchar(tz_tok) && !tolower(tz_tok) %in% "z") {
                        oh <- as.integer(dt_m[[11L]])
                        om <- as.integer(dt_m[[12L]])
                        if (oh > 23L || om > 59L) {
                            cli::cli_abort(
                                "Invalid `older_than` specification: {.val {older_than}}."
                            )
                        }
                        sign_val <- if (identical(dt_m[[10L]], "-")) -1 else 1
                        offset_secs <- sign_val * (oh * 3600 + om * 60)
                    }
                    return(as.POSIXct(
                        base + frac - offset_secs,
                        tz = "UTC"
                    ))
                }
            }
        }
        cli::cli_abort(
            "Invalid `older_than` specification: {.val {older_than}}."
        )
    }
    cli::cli_abort(
        "`older_than` must be NULL, numeric seconds, difftime, POSIXt, or a duration/ISO string."
    )
}
# }}}

# Assert that a read-only DuckDB manifest connection belongs to schema 3.0.0
# without running DDL repairs or creating missing directories.
# shift_prune__assert_schema_v3 {{{
shift_prune__assert_schema_v3 <- function(conn, store_path) {
    tables <- ddb_list_tables(conn)
    if (!"store_meta" %in% tables) {
        cli::cli_abort(
            "Store manifest at {.path {store_path}} is missing {.field store_meta} (expected schema {.val {STORE_SCHEMA_VERSION}})."
        )
    }
    row <- store_catalog__read_where(
        conn,
        "store_meta",
        list(key = "schema_version")
    )
    current <- if (nrow(row)) {
        state__chr1(row[["value"]][[1L]])
    } else {
        NA_character_
    }
    if (is.na(current) || !identical(current, STORE_SCHEMA_VERSION)) {
        shown <- if (is.na(current) || !nzchar(current)) "unknown" else current
        cli::cli_abort(c(
            "Store schema version {.val {shown}} at {.path {store_path}} does not match the required version {.val {STORE_SCHEMA_VERSION}}.",
            "i" = store__reset_command(store_path)
        ))
    }
    invisible(TRUE)
}
# }}}

# Build a lightweight read-only store adapter exposing the private fields used by
# store catalog and storage-report helpers during dry_run = TRUE.
# shift_prune__ro_private {{{
shift_prune__ro_private <- function(conn, store_path) {
    dl_dir <- file.path(store_path, "downloads")
    tmp_dl_dir <- file.path(store_path, "tmp", "downloads")
    list(
        conn = conn,
        store_path = store_path,
        download_dir = dl_dir,
        tmp_download_dir = tmp_dl_dir,
        read_table = function(table) {
            data.table::as.data.table(ddb_read_table(conn, table))
        }
    )
}
# }}}

# Read a JSON sidecar non-mutatingly without creating lock directories during
# dry-run or read-only inspection, failing closed when an active lock is held
# or the file exists on disk but cannot be parsed.
# shift_prune__read_json_snapshot {{{
shift_prune__read_json_snapshot <- function(path, simplifyVector = TRUE) {
    lk <- state__lock_path(path)
    if (dir.exists(lk) && !isTRUE(state__lock_stale(lk))) {
        return(list(present = TRUE, ok = FALSE, locked = TRUE, data = NULL))
    }
    if (!file.exists(path)) {
        return(list(present = FALSE, ok = TRUE, locked = FALSE, data = NULL))
    }
    res <- tryCatch(
        jsonlite::read_json(path, simplifyVector = simplifyVector),
        error = identity
    )
    if (inherits(res, "error")) {
        Sys.sleep(0.05)
        if (dir.exists(lk) && !isTRUE(state__lock_stale(lk))) {
            return(list(
                present = TRUE,
                ok = FALSE,
                locked = TRUE,
                data = NULL
            ))
        }
        if (!file.exists(path)) {
            return(list(
                present = FALSE,
                ok = TRUE,
                locked = FALSE,
                data = NULL
            ))
        }
        res <- tryCatch(
            jsonlite::read_json(path, simplifyVector = simplifyVector),
            error = identity
        )
    }
    if (inherits(res, "error")) {
        return(list(present = TRUE, ok = FALSE, locked = FALSE, data = NULL))
    }
    list(present = TRUE, ok = TRUE, locked = FALSE, data = res)
}
# }}}

# Read batch-job.json without acquiring or creating lock directories while
# preserving dead-PID and cancel-file status reconciliation.
# shift_prune__batch_job_snapshot {{{
shift_prune__batch_job_snapshot <- function(batch_dir) {
    snap <- shift_prune__read_json_snapshot(file.path(
        batch_dir,
        "batch-job.json"
    ))
    if (!isTRUE(snap$present)) {
        return(NULL)
    }
    if (!isTRUE(snap$ok) || !is.list(snap$data)) {
        return(list(status = "running", .unreadable = TRUE))
    }
    job <- snap$data
    st <- state__chr1(job$status)
    if (is.na(st) || !nzchar(st)) {
        return(list(status = "running", .unreadable = TRUE))
    }
    if (st %in% STATE_ACTIVE_STATUSES) {
        alive <- if (is.null(job$pid) || is.na(job$pid)) {
            started <- suppressWarnings(as.numeric(job$started))
            !is.na(started) && (as.numeric(Sys.time()) - started < 60)
        } else {
            state__pid_alive(job$pid)
        }
        if (!alive) {
            job$status <- "failed"
        } else if (
            !is.null(job$id) &&
                !is.na(state__chr1(job$id)) &&
                file.exists(file.path(
                    batch_dir,
                    paste0(job$id, ".cancel.json")
                ))
        ) {
            job$status <- "stopping"
        }
    }
    job
}
# }}}

# Read batch-receipt.json non-mutatingly from a single batch directory and
# summarize active coordinator/child states, run IDs, and unreadable state.
# shift_prune__batch_receipt_info {{{
shift_prune__batch_receipt_info <- function(batch_dir, batch_id) {
    snap <- shift_prune__read_json_snapshot(
        file.path(batch_dir, "batch-receipt.json"),
        simplifyVector = FALSE
    )
    if (!isTRUE(snap$present)) {
        return(list(
            receipt = NULL,
            active = FALSE,
            run_ids = character(),
            unreadable = FALSE
        ))
    }
    if (!isTRUE(snap$ok) || !is.list(snap$data) || is.null(names(snap$data))) {
        return(list(
            receipt = NULL,
            active = TRUE,
            run_ids = character(),
            unreadable = TRUE
        ))
    }
    receipt <- tryCatch(
        shift_batch__receipt_from_json(snap$data),
        error = identity
    )
    if (inherits(receipt, "error") || !is.list(receipt)) {
        receipt <- snap$data
    }
    top_status <- tryCatch(
        state__chr1(receipt$status),
        error = function(e) NA_character_
    )
    if (
        (is.na(top_status) || !nzchar(top_status)) &&
            !"children" %in% names(receipt)
    ) {
        return(list(
            receipt = NULL,
            active = TRUE,
            run_ids = character(),
            unreadable = TRUE
        ))
    }
    top_active <- isTRUE(top_status %in% STATE_ACTIVE_STATUSES)
    children <- receipt$children
    child_active <- FALSE
    child_rids <- character()
    if (is.list(children) && !is.data.frame(children) && length(children)) {
        statuses <- vapply(
            children,
            function(ch) {
                if (is.list(ch)) state__chr1(ch$status) else NA_character_
            },
            character(1L),
            USE.NAMES = FALSE
        )
        child_active <- any(statuses %in% STATE_ACTIVE_STATUSES)
        child_rids <- state__chr_nonempty(vapply(
            children,
            function(ch) {
                if (is.list(ch)) state__chr1(ch$run_id) else NA_character_
            },
            character(1L),
            USE.NAMES = FALSE
        ))
    } else if (is.data.frame(children) && nrow(children)) {
        if ("status" %in% names(children)) {
            child_active <- any(children[["status"]] %in% STATE_ACTIVE_STATUSES)
        }
        if ("run_id" %in% names(children)) {
            child_rids <- state__chr_nonempty(children[["run_id"]])
        }
    }
    list(
        receipt = receipt,
        active = top_active || child_active,
        run_ids = collapse::funique(child_rids, sort = FALSE),
        unreadable = FALSE
    )
}
# }}}

# Open a validated store handle for pruning after enforcing existing v3 manifest
# schema in read-only mode first so empty/invalid DBs are never initialized on apply.
# shift_prune__open_store_target {{{
shift_prune__open_store_target <- function(store_path, dry_run = TRUE) {
    db_path <- file.path(store_path, "manifest.duckdb")
    conn <- ddb_connect(db_path, read_only = TRUE)
    handoff <- FALSE
    on.exit(
        if (!handoff) {
            try(ddb_disconnect(conn, shutdown = TRUE), silent = TRUE)
        },
        add = TRUE
    )
    shift_prune__assert_schema_v3(conn, store_path)
    if (isTRUE(dry_run)) {
        handoff <- TRUE
        return(list(
            store = NULL,
            conn = conn,
            close_store = FALSE,
            close_conn = TRUE
        ))
    }
    try(ddb_disconnect(conn, shutdown = TRUE), silent = TRUE)
    handoff <- TRUE
    store <- EsgStore$new(store_path, create = FALSE)
    list(
        store = store,
        conn = store__conn(store),
        close_store = TRUE,
        close_conn = FALSE
    )
}
# }}}

# Resolve NULL, store path, EsgStore, ShiftRun, or ShiftBatch into a target
# descriptor without creating missing stores or mutating on dry_run = TRUE.
# shift_prune__resolve_target {{{
shift_prune__resolve_target <- function(x = NULL, dry_run = TRUE) {
    if (is.null(x)) {
        path <- shift_path__canonical_workflow_path(esg_store_dir(init = FALSE))
        if (
            !dir.exists(path) ||
                !file.exists(file.path(path, "manifest.duckdb"))
        ) {
            cli::cli_abort(
                "No existing store manifest was found at {.path {path}}."
            )
        }
        opened <- shift_prune__open_store_target(path, dry_run = dry_run)
        return(c(
            list(
                mode = "store",
                label = "store",
                store_path = path,
                run_ids = character(),
                batch_id = NULL,
                batch_dir = NULL
            ),
            opened
        ))
    }
    if (is.character(x) && length(x) == 1L) {
        checkmate::assert_string(x, min.chars = 1L)
        path <- shift_path__canonical_workflow_path(x)
        if (
            !dir.exists(path) ||
                !file.exists(file.path(path, "manifest.duckdb"))
        ) {
            cli::cli_abort(
                "No existing store manifest was found at {.path {path}}."
            )
        }
        opened <- shift_prune__open_store_target(path, dry_run = dry_run)
        return(c(
            list(
                mode = "store",
                label = paste0("store:", basename(path)),
                store_path = path,
                run_ids = character(),
                batch_id = NULL,
                batch_dir = NULL
            ),
            opened
        ))
    }
    if (inherits(x, "EsgStore")) {
        conn <- store__conn(x)
        return(list(
            mode = "store",
            label = paste0("store:", basename(x$path)),
            store_path = x$path,
            store = x,
            conn = conn,
            close_store = FALSE,
            close_conn = FALSE,
            run_ids = character(),
            batch_id = NULL,
            batch_dir = NULL
        ))
    }
    if (S7::S7_inherits(x, ShiftRun)) {
        store_path <- state__chr1(x@store_path)
        if (
            is.na(store_path) ||
                !nzchar(store_path) ||
                !file.exists(file.path(store_path, "manifest.duckdb"))
        ) {
            cli::cli_abort(
                "Cannot open store manifest for ShiftRun at {.path {store_path}}."
            )
        }
        rid <- state__chr1(x@ids$run_id)
        opened <- shift_prune__open_store_target(store_path, dry_run = dry_run)
        return(c(
            list(
                mode = "run",
                label = paste0("run:", rid),
                store_path = store_path,
                run_ids = state__chr_nonempty(rid),
                batch_id = NULL,
                batch_dir = NULL
            ),
            opened
        ))
    }
    if (S7::S7_inherits(x, ShiftBatch)) {
        batch_dir <- normalizePath(
            path.expand(x@store_path),
            winslash = "/",
            mustWork = FALSE
        )
        store_path <- shift_batch__root_from_batch_dir(
            batch_dir,
            fallback = NA_character_
        )
        if (
            is.null(store_path) ||
                is.na(store_path) ||
                !nzchar(store_path) ||
                !file.exists(file.path(store_path, "manifest.duckdb"))
        ) {
            cli::cli_abort(
                "Cannot open unified root store for ShiftBatch at {.path {store_path}}."
            )
        }
        batch_id <- state__chr1(x@ids$batch_id)
        children <- shift_stage__coalesce(x@meta$children, list())
        mem_rids <- state__chr_nonempty(vapply(
            children,
            function(ch) {
                if (S7::S7_inherits(ch, ShiftRun)) {
                    state__chr1(ch@ids$run_id)
                } else {
                    NA_character_
                }
            },
            character(1L),
            USE.NAMES = FALSE
        ))
        # Recover child run IDs persisted by the coordinator in case the caller
        # holds an in-memory ShiftBatch handle from before child execution finished.
        rcpt <- shift_prune__batch_receipt_info(batch_dir, batch_id)
        child_rids <- collapse::funique(
            c(mem_rids, rcpt$run_ids),
            sort = FALSE
        )
        opened <- shift_prune__open_store_target(store_path, dry_run = dry_run)
        return(c(
            list(
                mode = "batch",
                label = paste0("batch:", batch_id),
                store_path = store_path,
                run_ids = child_rids,
                batch_id = batch_id,
                batch_dir = batch_dir
            ),
            opened
        ))
    }
    cli::cli_abort(
        "`x` must be NULL, a store path, an EsgStore, a ShiftRun, or a ShiftBatch."
    )
}
# }}}

# Collect and deduplicate plan_ids_json and reference_plan_ids_json across a
# table of shift_run rows without iterative vector growth.
# shift_prune__collect_run_plans {{{
shift_prune__collect_run_plans <- function(runs) {
    if (!is.data.frame(runs) || !nrow(runs)) {
        return(character())
    }
    has_p <- "plan_ids_json" %in% names(runs)
    has_rp <- "reference_plan_ids_json" %in% names(runs)
    if (!has_p && !has_rp) {
        return(character())
    }
    p1 <- if (has_p) {
        lapply(runs[["plan_ids_json"]], shift_run__decode_id_json)
    } else {
        list()
    }
    p2 <- if (has_rp) {
        lapply(runs[["reference_plan_ids_json"]], shift_run__decode_id_json)
    } else {
        list()
    }
    collapse::funique(
        state__chr_nonempty(unlist(c(p1, p2), use.names = FALSE)),
        sort = FALSE
    )
}
# }}}

# Stat candidate file paths once and return existence, cutoff, size, and mtime.
# shift_prune__stat_filter {{{
shift_prune__stat_filter <- function(paths, cutoff = NULL) {
    n <- length(paths)
    if (!n) {
        return(list(
            exists = logical(),
            keep = logical(),
            size = numeric(),
            mtime = as.POSIXct(character(), tz = "UTC")
        ))
    }
    info <- file.info(paths, extra_cols = FALSE)
    exists_ok <- !is.na(info$isdir) & !info$isdir
    mt <- as.POSIXct(info$mtime, tz = "UTC")
    keep_cut <- if (is.null(cutoff)) {
        exists_ok
    } else {
        exists_ok & !is.na(mt) & mt <= cutoff
    }
    list(
        exists = exists_ok,
        keep = keep_cut,
        size = as.numeric(info$size),
        mtime = mt
    )
}
# }}}

# Verify that a managed store subdirectory resolves to its exact expected
# canonical location under store_path (rejecting symlink redirections).
# shift_prune__managed_root_ok {{{
shift_prune__managed_root_ok <- function(root_dir, store_path, expected_rel) {
    if (!dir.exists(root_dir) || !dir.exists(store_path)) {
        return(FALSE)
    }
    store_norm <- sub(
        "/+$",
        "",
        normalizePath(store_path, winslash = "/", mustWork = TRUE)
    )
    root_norm <- sub(
        "/+$",
        "",
        normalizePath(root_dir, winslash = "/", mustWork = TRUE)
    )
    rel <- sub("^/+|/+$", "", as.character(expected_rel[[1L]]))
    identical(root_norm, paste0(store_norm, "/", rel))
}
# }}}

# Normalize parent directories while keeping each leaf entry name intact so
# symlink entries can be reported and unlinked separately from their targets.
# shift_prune__entry_paths {{{
shift_prune__entry_paths <- function(paths) {
    if (!length(paths)) {
        return(character())
    }
    parents <- normalizePath(dirname(paths), winslash = "/", mustWork = FALSE)
    file.path(sub("/+$", "", parents), basename(paths))
}
# }}}

# Verify that candidate paths resolve strictly inside a managed directory and
# optional canonical store root so symlinked directories never escape.
# shift_prune__path_in_subtree {{{
shift_prune__path_in_subtree <- function(
    paths,
    root_dir,
    store_path = NULL,
    expected_rel = NULL
) {
    if (!length(paths) || !dir.exists(root_dir)) {
        return(rep.int(FALSE, length(paths)))
    }
    if (!is.null(expected_rel)) {
        if (
            is.null(store_path) ||
                !isTRUE(shift_prune__managed_root_ok(
                    root_dir,
                    store_path,
                    expected_rel
                ))
        ) {
            return(rep.int(FALSE, length(paths)))
        }
    }
    root_norm <- normalizePath(root_dir, winslash = "/", mustWork = TRUE)
    root_prefix <- paste0(sub("/+$", "", root_norm), "/")
    store_prefix <- NULL
    if (!is.null(store_path)) {
        if (!dir.exists(store_path)) {
            return(rep.int(FALSE, length(paths)))
        }
        store_norm <- normalizePath(store_path, winslash = "/", mustWork = TRUE)
        store_prefix <- paste0(sub("/+$", "", store_norm), "/")
        if (
            !identical(root_norm, store_norm) &&
                !startsWith(root_norm, store_prefix)
        ) {
            return(rep.int(FALSE, length(paths)))
        }
    }
    p_norm <- normalizePath(paths, winslash = "/", mustWork = FALSE)
    ok <- !is.na(p_norm) & startsWith(p_norm, root_prefix)
    if (!is.null(store_prefix)) {
        ok <- ok & startsWith(p_norm, store_prefix)
    }
    ok
}
# }}}

# Remove empty directories within store_path without descending into siblings or
# expanding globs.
# shift_prune__remove_empty_dirs {{{
shift_prune__remove_empty_dirs <- function(dirs, store_path = NULL) {
    dirs <- collapse::funique(state__chr_nonempty(dirs), sort = FALSE)
    for (d in dirs) {
        if (
            !is.null(store_path) &&
                !isTRUE(shift_prune__path_in_subtree(d, store_path))
        ) {
            next
        }
        if (
            dir.exists(d) &&
                !length(list.files(d, all.files = TRUE, no.. = TRUE))
        ) {
            unlink(d, recursive = TRUE, force = TRUE, expand = FALSE)
        }
    }
    invisible(TRUE)
}
# }}}

# Detect live download jobs or queued/downloading tasks in the standalone
# downloader manifest in read-only mode so store-wide cleanup protects .part files.
# shift_prune__has_active_downloads {{{
shift_prune__has_active_downloads <- function(store_path) {
    dl_db <- file.path(
        store_path,
        "downloads",
        "_downloader",
        "manifest.duckdb"
    )
    if (!file.exists(dl_db)) {
        return(FALSE)
    }
    tryCatch(
        {
            dl_conn <- ddb_connect(dl_db, read_only = TRUE)
            on.exit(
                try(ddb_disconnect(dl_conn, shutdown = TRUE), silent = TRUE),
                add = TRUE
            )
            dl_tables <- ddb_list_tables(dl_conn)
            if ("download_job" %in% dl_tables) {
                act_jobs <- store_catalog__read_where(
                    dl_conn,
                    "download_job",
                    list(status = STATE_ACTIVE_STATUSES)
                )
                if (nrow(act_jobs)) {
                    return(TRUE)
                }
            }
            if ("download_task" %in% dl_tables) {
                act_tasks <- store_catalog__read_where(
                    dl_conn,
                    "download_task",
                    list(status = STATE_DOWNLOAD_ACTIVE_STATUSES)
                )
                if (nrow(act_tasks)) {
                    return(TRUE)
                }
            }
            FALSE
        },
        error = function(e) {
            # A live writer holding an exclusive DuckDB lock on the downloader
            # manifest indicates active download state.
            TRUE
        }
    )
}
# }}}

# Return normalized target paths for completed, skipped, or in-flight
# downloader tasks awaiting store$sync_downloads() so untracked_files pruning
# never deletes pending synced downloads. Returns NULL if the downloader manifest
# is locked or unreadable so callers can fail closed.
# shift_prune__downloader_target_paths {{{
shift_prune__downloader_target_paths <- function(store_path) {
    dl_db <- file.path(
        store_path,
        "downloads",
        "_downloader",
        "manifest.duckdb"
    )
    if (!file.exists(dl_db)) {
        return(character())
    }
    tryCatch(
        {
            dl_conn <- ddb_connect(dl_db, read_only = TRUE)
            on.exit(
                try(ddb_disconnect(dl_conn, shutdown = TRUE), silent = TRUE),
                add = TRUE
            )
            dl_tables <- ddb_list_tables(dl_conn)
            if (!"download_task" %in% dl_tables) {
                return(character())
            }
            dl_tasks <- store_catalog__read_where(
                dl_conn,
                "download_task",
                list(
                    status = collapse::funique(c(
                        "done",
                        "skipped",
                        STATE_DOWNLOAD_ACTIVE_STATUSES
                    ))
                )
            )
            if (!nrow(dl_tasks) || !"target_path" %in% names(dl_tasks)) {
                return(character())
            }
            raw_paths <- state__chr_nonempty(dl_tasks[["target_path"]])
            if (!length(raw_paths)) {
                return(character())
            }
            abs_paths <- vapply(
                raw_paths,
                store_abs_path,
                character(1L),
                root = store_path,
                USE.NAMES = FALSE
            )
            collapse::funique(
                normalizePath(abs_paths, winslash = "/", mustWork = FALSE),
                sort = FALSE
            )
        },
        error = function(e) NULL
    )
}
# }}}

# Extract output_id and morph_id references carried inside a persisted stage
# envelope (input_stage_json or output_stage_json).
# shift_prune__decode_stage_refs {{{
shift_prune__decode_stage_refs <- function(raw) {
    empty <- list(
        stage = NA_character_,
        morph_id = character(),
        output_ids = character(),
        paths = character()
    )
    if (is.na(raw) || !nzchar(raw)) {
        return(empty)
    }
    env <- tryCatch(
        shift_run_store__decode_json(raw, default = NULL, strict = FALSE),
        error = function(e) NULL
    )
    if (!is.list(env)) {
        return(empty)
    }
    meta <- shift_stage__coalesce(env$meta, list())
    morphed_ids <- if (is.list(meta$morphed) && is.list(meta$morphed$ids)) {
        meta$morphed$ids
    } else {
        list()
    }
    env_ids <- if (is.list(env$ids)) env$ids else list()
    exp_oids <- if (is.list(meta$exports) && !is.null(meta$exports$output_id)) {
        shift_persist__chr_vec(meta$exports$output_id)
    } else {
        character()
    }
    list(
        stage = state__chr1(env$stage),
        morph_id = state__chr_nonempty(c(
            env_ids$morph_id,
            morphed_ids$morph_id
        )),
        output_ids = state__chr_nonempty(c(
            shift_persist__chr_vec(env_ids$output_id),
            shift_persist__chr_vec(meta$output_ids),
            exp_oids
        )),
        paths = shift_persist__chr_vec(meta$paths)
    )
}
# }}}

# Collect active runs, batches, morphs, outputs, extraction plans, active
# download jobs, and continuable/resumable morphs and exports using SQL-pushed
# status filters and sidecar files without mutating the store.
# shift_prune__active_state {{{
shift_prune__active_state <- function(
    conn,
    tables,
    store_path,
    target = NULL
) {
    run_chunks <- vector("list", 6L)
    morph_chunks <- vector("list", 6L)
    plan_chunks <- vector("list", 4L)
    out_chunks <- vector("list", 3L)
    wait_unwritten_morph_chunks <- vector("list", 2L)
    res_write_chunks <- vector("list", 3L)
    res_out_chunks <- vector("list", 2L)
    res_exp_morph_chunks <- vector("list", 2L)
    active_placeholders <- FALSE
    active_batch_unknown <- FALSE

    if ("shift_run" %in% tables) {
        act_r <- store_catalog__read_where(
            conn,
            "shift_run",
            list(status = STATE_ACTIVE_STATUSES)
        )
        if (nrow(act_r)) {
            run_chunks[[1L]] <- state__chr_nonempty(act_r[["run_id"]])
            morph_chunks[[1L]] <- state__chr_nonempty(act_r[["morph_id"]])
            plan_chunks[[1L]] <- shift_prune__collect_run_plans(act_r)
        }
        wait_r <- store_catalog__read_where(
            conn,
            "shift_run",
            list(status = "waiting")
        )
        if (nrow(wait_r)) {
            stage_w <- if ("current_stage" %in% names(wait_r)) {
                as.character(wait_r[["current_stage"]])
            } else {
                rep.int(NA_character_, nrow(wait_r))
            }
            task_w <- if ("task" %in% names(wait_r)) {
                as.character(wait_r[["task"]])
            } else {
                rep.int(NA_character_, nrow(wait_r))
            }
            is_unwritten_wait <- !(stage_w %in% c("write_epw", "export_epw")) &
                !(is.na(stage_w) & (task_w %in% c("write_epw", "export_epw")))
            if (any(is_unwritten_wait)) {
                wait_unwritten_morph_chunks[[1L]] <- state__chr_nonempty(
                    wait_r[["morph_id"]][is_unwritten_wait]
                )
                unwritten_na_rids <- collapse::funique(
                    state__chr_nonempty(wait_r[["run_id"]][
                        is_unwritten_wait &
                            (is.na(wait_r[["morph_id"]]) |
                                !nzchar(wait_r[["morph_id"]]))
                    ]),
                    sort = FALSE
                )
                if (length(unwritten_na_rids) && "shift_run_step" %in% tables) {
                    wait_steps <- store_catalog__read_in(
                        conn,
                        "shift_run_step",
                        "run_id",
                        unwritten_na_rids
                    )
                    if (nrow(wait_steps)) {
                        json_cols <- intersect(
                            c("output_stage_json", "input_stage_json"),
                            names(wait_steps)
                        )
                        if (length(json_cols)) {
                            wait_step_mids <- unlist(
                                lapply(json_cols, function(col) {
                                    lapply(
                                        wait_steps[[col]],
                                        function(raw) {
                                            shift_prune__decode_stage_refs(
                                                raw
                                            )$morph_id
                                        }
                                    )
                                }),
                                use.names = FALSE
                            )
                            wait_unwritten_morph_chunks[[
                                2L
                            ]] <- state__chr_nonempty(wait_step_mids)
                        }
                    }
                }
            }
        }
        res_r <- store_catalog__read_where(
            conn,
            "shift_run",
            list(status = c("failed", "partial", "cancelled"))
        )
        if (nrow(res_r)) {
            task_r <- if ("task" %in% names(res_r)) {
                as.character(res_r[["task"]])
            } else {
                rep.int(NA_character_, nrow(res_r))
            }
            stage_r <- if ("current_stage" %in% names(res_r)) {
                as.character(res_r[["current_stage"]])
            } else {
                rep.int(NA_character_, nrow(res_r))
            }
            is_exp_run <- (task_r %in% "export_epw") |
                (stage_r %in% "export_epw")
            if (any(!is_exp_run)) {
                res_write_chunks[[1L]] <- state__chr_nonempty(
                    res_r[["morph_id"]][!is_exp_run]
                )
            }
            if (any(is_exp_run)) {
                exp_r <- res_r[is_exp_run]
                exp_rids <- collapse::funique(
                    state__chr_nonempty(exp_r[["run_id"]]),
                    sort = FALSE
                )
                rids_with_case_oid <- character()
                if (length(exp_rids) && "shift_run_case" %in% tables) {
                    exp_cases <- store_catalog__read_in(
                        conn,
                        "shift_run_case",
                        "run_id",
                        exp_rids
                    )
                    if (nrow(exp_cases) && "output_id" %in% names(exp_cases)) {
                        has_oid <- !is.na(exp_cases[["output_id"]]) &
                            nzchar(exp_cases[["output_id"]])
                        if (any(has_oid)) {
                            res_out_chunks[[1L]] <- state__chr_nonempty(
                                exp_cases[["output_id"]][has_oid]
                            )
                            rids_with_case_oid <- collapse::funique(
                                state__chr_nonempty(
                                    exp_cases[["run_id"]][has_oid]
                                ),
                                sort = FALSE
                            )
                        }
                    }
                }
                missing_exp_r <- exp_r[
                    !(as.character(exp_r[["run_id"]]) %in% rids_with_case_oid)
                ]
                if (nrow(missing_exp_r)) {
                    res_exp_morph_chunks[[1L]] <- state__chr_nonempty(
                        missing_exp_r[["morph_id"]]
                    )
                }
            }
        }
    }
    if ("shift_run_job" %in% tables) {
        act_j <- store_catalog__read_where(
            conn,
            "shift_run_job",
            list(status = STATE_ACTIVE_STATUSES)
        )
        if (nrow(act_j)) {
            run_chunks[[2L]] <- state__chr_nonempty(act_j[["run_id"]])
        }
    }
    if ("shift_run_step" %in% tables) {
        act_s <- store_catalog__read_where(
            conn,
            "shift_run_step",
            list(status = STATE_ACTIVE_STATUSES)
        )
        if (nrow(act_s)) {
            run_chunks[[3L]] <- state__chr_nonempty(act_s[["run_id"]])
            if ("input_stage_json" %in% names(act_s)) {
                act_refs <- lapply(
                    act_s[["input_stage_json"]],
                    shift_prune__decode_stage_refs
                )
                morph_chunks[[6L]] <- state__chr_nonempty(unlist(
                    lapply(act_refs, function(r) r$morph_id),
                    use.names = FALSE
                ))
                out_chunks[[3L]] <- state__chr_nonempty(unlist(
                    lapply(act_refs, function(r) r$output_ids),
                    use.names = FALSE
                ))
            }
        }
        res_s <- store_catalog__read_where(
            conn,
            "shift_run_step",
            list(status = c("waiting", "failed", "partial", "cancelled")),
            extra_where = "resumable IS TRUE"
        )
        # Ignore superseded failed steps once their run completes or advances
        # to a newer step, matching shift_job__resume_one().
        if (nrow(res_s)) {
            cand_rids <- collapse::funique(
                state__chr_nonempty(res_s[["run_id"]]),
                sort = FALSE
            )
            if (length(cand_rids) && "shift_run" %in% tables) {
                cand_runs <- store_catalog__read_in(
                    conn,
                    "shift_run",
                    "run_id",
                    cand_rids
                )
                if (nrow(cand_runs)) {
                    skip_rids <- state__chr_nonempty(cand_runs[["run_id"]][
                        cand_runs[["status"]] %in%
                            c("completed", STATE_ACTIVE_STATUSES)
                    ])
                    if (length(skip_rids)) {
                        res_s <- res_s[!(res_s[["run_id"]] %in% skip_rids)]
                    }
                }
            }
            if (nrow(res_s) && all(c("step_id", "ordinal") %in% names(res_s))) {
                rem_rids <- collapse::funique(
                    state__chr_nonempty(res_s[["run_id"]]),
                    sort = FALSE
                )
                all_steps_rem <- store_catalog__read_in(
                    conn,
                    "shift_run_step",
                    "run_id",
                    rem_rids
                )
                if (nrow(all_steps_rem)) {
                    by_run_steps <- split(
                        all_steps_rem,
                        all_steps_rem[["run_id"]]
                    )
                    latest_step_ids <- vapply(
                        by_run_steps,
                        function(sr) {
                            ords <- suppressWarnings(as.integer(
                                sr[["ordinal"]]
                            ))
                            ords[is.na(ords)] <- -1L
                            state__chr1(sr[["step_id"]][[which.max(ords)]])
                        },
                        character(1L),
                        USE.NAMES = FALSE
                    )
                    res_s <- res_s[
                        res_s[["step_id"]] %in%
                            state__chr_nonempty(latest_step_ids)
                    ]
                }
            }
        }
        if (nrow(res_s)) {
            step_tasks <- if ("task" %in% names(res_s)) {
                as.character(res_s[["task"]])
            } else {
                rep.int(NA_character_, nrow(res_s))
            }
            has_in_json <- "input_stage_json" %in% names(res_s)
            refs <- if (has_in_json) {
                lapply(
                    res_s[["input_stage_json"]],
                    shift_prune__decode_stage_refs
                )
            } else {
                replicate(
                    nrow(res_s),
                    list(
                        stage = NA_character_,
                        morph_id = character(),
                        output_ids = character(),
                        paths = character()
                    ),
                    simplify = FALSE
                )
            }
            is_exp_step <- (step_tasks %in% "export_epw") |
                vapply(
                    refs,
                    function(r) identical(r$stage, "outputs"),
                    logical(1L),
                    USE.NAMES = FALSE
                )

            non_exp_rids <- collapse::funique(
                state__chr_nonempty(res_s[["run_id"]][!is_exp_step]),
                sort = FALSE
            )
            if (length(non_exp_rids) && "shift_run" %in% tables) {
                res_runs <- store_catalog__read_in(
                    conn,
                    "shift_run",
                    "run_id",
                    non_exp_rids
                )
                if (nrow(res_runs)) {
                    res_write_chunks[[2L]] <- state__chr_nonempty(res_runs[[
                        "morph_id"
                    ]])
                }
            }
            if (any(!is_exp_step)) {
                res_write_chunks[[3L]] <- state__chr_nonempty(unlist(
                    lapply(refs[!is_exp_step], function(r) r$morph_id),
                    use.names = FALSE
                ))
            }
            if (any(is_exp_step)) {
                exp_step_oids <- state__chr_nonempty(unlist(
                    lapply(refs[is_exp_step], function(r) r$output_ids),
                    use.names = FALSE
                ))
                res_out_chunks[[2L]] <- exp_step_oids
                missing_oid_mask <- is_exp_step &
                    !vapply(
                        refs,
                        function(r) length(r$output_ids) > 0L,
                        logical(1L),
                        USE.NAMES = FALSE
                    )
                if (any(missing_oid_mask)) {
                    fallback_mids <- state__chr_nonempty(unlist(
                        lapply(
                            refs[missing_oid_mask],
                            function(r) r$morph_id
                        ),
                        use.names = FALSE
                    ))
                    miss_rids <- collapse::funique(
                        state__chr_nonempty(
                            res_s[["run_id"]][missing_oid_mask]
                        ),
                        sort = FALSE
                    )
                    if (length(miss_rids) && "shift_run" %in% tables) {
                        miss_runs <- store_catalog__read_in(
                            conn,
                            "shift_run",
                            "run_id",
                            miss_rids
                        )
                        if (nrow(miss_runs)) {
                            fallback_mids <- c(
                                fallback_mids,
                                state__chr_nonempty(miss_runs[["morph_id"]])
                            )
                        }
                    }
                    res_exp_morph_chunks[[2L]] <- state__chr_nonempty(
                        fallback_mids
                    )
                }
            }
        }
    }
    if ("epw_morph_plan" %in% tables) {
        act_mp <- store_catalog__read_where(
            conn,
            "epw_morph_plan",
            list(
                status = collapse::funique(c("running", STATE_ACTIVE_STATUSES))
            )
        )
        if (nrow(act_mp)) {
            active_placeholders <- TRUE
            morph_chunks[[2L]] <- state__chr_nonempty(act_mp[["morph_id"]])
        }
    }
    if ("extraction_plan" %in% tables) {
        act_ep <- store_catalog__read_where(
            conn,
            "extraction_plan",
            list(
                status = collapse::funique(c("running", STATE_ACTIVE_STATUSES))
            )
        )
        if (nrow(act_ep)) {
            active_placeholders <- TRUE
            plan_chunks[[2L]] <- state__chr_nonempty(act_ep[["plan_id"]])
        }
    }

    # Detached child workers publish logs/shift/<run_id>.live.json snapshots.
    live_dir <- file.path(store_path, "logs", "shift")
    if (dir.exists(live_dir)) {
        live_files <- list.files(
            live_dir,
            pattern = "\\.live\\.json$",
            full.names = TRUE
        )
        if (length(live_files)) {
            live_runs <- vector("list", length(live_files))
            live_morphs <- vector("list", length(live_files))
            for (k in seq_along(live_files)) {
                snap <- tryCatch(
                    shift_run_store__decode_json(
                        live_files[[k]],
                        default = NULL
                    ),
                    error = function(e) NULL
                )
                if (is.list(snap) && is.list(snap$run)) {
                    st <- state__chr1(snap$run$status)
                    if (isTRUE(st %in% STATE_ACTIVE_STATUSES)) {
                        live_runs[[k]] <- state__chr_nonempty(
                            c(snap$run_id, snap$run$run_id)
                        )
                        live_morphs[[k]] <- state__chr_nonempty(
                            snap$run$morph_id
                        )
                    }
                }
            }
            run_chunks[[4L]] <- unlist(live_runs, use.names = FALSE)
            morph_chunks[[3L]] <- unlist(live_morphs, use.names = FALSE)
        }
    }

    known_active_runs <- collapse::funique(
        state__chr_nonempty(unlist(run_chunks[1:4], use.names = FALSE)),
        sort = FALSE
    )

    # Detached coordinators publish batch-job.json and batch-receipt.json inside
    # each batches/<batch_id> directory. Active batches protect all child runs,
    # while finished batch-job.json overrides stale receipt snapshots matching
    # shift_batch__status().
    batch_root <- file.path(store_path, "batches")
    batch_ids <- character()
    if (dir.exists(batch_root)) {
        bdirs <- list.dirs(batch_root, full.names = TRUE, recursive = FALSE)
        if (length(bdirs)) {
            jobs <- lapply(bdirs, shift_prune__batch_job_snapshot)
            exec_lock_active <- vapply(
                bdirs,
                function(bd) {
                    exec_lock <- state__lock_path(file.path(
                        bd,
                        "batch-execution"
                    ))
                    dir.exists(exec_lock) &&
                        !isTRUE(state__lock_stale(exec_lock))
                },
                logical(1L),
                USE.NAMES = FALSE
            )
            rcpts <- lapply(bdirs, function(bd) {
                shift_prune__batch_receipt_info(bd, basename(bd))
            })
            check_rcpt_rids <- unlist(
                lapply(seq_along(bdirs), function(k) {
                    if (
                        is.null(jobs[[k]]) &&
                            isTRUE(rcpts[[k]]$active) &&
                            length(rcpts[[k]]$run_ids)
                    ) {
                        rcpts[[k]]$run_ids
                    } else {
                        character()
                    }
                }),
                use.names = FALSE
            )
            check_rcpt_rids <- collapse::funique(
                state__chr_nonempty(check_rcpt_rids),
                sort = FALSE
            )
            rcpt_run_statuses <- character()
            if (length(check_rcpt_rids) && "shift_run" %in% tables) {
                rcpt_run_rows <- store_catalog__read_in(
                    conn,
                    "shift_run",
                    "run_id",
                    check_rcpt_rids
                )
                if (nrow(rcpt_run_rows)) {
                    rcpt_run_statuses <- stats::setNames(
                        as.character(rcpt_run_rows[["status"]]),
                        as.character(rcpt_run_rows[["run_id"]])
                    )
                }
            }

            batch_hits <- character(length(bdirs))
            n_bhit <- 0L
            batch_child_runs <- vector("list", length(bdirs))
            for (k in seq_along(bdirs)) {
                bid <- basename(bdirs[[k]])
                job <- jobs[[k]]
                rcpt <- rcpts[[k]]
                job_active <- !is.null(job) &&
                    isTRUE(state__chr1(job$status) %in% STATE_ACTIVE_STATUSES)
                child_live <- any(rcpt$run_ids %in% known_active_runs)
                receipt_active <- FALSE
                if (is.null(job) && isTRUE(rcpt$active)) {
                    if (isTRUE(rcpt$unreadable) || !length(rcpt$run_ids)) {
                        receipt_active <- TRUE
                    } else {
                        all_known <- all(
                            rcpt$run_ids %in% names(rcpt_run_statuses)
                        )
                        any_live <- any(
                            rcpt_run_statuses[rcpt$run_ids] %in%
                                STATE_ACTIVE_STATUSES
                        )
                        receipt_active <- !all_known || any_live
                    }
                }
                if (
                    job_active ||
                        isTRUE(exec_lock_active[[k]]) ||
                        child_live ||
                        receipt_active
                ) {
                    n_bhit <- n_bhit + 1L
                    batch_hits[[n_bhit]] <- bid
                    bid_rids <- rcpt$run_ids
                    if (
                        !is.null(target) &&
                            identical(target$batch_id, bid) &&
                            length(target$run_ids)
                    ) {
                        bid_rids <- collapse::funique(
                            c(bid_rids, target$run_ids),
                            sort = FALSE
                        )
                    }
                    batch_child_runs[[k]] <- bid_rids
                    if (
                        isTRUE(rcpt$unreadable) ||
                            ((job_active || isTRUE(exec_lock_active[[k]])) &&
                                !length(rcpt$run_ids))
                    ) {
                        active_batch_unknown <- TRUE
                        active_placeholders <- TRUE
                    }
                }
            }
            batch_ids <- collapse::funique(
                state__chr_nonempty(batch_hits[seq_len(n_bhit)]),
                sort = FALSE
            )
            run_chunks[[5L]] <- unlist(batch_child_runs, use.names = FALSE)
        }
    }

    run_ids <- collapse::funique(
        state__chr_nonempty(unlist(run_chunks, use.names = FALSE)),
        sort = FALSE
    )
    if (length(run_ids) && "shift_run" %in% tables) {
        act_runs <- store_catalog__read_in(conn, "shift_run", "run_id", run_ids)
        if (nrow(act_runs)) {
            morph_chunks[[4L]] <- state__chr_nonempty(act_runs[["morph_id"]])
            plan_chunks[[3L]] <- shift_prune__collect_run_plans(act_runs)
        }
        if ("shift_run_case" %in% tables) {
            act_cases <- store_catalog__read_in(
                conn,
                "shift_run_case",
                "run_id",
                run_ids
            )
            if (nrow(act_cases) && "output_id" %in% names(act_cases)) {
                out_chunks[[1L]] <- state__chr_nonempty(act_cases[[
                    "output_id"
                ]])
            }
        }
    }

    morph_ids <- collapse::funique(
        state__chr_nonempty(unlist(morph_chunks, use.names = FALSE)),
        sort = FALSE
    )
    if (length(morph_ids) && "epw_output" %in% tables) {
        act_outs <- store_catalog__read_in(
            conn,
            "epw_output",
            "morph_id",
            morph_ids
        )
        if (nrow(act_outs) && "output_id" %in% names(act_outs)) {
            out_chunks[[2L]] <- state__chr_nonempty(act_outs[["output_id"]])
        }
    }
    if (length(morph_ids) || length(run_ids)) {
        plan_chunks[[4L]] <- shift_prune__collect_morph_plan_ids(
            conn,
            tables,
            morph_ids,
            run_ids = run_ids
        )
    }

    plan_ids <- collapse::funique(
        state__chr_nonempty(unlist(plan_chunks, use.names = FALSE)),
        sort = FALSE
    )
    output_ids <- collapse::funique(
        state__chr_nonempty(unlist(out_chunks, use.names = FALSE)),
        sort = FALSE
    )
    has_active_downloads <- shift_prune__has_active_downloads(store_path)

    resumable_write_morph_ids <- collapse::funique(
        state__chr_nonempty(unlist(res_write_chunks, use.names = FALSE)),
        sort = FALSE
    )
    waiting_unwritten_morph_ids <- collapse::funique(
        state__chr_nonempty(unlist(
            wait_unwritten_morph_chunks,
            use.names = FALSE
        )),
        sort = FALSE
    )
    resumable_output_ids <- collapse::funique(
        state__chr_nonempty(unlist(res_out_chunks, use.names = FALSE)),
        sort = FALSE
    )
    resumable_export_morph_ids <- collapse::funique(
        state__chr_nonempty(unlist(res_exp_morph_chunks, use.names = FALSE)),
        sort = FALSE
    )

    list(
        run_ids = run_ids,
        batch_ids = batch_ids,
        morph_ids = morph_ids,
        waiting_unwritten_morph_ids = waiting_unwritten_morph_ids,
        resumable_write_morph_ids = resumable_write_morph_ids,
        resumable_output_ids = resumable_output_ids,
        resumable_export_morph_ids = resumable_export_morph_ids,
        output_ids = output_ids,
        plan_ids = plan_ids,
        has_active_downloads = has_active_downloads,
        active_batch_unknown = isTRUE(active_batch_unknown),
        has_any_active = isTRUE(active_placeholders) ||
            isTRUE(active_batch_unknown) ||
            isTRUE(has_active_downloads) ||
            length(run_ids) > 0L ||
            length(batch_ids) > 0L ||
            length(morph_ids) > 0L ||
            length(plan_ids) > 0L
    )
}
# }}}

# Return TRUE for shift_run rows that actually own an EPW output stage (rather
# than upstream extract/morph runs sharing the same morph_id).
# shift_prune__run_has_output_stage {{{
shift_prune__run_has_output_stage <- function(run_row, cases_df = NULL) {
    task_name <- if ("task" %in% names(run_row)) {
        state__chr1(run_row[["task"]][[1L]])
    } else {
        NA_character_
    }
    stage_name <- if ("current_stage" %in% names(run_row)) {
        state__chr1(run_row[["current_stage"]][[1L]])
    } else {
        NA_character_
    }
    has_case_oid <- !is.null(cases_df) &&
        nrow(cases_df) > 0L &&
        "output_id" %in% names(cases_df) &&
        length(state__chr_nonempty(cases_df[["output_id"]])) > 0L
    identical(task_name, "future_epw") ||
        isTRUE(task_name %in% c("write_epw", "export_epw")) ||
        isTRUE(stage_name %in% c("write_epw", "export_epw")) ||
        has_case_oid
}
# }}}

# Decode persisted ShiftOutputs step metadata (output_ids, exports, export_dir,
# paths) keyed by run_id so standalone shift_write() runs never fall back to
# sibling outputs or overwrite each other's delivery paths.
# shift_prune__standalone_step_outputs {{{
shift_prune__standalone_step_outputs <- function(conn, tables, run_ids) {
    run_ids <- collapse::funique(state__chr_nonempty(run_ids), sort = FALSE)
    if (!length(run_ids) || !"shift_run_step" %in% tables) {
        return(list())
    }
    steps <- store_catalog__read_in(conn, "shift_run_step", "run_id", run_ids)
    if (!nrow(steps) || !"output_stage_json" %in% names(steps)) {
        return(list())
    }
    has_out <- !is.na(steps[["output_stage_json"]]) &
        nzchar(steps[["output_stage_json"]])
    steps <- steps[has_out]
    if (!nrow(steps)) {
        return(list())
    }
    if ("ordinal" %in% names(steps)) {
        ord <- order(as.integer(steps[["ordinal"]]), decreasing = TRUE)
        steps <- steps[ord]
    }
    cand_rids <- collapse::funique(
        state__chr_nonempty(steps[["run_id"]]),
        sort = FALSE
    )
    if (!length(cand_rids)) {
        return(list())
    }
    out <- stats::setNames(vector("list", length(cand_rids)), cand_rids)
    filled <- logical(length(cand_rids))
    for (k in seq_len(nrow(steps))) {
        rid <- state__chr1(steps[["run_id"]][[k]])
        if (is.na(rid) || !nzchar(rid)) {
            next
        }
        idx <- match(rid, cand_rids)
        if (is.na(idx) || filled[[idx]]) {
            next
        }
        env <- tryCatch(
            shift_run_store__decode_json(
                steps[["output_stage_json"]][[k]],
                default = NULL,
                strict = FALSE
            ),
            error = function(e) NULL
        )
        if (!is.list(env) || !identical(state__chr1(env$stage), "outputs")) {
            next
        }
        meta <- shift_stage__coalesce(env$meta, list())
        exports_dt <- if (
            is.list(meta$exports) &&
                !is.null(meta$exports$output_id) &&
                !is.null(meta$exports$export_path)
        ) {
            data.table::data.table(
                output_id = as.character(meta$exports$output_id),
                export_path = as.character(meta$exports$export_path)
            )
        } else {
            NULL
        }
        oids <- state__chr_nonempty(c(
            shift_persist__chr_vec(meta$output_ids),
            if (!is.null(exports_dt)) {
                exports_dt[["output_id"]]
            } else {
                character()
            }
        ))
        out[[idx]] <- list(
            output_ids = collapse::funique(oids, sort = FALSE),
            exports = exports_dt,
            export_dir = shift_persist__chr_or_null(meta$export_dir),
            paths = shift_persist__chr_vec(meta$paths)
        )
        filled[[idx]] <- TRUE
    }
    out[filled]
}
# }}}

# Collect future, reference, and observed extraction plan_ids linked to a
# morph via epw_morph_plan, epw_climate_summary_plan, and persisted stages.
# shift_prune__collect_morph_plan_ids {{{
shift_prune__collect_morph_plan_ids <- function(
    conn,
    tables,
    morph_ids,
    run_ids = character()
) {
    morph_ids <- collapse::funique(state__chr_nonempty(morph_ids), sort = FALSE)
    run_ids <- collapse::funique(state__chr_nonempty(run_ids), sort = FALSE)
    sum_chunks <- vector("list", 2L)
    plan_chunks <- vector("list", 4L)

    if (length(morph_ids) && "epw_morph_plan" %in% tables) {
        mp <- store_catalog__read_in(
            conn,
            "epw_morph_plan",
            "morph_id",
            morph_ids
        )
        if (nrow(mp)) {
            s_cols <- intersect(
                c("summary_id", "reference_summary_id"),
                names(mp)
            )
            if (length(s_cols)) {
                sum_chunks[[1L]] <- unlist(
                    lapply(s_cols, function(col) {
                        state__chr_nonempty(mp[[col]])
                    }),
                    use.names = FALSE
                )
            }
        }
    }
    if (length(morph_ids) && "epw_morph_observed_reference" %in% tables) {
        obs_m <- store_catalog__read_in(
            conn,
            "epw_morph_observed_reference",
            "morph_id",
            morph_ids
        )
        if (nrow(obs_m) && "observed_summary_id" %in% names(obs_m)) {
            sum_chunks[[2L]] <- state__chr_nonempty(obs_m[[
                "observed_summary_id"
            ]])
        }
    }
    sum_ids <- collapse::funique(
        state__chr_nonempty(unlist(sum_chunks, use.names = FALSE)),
        sort = FALSE
    )
    if (length(sum_ids)) {
        if ("epw_climate_summary_plan" %in% tables) {
            sp <- store_catalog__read_in(
                conn,
                "epw_climate_summary_plan",
                "summary_id",
                sum_ids
            )
            if (nrow(sp) && "plan_id" %in% names(sp)) {
                plan_chunks[[1L]] <- state__chr_nonempty(sp[["plan_id"]])
            }
        }
        if ("epw_climate_summary" %in% tables) {
            cs <- store_catalog__read_in(
                conn,
                "epw_climate_summary",
                "summary_id",
                sum_ids
            )
            if (nrow(cs) && "plan_id" %in% names(cs)) {
                plan_chunks[[2L]] <- state__chr_nonempty(cs[["plan_id"]])
            }
        }
    }
    if (length(run_ids) && "shift_run_step" %in% tables) {
        steps <- store_catalog__read_in(
            conn,
            "shift_run_step",
            "run_id",
            run_ids
        )
        if (nrow(steps)) {
            raws <- collapse::funique(
                state__chr_nonempty(c(
                    if ("output_stage_json" %in% names(steps)) {
                        steps[["output_stage_json"]]
                    } else {
                        character()
                    },
                    if ("input_stage_json" %in% names(steps)) {
                        steps[["input_stage_json"]]
                    } else {
                        character()
                    }
                )),
                sort = FALSE
            )
            if (length(raws)) {
                step_pids <- unlist(
                    lapply(raws, function(raw) {
                        env <- tryCatch(
                            shift_run_store__decode_json(
                                raw,
                                default = NULL,
                                strict = FALSE
                            ),
                            error = function(e) NULL
                        )
                        if (!is.list(env)) {
                            return(character())
                        }
                        env_ids <- if (is.list(env$ids)) env$ids else list()
                        meta <- shift_stage__coalesce(env$meta, list())
                        morphed_ids <- if (
                            is.list(meta$morphed) && is.list(meta$morphed$ids)
                        ) {
                            meta$morphed$ids
                        } else {
                            list()
                        }
                        morphed_meta <- if (
                            is.list(meta$morphed) &&
                                is.list(meta$morphed$meta)
                        ) {
                            meta$morphed$meta
                        } else {
                            list()
                        }
                        ref_plan <- if (is.list(meta$reference)) {
                            meta$reference$plan_id
                        } else {
                            NULL
                        }
                        obs_plan <- if (is.list(meta$observed_reference)) {
                            meta$observed_reference$plan_id
                        } else {
                            NULL
                        }
                        c(
                            shift_persist__chr_vec(env_ids$plan_id),
                            shift_persist__chr_vec(meta$reference_plan_id),
                            shift_persist__chr_vec(meta$observed_plan_id),
                            shift_persist__chr_vec(meta$original_plan_id),
                            shift_persist__chr_vec(
                                meta$original_reference_plan_id
                            ),
                            shift_persist__chr_vec(
                                meta$original_observed_plan_id
                            ),
                            shift_persist__chr_vec(morphed_ids$plan_id),
                            shift_persist__chr_vec(
                                morphed_meta$reference_plan_id
                            ),
                            shift_persist__chr_vec(
                                morphed_meta$observed_plan_id
                            ),
                            shift_persist__chr_vec(ref_plan),
                            shift_persist__chr_vec(obs_plan)
                        )
                    }),
                    use.names = FALSE
                )
                plan_chunks[[3L]] <- state__chr_nonempty(step_pids)
            }
        }
    }
    if (length(run_ids) && "shift_run" %in% tables) {
        spec_runs <- store_catalog__read_in(
            conn,
            "shift_run",
            "run_id",
            run_ids
        )
        if (nrow(spec_runs) && "spec_json" %in% names(spec_runs)) {
            spec_raws <- collapse::funique(
                state__chr_nonempty(spec_runs[["spec_json"]]),
                sort = FALSE
            )
            if (length(spec_raws)) {
                spec_pids <- unlist(
                    lapply(spec_raws, function(raw) {
                        sp <- tryCatch(
                            shift_run_store__decode_json(
                                raw,
                                default = NULL,
                                strict = FALSE
                            ),
                            error = function(e) NULL
                        )
                        if (!is.list(sp)) {
                            return(character())
                        }
                        c(
                            if (is.list(sp$reference)) {
                                shift_persist__chr_vec(sp$reference$plan_id)
                            } else {
                                character()
                            },
                            if (is.list(sp$observed_reference)) {
                                shift_persist__chr_vec(
                                    sp$observed_reference$plan_id
                                )
                            } else {
                                character()
                            }
                        )
                    }),
                    use.names = FALSE
                )
                plan_chunks[[4L]] <- state__chr_nonempty(spec_pids)
            }
        }
    }
    collapse::funique(
        state__chr_nonempty(unlist(plan_chunks, use.names = FALSE)),
        sort = FALSE
    )
}
# }}}

# Filter morph_id-wide epw_output rows down to the exact output rows owned by
# one shift_run row using case bindings, standalone step output IDs, and
# delivery directory rules.
# shift_prune__run_owned_outputs {{{
shift_prune__run_owned_outputs <- function(
    run_row,
    cases_df,
    outs_df,
    step_info = NULL,
    store_path = NULL
) {
    if (!nrow(outs_df)) {
        return(outs_df[0L])
    }
    has_stage <- !is.null(step_info) ||
        shift_prune__run_has_output_stage(run_row, cases_df)
    if (!has_stage) {
        return(outs_df[0L])
    }
    stage_oids <- if (!is.null(step_info)) step_info$output_ids else NULL
    exp_dir <- if (!is.null(step_info)) step_info$export_dir else NULL
    filtered <- shift_inspect__filter_run_outputs(
        outs_df,
        run = run_row,
        cases = cases_df,
        export_dir = exp_dir,
        output_ids = stage_oids
    )
    if (
        !is.null(step_info) &&
            !length(stage_oids) &&
            length(step_info$paths) &&
            nrow(filtered) &&
            !is.null(store_path)
    ) {
        meta_paths <- normalizePath(
            path.expand(step_info$paths),
            winslash = "/",
            mustWork = FALSE
        )
        res_paths <- normalizePath(
            shift_stage__resolve_output_paths(
                filtered,
                store_path = store_path
            ),
            winslash = "/",
            mustWork = FALSE
        )
        keep <- res_paths %in% meta_paths
        if (any(keep)) {
            filtered <- filtered[keep]
        }
    }
    filtered
}
# }}}

# Resolve per-run or per-batch artifact/output IDs using exact per-run output
# ownership, standalone step metadata, and morph summary-plan lineage.
# shift_prune__target_ids {{{
shift_prune__target_ids <- function(conn, tables, target) {
    if (identical(target$mode, "store")) {
        return(NULL)
    }
    rids <- target$run_ids
    runs <- data.table::data.table()
    cases <- data.table::data.table()

    if (length(rids) && "shift_run" %in% tables) {
        runs <- store_catalog__read_in(conn, "shift_run", "run_id", rids)
    }
    if (length(rids) && "shift_run_case" %in% tables) {
        cases <- store_catalog__read_in(conn, "shift_run_case", "run_id", rids)
    }

    morph_ids <- if (nrow(runs)) {
        collapse::funique(state__chr_nonempty(runs[["morph_id"]]), sort = FALSE)
    } else {
        character()
    }
    plan_ids <- collapse::funique(
        c(
            shift_prune__collect_run_plans(runs),
            shift_prune__collect_morph_plan_ids(
                conn,
                tables,
                morph_ids,
                run_ids = rids
            )
        ),
        sort = FALSE
    )

    step_outputs <- shift_prune__standalone_step_outputs(conn, tables, rids)
    cases_by_run <- if (nrow(cases) && "run_id" %in% names(cases)) {
        split(cases, cases[["run_id"]])
    } else {
        list()
    }

    out_chunks <- vector("list", max(nrow(runs), 1L))
    if (length(morph_ids) && "epw_output" %in% tables && nrow(runs)) {
        all_outs <- store_catalog__read_in(
            conn,
            "epw_output",
            "morph_id",
            morph_ids
        )
        outs_by_morph <- if (
            nrow(all_outs) && "morph_id" %in% names(all_outs)
        ) {
            split(all_outs, all_outs[["morph_id"]])
        } else {
            list()
        }
        for (k in seq_len(nrow(runs))) {
            run_k <- runs[k]
            rid_k <- state__chr1(run_k[["run_id"]][[1L]])
            mid_k <- state__chr1(run_k[["morph_id"]][[1L]])
            if (is.na(mid_k) || !nzchar(mid_k)) {
                next
            }
            cases_k <- if (!is.na(rid_k) && rid_k %in% names(cases_by_run)) {
                cases_by_run[[rid_k]]
            } else {
                data.table::data.table()
            }
            outs_k <- if (mid_k %in% names(outs_by_morph)) {
                outs_by_morph[[mid_k]]
            } else {
                data.table::data.table()
            }
            step_k <- if (!is.na(rid_k) && rid_k %in% names(step_outputs)) {
                step_outputs[[rid_k]]
            } else {
                NULL
            }
            scoped_k <- shift_prune__run_owned_outputs(
                run_row = run_k,
                cases_df = cases_k,
                outs_df = outs_k,
                step_info = step_k,
                store_path = target$store_path
            )
            if (nrow(scoped_k) && "output_id" %in% names(scoped_k)) {
                out_chunks[[k]] <- state__chr_nonempty(scoped_k[["output_id"]])
            }
        }
    } else if (nrow(cases) && "output_id" %in% names(cases)) {
        out_chunks[[1L]] <- state__chr_nonempty(cases[["output_id"]])
    }

    list(
        run_ids = rids,
        runs = runs,
        morph_ids = morph_ids,
        output_ids = collapse::funique(
            state__chr_nonempty(unlist(out_chunks, use.names = FALSE)),
            sort = FALSE
        ),
        plan_ids = plan_ids
    )
}
# }}}

# Collect normalized delivery paths across all epw_output rows, shift_run_case
# rows, and completed/partial/waiting run export directories without including
# internal epw_output.path copies.
# shift_prune__collect_delivery_paths {{{
shift_prune__collect_delivery_paths <- function(
    conn,
    tables,
    store_path,
    all_outs = NULL,
    include_internal_step_paths = FALSE
) {
    chunks <- vector("list", 5L)
    norm_vec <- function(x) {
        vals <- state__chr_nonempty(x)
        if (!length(vals)) {
            return(character())
        }
        normalizePath(path.expand(vals), winslash = "/", mustWork = FALSE)
    }

    if (is.null(all_outs) && "epw_output" %in% tables) {
        all_outs <- data.table::as.data.table(ddb_read_table(
            conn,
            "epw_output"
        ))
    } else if (is.null(all_outs)) {
        all_outs <- data.table::data.table()
    }
    outs_by_morph <- list()
    if (nrow(all_outs)) {
        norm_out <- store_catalog__normalize_storage_state(
            all_outs,
            default_state = "internal",
            include_export = TRUE
        )
        chunks[[1L]] <- norm_vec(norm_out[["export_path"]])
        if ("morph_id" %in% names(norm_out)) {
            outs_by_morph <- split(norm_out, norm_out[["morph_id"]])
        }
    }

    cases_by_run <- list()
    if ("shift_run_case" %in% tables) {
        all_cases <- data.table::as.data.table(
            ddb_read_table(conn, "shift_run_case")
        )
        if (nrow(all_cases)) {
            if ("export_path" %in% names(all_cases)) {
                chunks[[2L]] <- norm_vec(all_cases[["export_path"]])
            }
            if ("run_id" %in% names(all_cases)) {
                cases_by_run <- split(all_cases, all_cases[["run_id"]])
            }
        }
    }

    if ("shift_run" %in% tables) {
        runs <- store_catalog__read_where(
            conn,
            "shift_run",
            list(status = c("completed", "partial", "waiting"))
        )
        if (nrow(runs)) {
            step_outputs <- shift_prune__standalone_step_outputs(
                conn,
                tables,
                runs[["run_id"]]
            )
            if (length(step_outputs)) {
                step_paths <- unlist(
                    lapply(step_outputs, function(st) {
                        c(
                            if (isTRUE(include_internal_step_paths)) {
                                st$paths
                            } else {
                                character()
                            },
                            if (!is.null(st$exports)) {
                                st$exports$export_path
                            } else {
                                character()
                            }
                        )
                    }),
                    use.names = FALSE
                )
                chunks[[3L]] <- norm_vec(step_paths)
            }
            if (nrow(all_outs)) {
                runs_m <- runs[
                    !is.na(runs[["morph_id"]]) & nzchar(runs[["morph_id"]])
                ]
                if (nrow(runs_m)) {
                    run_exps <- vector("list", nrow(runs_m))
                    for (k in seq_len(nrow(runs_m))) {
                        run_k <- runs_m[k]
                        rid_k <- state__chr1(run_k[["run_id"]][[1L]])
                        mid_k <- state__chr1(run_k[["morph_id"]][[1L]])
                        cases_k <- if (
                            !is.na(rid_k) && rid_k %in% names(cases_by_run)
                        ) {
                            cases_by_run[[rid_k]]
                        } else {
                            data.table::data.table()
                        }
                        outs_k <- if (mid_k %in% names(outs_by_morph)) {
                            outs_by_morph[[mid_k]]
                        } else {
                            data.table::data.table()
                        }
                        step_k <- if (
                            !is.na(rid_k) && rid_k %in% names(step_outputs)
                        ) {
                            step_outputs[[rid_k]]
                        } else {
                            NULL
                        }
                        scoped_k <- shift_prune__run_owned_outputs(
                            run_k,
                            cases_k,
                            outs_k,
                            step_info = step_k,
                            store_path = store_path
                        )
                        if (!nrow(scoped_k)) {
                            next
                        }
                        run_exps[[k]] <- norm_vec(
                            shift_prune__resolve_owned_export_paths(
                                owned_i = scoped_k,
                                run_i = run_k,
                                cases_i = cases_k,
                                step_i = step_k
                            )
                        )
                    }
                    chunks[[4L]] <- unlist(run_exps, use.names = FALSE)
                }
            }
        }
    }

    collapse::funique(
        state__chr_nonempty(unlist(chunks, use.names = FALSE)),
        sort = FALSE
    )
}
# }}}

# Collect all registered output, export, standalone delivery, and non-pruned
# artifact file paths so tmp/ and untracked_files cleanup never deletes valid
# store-internal or delivery files.
# shift_prune__protected_paths {{{
shift_prune__protected_paths <- function(conn, tables, store_path) {
    chunks <- vector("list", 3L)

    abs_vec <- function(x) {
        vals <- state__chr_nonempty(x)
        if (!length(vals)) {
            return(character())
        }
        abs_p <- vapply(
            vals,
            store_abs_path,
            character(1L),
            root = store_path,
            USE.NAMES = FALSE
        )
        normalizePath(abs_p, winslash = "/", mustWork = FALSE)
    }

    all_outs <- if ("epw_output" %in% tables) {
        data.table::as.data.table(ddb_read_table(conn, "epw_output"))
    } else {
        data.table::data.table()
    }
    if (nrow(all_outs)) {
        norm_out <- store_catalog__normalize_storage_state(
            all_outs,
            default_state = "internal",
            include_export = TRUE
        )
        live_out <- norm_out[norm_out[["storage_state"]] != "pruned"]
        if (nrow(live_out)) {
            chunks[[1L]] <- abs_vec(live_out[["path"]])
        }
    }

    chunks[[2L]] <- shift_prune__collect_delivery_paths(
        conn,
        tables,
        store_path,
        all_outs = all_outs,
        include_internal_step_paths = TRUE
    )

    if ("artifact" %in% tables) {
        arts <- data.table::as.data.table(ddb_read_table(conn, "artifact"))
        if (nrow(arts)) {
            st <- if ("storage_state" %in% names(arts)) {
                as.character(arts[["storage_state"]])
            } else {
                rep.int("internal", nrow(arts))
            }
            live_arts <- arts[is.na(st) | st != "pruned"]
            if (nrow(live_arts)) {
                chunks[[3L]] <- abs_vec(live_arts[["relative_path"]])
            }
        }
    }

    collapse::funique(
        state__chr_nonempty(unlist(chunks, use.names = FALSE)),
        sort = FALSE
    )
}
# }}}

# Unlink literal file or directory paths strictly within canonical store_path
# without wildcard expansion and report logical deletion success per entry.
# shift_prune__unlink_entries {{{
shift_prune__unlink_entries <- function(
    paths,
    recursive = FALSE,
    store_path = NULL
) {
    n <- length(paths)
    if (!n) {
        return(logical())
    }
    allowed <- if (!is.null(store_path)) {
        shift_prune__path_in_subtree(paths, store_path)
    } else {
        rep.int(TRUE, n)
    }
    vapply(
        seq_len(n),
        function(k) {
            p <- paths[[k]]
            if (!isTRUE(allowed[[k]])) {
                return(FALSE)
            }
            unlink(p, recursive = recursive, force = TRUE, expand = FALSE)
            !file.exists(p) && !dir.exists(p)
        },
        logical(1L),
        USE.NAMES = FALSE
    )
}
# }}}

# Unlink verified candidate files under the manifest lock and atomically mark
# their catalog and artifact rows pruned inside one DuckDB transaction.
# shift_prune__unlink_and_mark_pruned {{{
shift_prune__unlink_and_mark_pruned <- function(
    store,
    paths,
    store_path,
    table = NULL,
    id_col = NULL,
    ids = NULL,
    artifact_ids = NULL,
    resolve_marks = NULL,
    now = state__now_utc(),
    remove_empty_parents = FALSE
) {
    pruned <- rep.int(FALSE, length(paths))
    if (!length(paths)) {
        return(pruned)
    }
    store__with_store_lock(store, {
        pruned <- shift_prune__unlink_entries(
            paths,
            recursive = FALSE,
            store_path = store_path
        )
        pruned_idx <- collapse::whichv(pruned, TRUE)
        if (length(pruned_idx)) {
            marks <- if (!is.null(resolve_marks)) {
                resolve_marks(pruned_idx)
            } else {
                list(
                    ids = if (!is.null(ids)) ids[pruned_idx] else character(),
                    artifact_ids = if (!is.null(artifact_ids)) {
                        artifact_ids[pruned_idx]
                    } else {
                        character()
                    }
                )
            }
            mark_ids <- collapse::funique(
                state__chr_nonempty(marks$ids),
                sort = FALSE
            )
            mark_arts <- collapse::funique(
                state__chr_nonempty(marks$artifact_ids),
                sort = FALSE
            )
            if ((!is.null(table) && length(mark_ids)) || length(mark_arts)) {
                store_catalog__with_tx(store, {
                    if (!is.null(table) && length(mark_ids)) {
                        store_catalog__mark_pruned(
                            store,
                            table,
                            id_col,
                            mark_ids,
                            pruned_at = now
                        )
                    }
                    if (length(mark_arts)) {
                        store_catalog__mark_pruned(
                            store,
                            "artifact",
                            "artifact_id",
                            mark_arts,
                            pruned_at = now
                        )
                    }
                })
            }
        }
    })
    pruned_idx <- collapse::whichv(pruned, TRUE)
    if (isTRUE(remove_empty_parents) && length(pruned_idx)) {
        shift_prune__remove_empty_dirs(
            dirname(paths[pruned_idx]),
            store_path = store_path
        )
    }
    pruned
}
# }}}

# Prune transient shared-acquisitions window pieces under batches/<id>/,
# skipping any batch currently tracked as active.
# shift_prune__scope_shared_acquisitions {{{
shift_prune__scope_shared_acquisitions <- function(
    store_path,
    target,
    dry_run,
    cutoff,
    active,
    get_protected_paths = NULL
) {
    empty <- list(items = shift_prune__empty_items(), skipped_active = 0L)
    if (identical(target$mode, "run")) {
        return(empty)
    }
    batch_root <- file.path(store_path, "batches")
    batch_dirs <- if (identical(target$mode, "batch")) {
        if (
            !is.null(target$batch_dir) &&
                !is.null(target$batch_id) &&
                isTRUE(shift_prune__managed_root_ok(
                    target$batch_dir,
                    store_path,
                    paste0("batches/", target$batch_id)
                ))
        ) {
            target$batch_dir
        } else {
            character()
        }
    } else if (
        isTRUE(shift_prune__managed_root_ok(batch_root, store_path, "batches"))
    ) {
        list.dirs(batch_root, full.names = TRUE, recursive = FALSE)
    } else {
        character()
    }
    if (!length(batch_dirs)) {
        return(empty)
    }

    protected_paths <- NULL
    get_prot <- function() {
        if (is.null(protected_paths)) {
            protected_paths <<- if (!is.null(get_protected_paths)) {
                get_protected_paths()
            } else {
                character()
            }
        }
        protected_paths
    }
    skipped <- 0L
    batch_rows <- vector("list", length(batch_dirs))
    for (b_idx in seq_along(batch_dirs)) {
        bd <- batch_dirs[[b_idx]]
        bid <- basename(bd)
        sh_rel <- paste0("batches/", bid, "/shared-acquisitions")
        sh_dir <- file.path(bd, "shared-acquisitions")
        if (!isTRUE(shift_prune__managed_root_ok(sh_dir, store_path, sh_rel))) {
            next
        }
        entries <- list.files(
            sh_dir,
            all.files = TRUE,
            no.. = TRUE,
            full.names = TRUE
        )
        is_active_batch <- bid %in% active$batch_ids
        if (!length(entries)) {
            sh_norm <- normalizePath(sh_dir, winslash = "/", mustWork = FALSE)
            if (
                !isTRUE(dry_run) &&
                    is.null(cutoff) &&
                    !is_active_batch &&
                    !(sh_norm %in% get_prot())
            ) {
                shift_prune__unlink_entries(
                    sh_dir,
                    recursive = TRUE,
                    store_path = store_path
                )
            }
            next
        }
        if (is_active_batch) {
            skipped <- skipped + length(entries)
            next
        }
        prot <- get_prot()
        entry_rows <- vector("list", length(entries))
        for (e_idx in seq_along(entries)) {
            ent <- entries[[e_idx]]
            if (
                !isTRUE(shift_prune__path_in_subtree(
                    ent,
                    sh_dir,
                    store_path = store_path,
                    expected_rel = sh_rel
                ))
            ) {
                next
            }
            is_dir <- dir.exists(ent)
            all_files <- if (is_dir) {
                list.files(
                    ent,
                    all.files = TRUE,
                    no.. = TRUE,
                    full.names = TRUE,
                    recursive = TRUE
                )
            } else {
                ent
            }
            all_files <- all_files[!dir.exists(all_files)]
            if (
                length(all_files) &&
                    !all(shift_prune__path_in_subtree(
                        all_files,
                        sh_dir,
                        store_path = store_path,
                        expected_rel = sh_rel
                    ))
            ) {
                next
            }
            entry_norm <- normalizePath(
                c(ent, all_files),
                winslash = "/",
                mustWork = FALSE
            )
            if (length(prot) && any(entry_norm %in% prot)) {
                next
            }
            info <- if (length(all_files)) {
                file.info(all_files, extra_cols = FALSE)
            } else {
                file.info(ent, extra_cols = FALSE)
            }
            max_mtime <- suppressWarnings(max(as.POSIXct(
                info$mtime,
                tz = "UTC"
            )))
            if (!is.null(cutoff) && (is.na(max_mtime) || max_mtime > cutoff)) {
                next
            }
            bytes <- if (length(all_files)) {
                sum(as.numeric(info$size), na.rm = TRUE)
            } else {
                0
            }
            pruned <- FALSE
            if (!isTRUE(dry_run)) {
                pruned <- shift_prune__unlink_entries(
                    ent,
                    recursive = TRUE,
                    store_path = store_path
                )
            }
            entry_rows[[e_idx]] <- data.table::data.table(
                scope = "shared_acquisitions",
                action = if (isTRUE(dry_run)) {
                    "delete_shared_acquisition"
                } else {
                    "deleted_shared_acquisition"
                },
                path = normalizePath(ent, winslash = "/", mustWork = FALSE),
                relative_path = store_rel_path(ent, root = store_path),
                id = paste0(bid, "/", basename(ent)),
                artifact_id = NA_character_,
                size = as.numeric(bytes),
                pruned = pruned,
                dry_run = isTRUE(dry_run)
            )
        }
        batch_rows[[b_idx]] <- data.table::rbindlist(
            entry_rows,
            use.names = TRUE,
            fill = TRUE
        )
        if (!isTRUE(dry_run)) {
            shift_prune__remove_empty_dirs(sh_dir, store_path = store_path)
        }
    }
    items <- data.table::rbindlist(batch_rows, use.names = TRUE, fill = TRUE)
    if (!nrow(items)) {
        items <- shift_prune__empty_items()
    }
    list(items = items, skipped_active = skipped)
}
# }}}

# Resolve expected size, checksum, and hash algorithm for an epw_output row,
# consulting preloaded linked artifact rows when export checksum metadata is
# absent.
# shift_prune__resolve_output_integrity {{{
shift_prune__resolve_output_integrity <- function(row_k, art_map) {
    exp_size <- suppressWarnings(as.numeric(row_k[["export_size"]][[1L]]))
    exp_sha <- state__chr1(row_k[["export_sha256"]][[1L]])
    hash_type <- "sha256"

    art_id <- state__chr1(row_k[["artifact_id"]][[1L]])
    if (
        (is.na(exp_sha) || !nzchar(exp_sha)) &&
            !is.na(art_id) &&
            nzchar(art_id) &&
            art_id %in% names(art_map)
    ) {
        art <- art_map[[art_id]]
        art_size <- suppressWarnings(as.numeric(art[["size"]][[1L]]))
        art_sha <- state__chr1(art[["checksum"]][[1L]])
        art_type <- state__nonempty_chr1(art[["checksum_type"]][[1L]], "sha256")
        if (is.na(exp_size) || !is.finite(exp_size)) {
            exp_size <- art_size
        }
        if (!is.na(art_sha) && nzchar(art_sha)) {
            exp_sha <- art_sha
            hash_type <- art_type
        }
    }
    list(size = exp_size, sha = exp_sha, hash_type = hash_type)
}
# }}}

# Return TRUE when integrity metadata contains both a finite size and a
# non-empty checksum digest so pruning never relies on path existence alone.
# shift_prune__integrity_complete {{{
shift_prune__integrity_complete <- function(integ) {
    !is.null(integ) &&
        !is.na(integ$size) &&
        is.finite(integ$size) &&
        !is.na(integ$sha) &&
        nzchar(integ$sha)
}
# }}}

# Compute the active/resumable blocking mask for candidate epw_output rows.
# shift_prune__output_blocked_mask {{{
shift_prune__output_blocked_mask <- function(rows_dt, active) {
    (rows_dt[["morph_id"]] %in% active$morph_ids) |
        (rows_dt[["output_id"]] %in% active$output_ids) |
        (rows_dt[["output_id"]] %in% active$resumable_output_ids) |
        (rows_dt[["morph_id"]] %in% active$resumable_export_morph_ids)
}
# }}}

# Resolve external export paths vectorized across all owned outputs of one run
# (future_epw, standalone export_epw/write_epw steps, or run_case fallbacks).
# shift_prune__resolve_owned_export_paths {{{
shift_prune__resolve_owned_export_paths <- function(
    owned_i,
    run_i,
    cases_i,
    step_i
) {
    n_owned <- nrow(owned_i)
    if (!n_owned) {
        return(character())
    }
    task_name <- if ("task" %in% names(run_i)) {
        state__chr1(run_i[["task"]][[1L]])
    } else {
        NA_character_
    }
    exp_paths <- rep.int(NA_character_, n_owned)
    if (identical(task_name, "future_epw")) {
        has_odir <- "output_dir" %in%
            names(run_i) &&
            !is.na(run_i[["output_dir"]][[1L]]) &&
            nzchar(run_i[["output_dir"]][[1L]])
        if (!has_odir) {
            return(exp_paths)
        }
        enriched_i <- shift_outputs_enrich__attach_run_export_paths(
            owned_i,
            run = run_i,
            cases = cases_i
        )
        if ("export_path" %in% names(enriched_i)) {
            exp_paths <- as.character(enriched_i[["export_path"]])
        }
        return(exp_paths)
    }
    if (
        !is.null(step_i) &&
            !is.null(step_i$exports) &&
            nrow(step_i$exports)
    ) {
        hit_idx <- match(
            owned_i[["output_id"]],
            step_i$exports[["output_id"]]
        )
        return(as.character(step_i$exports[["export_path"]][hit_idx]))
    }
    if (
        nrow(cases_i) &&
            all(c("output_id", "export_path") %in% names(cases_i))
    ) {
        c_idx <- match(owned_i[["output_id"]], cases_i[["output_id"]])
        p_c <- as.character(cases_i[["export_path"]][c_idx])
        has_pc <- !is.na(c_idx) & !is.na(p_c) & nzchar(p_c)
        exp_paths[has_pc] <- p_c[has_pc]
    }
    need <- collapse::whichv(is.na(exp_paths) | !nzchar(exp_paths), TRUE)
    if (length(need)) {
        dir_i <- if (!is.null(step_i) && !is.null(step_i$export_dir)) {
            step_i$export_dir
        } else if ("output_dir" %in% names(run_i)) {
            state__nonempty_chr1(run_i[["output_dir"]][[1L]], default = NULL)
        } else {
            NULL
        }
        if (!is.null(dir_i) && nzchar(dir_i)) {
            spec_i <- if ("spec_json" %in% names(run_i)) {
                shift_run_store__decode_json(
                    state__nonempty_chr1(run_i[["spec_json"]][[1L]], ""),
                    default = list(),
                    strict = FALSE
                )
            } else {
                list()
            }
            layout_i <- if (is.list(spec_i$control)) {
                state__nonempty_chr1(spec_i$control$output_layout, NULL)
            } else {
                NULL
            }
            sep_flag <- !identical(layout_i, "flat")
            exp_paths[need] <- vapply(
                need,
                function(idx) {
                    shift_export__export_target_path(
                        owned_i[idx],
                        dir = dir_i,
                        separate = sep_flag
                    )
                },
                character(1L),
                USE.NAMES = FALSE
            )
        }
    }
    exp_paths
}
# }}}

# Precompute a per-output_id external delivery index across all referencing
# runs in O(sum(owned_outputs_per_run)) time, avoiding repeated full-morph scans.
# shift_prune__build_run_delivery_index {{{
shift_prune__build_run_delivery_index <- function(
    all_outs_by_morph,
    runs_by_morph,
    cases_by_run,
    step_outputs_by_run,
    store_path
) {
    exports_env <- new.env(hash = TRUE, parent = emptyenv())
    unexported_env <- new.env(hash = TRUE, parent = emptyenv())

    for (mid in names(runs_by_morph)) {
        runs_m <- runs_by_morph[[mid]]
        if (is.null(runs_m) || !nrow(runs_m)) {
            next
        }
        outs_m <- all_outs_by_morph[[mid]]
        if (is.null(outs_m) || !nrow(outs_m)) {
            next
        }
        for (i in seq_len(nrow(runs_m))) {
            run_i <- runs_m[i]
            rid_i <- state__chr1(run_i[["run_id"]][[1L]])
            cases_i <- if (!is.na(rid_i) && rid_i %in% names(cases_by_run)) {
                cases_by_run[[rid_i]]
            } else {
                data.table::data.table()
            }
            step_i <- if (
                !is.na(rid_i) && rid_i %in% names(step_outputs_by_run)
            ) {
                step_outputs_by_run[[rid_i]]
            } else {
                NULL
            }
            owned_i <- shift_prune__run_owned_outputs(
                run_row = run_i,
                cases_df = cases_i,
                outs_df = outs_m,
                step_info = step_i,
                store_path = store_path
            )
            if (!nrow(owned_i) || !"output_id" %in% names(owned_i)) {
                next
            }
            exp_paths <- shift_prune__resolve_owned_export_paths(
                owned_i = owned_i,
                run_i = run_i,
                cases_i = cases_i,
                step_i = step_i
            )
            for (k in seq_len(nrow(owned_i))) {
                oid_k <- state__chr1(owned_i[["output_id"]][[k]])
                if (is.na(oid_k) || !nzchar(oid_k)) {
                    next
                }
                ep_k <- state__chr1(exp_paths[[k]])
                if (is.na(ep_k) || !nzchar(ep_k)) {
                    unexported_env[[oid_k]] <- TRUE
                } else {
                    norm_k <- normalizePath(
                        path.expand(ep_k),
                        winslash = "/",
                        mustWork = FALSE
                    )
                    prev <- if (
                        exists(oid_k, envir = exports_env, inherits = FALSE)
                    ) {
                        get(oid_k, envir = exports_env, inherits = FALSE)
                    } else {
                        character()
                    }
                    if (!norm_k %in% prev) {
                        assign(oid_k, c(prev, norm_k), envir = exports_env)
                    }
                }
            }
        }
    }
    list(
        exports_by_oid = as.list(exports_env, all.names = TRUE),
        unexported_oids = ls(unexported_env, all.names = TRUE)
    )
}
# }}}

# Verify that a morph result has verifiable epw_output coverage on disk for
# all expected members matching its exact result_id (or legacy case_id when
# result_id is unset), never falling back to bare file existence.
# shift_prune__morph_result_has_valid_output {{{
shift_prune__morph_result_has_valid_output <- function(
    morph_id,
    result_id,
    case_id,
    member_count = 1L,
    preload,
    store_path
) {
    outs_by_morph <- preload$outs_by_morph
    art_map <- preload$art_map
    delivery_index <- preload$delivery_index
    outs_m <- outs_by_morph[[morph_id]]
    if (is.null(outs_m) || !nrow(outs_m)) {
        return(FALSE)
    }
    target_rid <- state__chr1(result_id)
    target_cid <- state__chr1(case_id)
    matched <- outs_m[0L]
    matched_by_rid <- FALSE

    if (
        !is.na(target_rid) &&
            nzchar(target_rid) &&
            "result_id" %in% names(outs_m)
    ) {
        rid_col <- as.character(outs_m[["result_id"]])
        matched <- outs_m[!is.na(rid_col) & rid_col == target_rid]
        if (nrow(matched) > 0L) {
            matched_by_rid <- TRUE
        } else if (
            !is.na(target_cid) &&
                nzchar(target_cid) &&
                "case_id" %in% names(outs_m)
        ) {
            cid_col <- as.character(outs_m[["case_id"]])
            matched <- outs_m[
                (is.na(rid_col) | !nzchar(rid_col)) &
                    !is.na(cid_col) &
                    cid_col == target_cid
            ]
        }
    } else if (
        !is.na(target_cid) &&
            nzchar(target_cid) &&
            "case_id" %in% names(outs_m)
    ) {
        cid_col <- as.character(outs_m[["case_id"]])
        matched <- outs_m[!is.na(cid_col) & cid_col == target_cid]
    }
    if (!nrow(matched)) {
        return(FALSE)
    }

    expected_n <- if (isTRUE(matched_by_rid)) {
        1L
    } else {
        suppressWarnings(as.integer(member_count))
    }
    if (is.na(expected_n) || expected_n < 1L) {
        expected_n <- 1L
    }
    has_wy <- "weather_year" %in% names(matched)
    has_oid <- "output_id" %in% names(matched)
    has_rb <- "readback_verified" %in% names(matched)
    valid_keys <- character(nrow(matched))
    n_valid <- 0L

    for (k in seq_len(nrow(matched))) {
        row_k <- matched[k]
        if (has_rb && identical(row_k[["readback_verified"]][[1L]], FALSE)) {
            next
        }
        st <- state__chr1(row_k[["storage_state"]][[1L]])
        integ <- shift_prune__resolve_output_integrity(row_k, art_map)
        row_ok <- FALSE
        if (identical(st, "external") || identical(st, "pruned")) {
            req_exports <- shift_prune__required_export_paths(
                row_k,
                delivery_index = delivery_index,
                allow_missing_run_export = FALSE
            )
            row_ok <- shift_prune__integrity_complete(integ) &&
                !is.null(req_exports) &&
                length(req_exports) > 0L &&
                all(vapply(
                    req_exports,
                    function(ep) {
                        morph_store__file_matches_integrity(
                            ep,
                            expected_size = integ$size,
                            expected_sha = integ$sha,
                            hash_type = integ$hash_type,
                            verify_hash = TRUE
                        )
                    },
                    logical(1L),
                    USE.NAMES = FALSE
                ))
        } else {
            rel_int <- state__chr1(row_k[["path"]][[1L]])
            if (!is.na(rel_int) && nzchar(rel_int)) {
                full_int <- store_abs_path(rel_int, root = store_path)
                art_id <- state__chr1(row_k[["artifact_id"]][[1L]])
                int_ok <- if (!is.na(art_id) && nzchar(art_id)) {
                    if (!art_id %in% names(art_map)) {
                        FALSE
                    } else {
                        art <- art_map[[art_id]]
                        art_sz <- suppressWarnings(as.numeric(art[[
                            "size"
                        ]][[1L]]))
                        art_sha <- state__chr1(art[["checksum"]][[1L]])
                        art_type <- state__nonempty_chr1(
                            art[["checksum_type"]][[1L]],
                            "sha256"
                        )
                        !is.na(art_sz) &&
                            is.finite(art_sz) &&
                            !is.na(art_sha) &&
                            nzchar(art_sha) &&
                            morph_store__file_matches_integrity(
                                full_int,
                                expected_size = art_sz,
                                expected_sha = art_sha,
                                hash_type = art_type,
                                verify_hash = TRUE
                            )
                    }
                } else {
                    shift_prune__integrity_complete(integ) &&
                        morph_store__file_matches_integrity(
                            full_int,
                            expected_size = integ$size,
                            expected_sha = integ$sha,
                            hash_type = integ$hash_type,
                            verify_hash = TRUE
                        )
                }
                rec_exports <- shift_prune__required_export_paths(
                    row_k,
                    delivery_index = delivery_index,
                    allow_missing_run_export = TRUE
                )
                exp_ok <- length(rec_exports) == 0L ||
                    (shift_prune__integrity_complete(integ) &&
                        all(vapply(
                            rec_exports,
                            function(ep) {
                                morph_store__file_matches_integrity(
                                    ep,
                                    expected_size = integ$size,
                                    expected_sha = integ$sha,
                                    hash_type = integ$hash_type,
                                    verify_hash = TRUE
                                )
                            },
                            logical(1L),
                            USE.NAMES = FALSE
                        )))
                row_ok <- int_ok && exp_ok
            }
        }
        if (isTRUE(row_ok)) {
            key_k <- if (
                expected_n > 1L &&
                    has_wy &&
                    !is.na(row_k[["weather_year"]][[1L]])
            ) {
                paste0("wy:", as.character(row_k[["weather_year"]][[1L]]))
            } else if (has_oid && !is.na(row_k[["output_id"]][[1L]])) {
                as.character(row_k[["output_id"]][[1L]])
            } else {
                as.character(k)
            }
            n_valid <- n_valid + 1L
            valid_keys[[n_valid]] <- key_k
        }
    }
    if (n_valid != nrow(matched)) {
        return(FALSE)
    }
    length(collapse::funique(valid_keys[seq_len(n_valid)], sort = FALSE)) >=
        expected_n
}
# }}}

# Preload epw_output rows, linked artifact metadata, and run-level delivery
# index once for O(1) lookup during morph_parquet and exported_outputs checks.
# shift_prune__preload_output_maps {{{
shift_prune__preload_output_maps <- function(
    conn,
    tables,
    morph_ids,
    store_path,
    all_outs = NULL,
    extra_art_ids = character()
) {
    outs <- if (!is.null(all_outs)) {
        all_outs[all_outs[["morph_id"]] %in% morph_ids]
    } else if (length(morph_ids) && "epw_output" %in% tables) {
        store_catalog__read_in(conn, "epw_output", "morph_id", morph_ids)
    } else {
        data.table::data.table()
    }
    if (is.null(all_outs) && nrow(outs)) {
        outs <- store_catalog__normalize_storage_state(
            outs,
            default_state = "internal",
            include_export = TRUE
        )
    }
    art_ids <- collapse::funique(
        state__chr_nonempty(c(
            if (nrow(outs) && "artifact_id" %in% names(outs)) {
                outs[["artifact_id"]]
            } else {
                character()
            },
            extra_art_ids
        )),
        sort = FALSE
    )
    art_map <- list()
    if (length(art_ids) && "artifact" %in% tables) {
        arts <- store_catalog__read_in(conn, "artifact", "artifact_id", art_ids)
        if (nrow(arts)) {
            art_map <- split(arts, arts[["artifact_id"]])
        }
    }
    outs_by_morph <- if (nrow(outs) && "morph_id" %in% names(outs)) {
        split(outs, outs[["morph_id"]])
    } else {
        list()
    }
    runs_ref <- if (length(morph_ids) && "shift_run" %in% tables) {
        store_catalog__read_in(
            conn,
            "shift_run",
            "morph_id",
            morph_ids,
            extra_where = "status IN ('completed', 'partial', 'waiting')"
        )
    } else {
        data.table::data.table()
    }
    runs_by_morph <- if (nrow(runs_ref)) {
        split(runs_ref, runs_ref[["morph_id"]])
    } else {
        list()
    }
    cases_by_run <- if (nrow(runs_ref) && "shift_run_case" %in% tables) {
        rc <- store_catalog__read_in(
            conn,
            "shift_run_case",
            "run_id",
            runs_ref[["run_id"]]
        )
        if (nrow(rc)) split(rc, rc[["run_id"]]) else list()
    } else {
        list()
    }
    step_outputs_by_run <- if (nrow(runs_ref)) {
        shift_prune__standalone_step_outputs(conn, tables, runs_ref[["run_id"]])
    } else {
        list()
    }
    delivery_index <- shift_prune__build_run_delivery_index(
        all_outs_by_morph = outs_by_morph,
        runs_by_morph = runs_by_morph,
        cases_by_run = cases_by_run,
        step_outputs_by_run = step_outputs_by_run,
        store_path = store_path
    )
    list(
        outs_by_morph = outs_by_morph,
        art_map = art_map,
        delivery_index = delivery_index
    )
}
# }}}

# Prune intermediate outputs/epw-morph/*.parquet files belonging to inactive
# morphs once continuable waiting or resumable morphs already have verified
# epw_output coverage on disk, updating epw_morph_result and artifact rows
# atomically under the manifest lock.
# shift_prune__scope_morph_parquet {{{
shift_prune__scope_morph_parquet <- function(
    store,
    conn,
    tables,
    store_path,
    target_ids,
    dry_run,
    cutoff,
    active,
    now
) {
    empty <- list(items = shift_prune__empty_items(), skipped_active = 0L)
    if (!"epw_morph_result" %in% tables) {
        return(empty)
    }
    if (!is.null(target_ids) && !length(target_ids$morph_ids)) {
        return(empty)
    }
    if (isTRUE(active$active_batch_unknown)) {
        return(list(items = shift_prune__empty_items(), skipped_active = 1L))
    }
    rows <- if (!is.null(target_ids)) {
        store_catalog__read_in(
            conn,
            "epw_morph_result",
            "morph_id",
            target_ids$morph_ids
        )
    } else {
        data.table::as.data.table(ddb_read_table(conn, "epw_morph_result"))
    }
    rows <- store_catalog__normalize_storage_state(
        rows,
        default_state = "internal",
        include_export = FALSE
    )
    if (!nrow(rows)) {
        return(empty)
    }
    rows <- rows[rows[["storage_state"]] == "internal"]
    if (!nrow(rows)) {
        return(empty)
    }
    is_act <- rows[["morph_id"]] %in% active$morph_ids
    skipped <- sum(is_act)
    rows <- rows[!is_act]
    if (!nrow(rows)) {
        return(list(
            items = shift_prune__empty_items(),
            skipped_active = skipped
        ))
    }

    is_resumable <- (rows[["morph_id"]] %in% active$resumable_write_morph_ids) |
        (rows[["morph_id"]] %in% active$waiting_unwritten_morph_ids)
    if (any(is_resumable)) {
        skipped <- skipped + sum(is_resumable)
        rows <- rows[!is_resumable]
        if (!nrow(rows)) {
            return(list(
                items = shift_prune__empty_items(),
                skipped_active = skipped
            ))
        }
    }

    rel_p <- as.character(rows[["output_path"]])
    has_rel <- !is.na(rel_p) & nzchar(rel_p)
    rows <- rows[has_rel]
    if (!nrow(rows)) {
        return(list(
            items = shift_prune__empty_items(),
            skipped_active = skipped
        ))
    }
    abs_p <- vapply(
        rows[["output_path"]],
        store_abs_path,
        character(1L),
        root = store_path,
        USE.NAMES = FALSE
    )
    in_store <- shift_prune__path_in_subtree(
        abs_p,
        file.path(store_path, "outputs", "epw-morph"),
        store_path = store_path,
        expected_rel = "outputs/epw-morph"
    )
    rows <- rows[in_store]
    abs_p <- abs_p[in_store]
    if (!nrow(rows)) {
        return(list(
            items = shift_prune__empty_items(),
            skipped_active = skipped
        ))
    }
    # Apply path containment and older_than filtering before hashing EPW
    # outputs so age-excluded runs incur zero unnecessary output I/O.
    st <- shift_prune__stat_filter(abs_p, cutoff)
    keep <- st$keep
    rows <- rows[keep]
    abs_p <- abs_p[keep]
    sizes <- st$size[keep]
    if (!nrow(rows)) {
        return(list(
            items = shift_prune__empty_items(),
            skipped_active = skipped
        ))
    }

    # Require verified EPW output integrity on disk for every non-active,
    # non-resumable morph result (completed or post-write waiting) before
    # pruning its intermediate morph Parquet.
    cand_mids <- collapse::funique(
        state__chr_nonempty(rows[["morph_id"]]),
        sort = FALSE
    )
    preload <- shift_prune__preload_output_maps(
        conn,
        tables,
        cand_mids,
        store_path = store_path
    )
    has_mc <- "member_count" %in% names(rows)
    has_cid <- "case_id" %in% names(rows)
    has_rid <- "result_id" %in% names(rows)
    keep_valid <- vapply(
        seq_len(nrow(rows)),
        function(idx) {
            mid <- state__chr1(rows[["morph_id"]][[idx]])
            rid <- if (has_rid) {
                state__chr1(rows[["result_id"]][[idx]])
            } else {
                NA_character_
            }
            cid <- if (has_cid) {
                state__chr1(rows[["case_id"]][[idx]])
            } else {
                NA_character_
            }
            mc <- if (has_mc) rows[["member_count"]][[idx]] else 1L
            shift_prune__morph_result_has_valid_output(
                morph_id = mid,
                result_id = rid,
                case_id = cid,
                member_count = mc,
                preload = preload,
                store_path = store_path
            )
        },
        logical(1L),
        USE.NAMES = FALSE
    )
    rows <- rows[keep_valid]
    abs_p <- abs_p[keep_valid]
    sizes <- sizes[keep_valid]
    if (!nrow(rows)) {
        return(list(
            items = shift_prune__empty_items(),
            skipped_active = skipped
        ))
    }

    pruned <- rep.int(FALSE, nrow(rows))
    if (!isTRUE(dry_run)) {
        pruned <- shift_prune__unlink_and_mark_pruned(
            store = store,
            paths = abs_p,
            store_path = store_path,
            table = "epw_morph_result",
            id_col = "result_id",
            ids = rows[["result_id"]],
            artifact_ids = rows[["artifact_id"]],
            now = now,
            remove_empty_parents = TRUE
        )
    }
    items <- data.table::data.table(
        scope = "morph_parquet",
        action = if (isTRUE(dry_run)) {
            "prune_morph_parquet"
        } else {
            "pruned_morph_parquet"
        },
        path = normalizePath(abs_p, winslash = "/", mustWork = FALSE),
        relative_path = as.character(rows[["output_path"]]),
        id = as.character(rows[["result_id"]]),
        artifact_id = as.character(rows[["artifact_id"]]),
        size = sizes,
        pruned = pruned,
        dry_run = isTRUE(dry_run)
    )
    list(items = items, skipped_active = skipped)
}
# }}}

# Pre-check external EPW paths (containment, existence, size) before any full
# file hashing so blocked or missing deliveries skip I/O cleanly.
# shift_prune__export_candidates_stat_ok {{{
shift_prune__export_candidates_stat_ok <- function(
    req_exports,
    int_norm,
    integ,
    blocked_export_paths
) {
    if (
        !length(req_exports) ||
            is.na(integ$size) ||
            !is.finite(integ$size) ||
            is.na(integ$sha) ||
            !nzchar(integ$sha)
    ) {
        return(FALSE)
    }
    if (any(req_exports == int_norm)) {
        return(FALSE)
    }
    if (
        length(blocked_export_paths) &&
            any(vapply(
                req_exports,
                function(ep) {
                    ep %in%
                        blocked_export_paths ||
                        any(startsWith(ep, paste0(blocked_export_paths, "/")))
                },
                logical(1L),
                USE.NAMES = FALSE
            ))
    ) {
        return(FALSE)
    }
    info_exp <- file.info(req_exports, extra_cols = FALSE)
    all(!is.na(info_exp$isdir) & !(info_exp$isdir %in% TRUE)) &&
        all(
            !is.na(info_exp$size) &
                as.numeric(info_exp$size) == integ$size
        )
}
# }}}

# Verify a single external EPW delivery copy against manifest integrity and the
# internal EPW SHA-256 digest while hashing each path at most once.
# shift_prune__verify_export_copy {{{
shift_prune__verify_export_copy <- function(
    exp_abs,
    int_sha,
    integ
) {
    exp_sha <- tryCatch(
        tolower(store_hash_file(exp_abs, "sha256")),
        error = function(e) NA_character_
    )
    if (is.na(exp_sha) || !identical(exp_sha, int_sha)) {
        return(FALSE)
    }
    if (identical(tolower(integ$hash_type), "sha256")) {
        return(identical(exp_sha, tolower(integ$sha)))
    }
    alt_sha <- tryCatch(
        tolower(store_hash_file(exp_abs, integ$hash_type)),
        error = function(e) NA_character_
    )
    !is.na(alt_sha) && identical(alt_sha, tolower(integ$sha))
}
# }}}

# Look up all distinct external export paths required for one internal epw_output
# row from the precomputed per-run delivery index, returning NULL when any
# referencing run lacks an external delivery copy.
# shift_prune__required_export_paths {{{
shift_prune__required_export_paths <- function(
    row_k,
    delivery_index,
    allow_missing_run_export = FALSE
) {
    target_oid <- state__chr1(row_k[["output_id"]][[1L]])
    if (
        !isTRUE(allow_missing_run_export) &&
            !is.na(target_oid) &&
            nzchar(target_oid) &&
            target_oid %in% delivery_index$unexported_oids
    ) {
        return(NULL)
    }
    run_paths <- if (
        !is.na(target_oid) &&
            nzchar(target_oid) &&
            target_oid %in% names(delivery_index$exports_by_oid)
    ) {
        delivery_index$exports_by_oid[[target_oid]]
    } else {
        character()
    }
    exp_raw <- state__chr1(row_k[["export_path"]][[1L]])
    exp_norm <- if (!is.na(exp_raw) && nzchar(exp_raw)) {
        normalizePath(path.expand(exp_raw), winslash = "/", mustWork = FALSE)
    } else {
        character()
    }
    out <- collapse::funique(c(run_paths, exp_norm), sort = FALSE)
    if (length(out)) {
        return(out)
    }
    if (isTRUE(allow_missing_run_export)) {
        return(character())
    }
    NULL
}
# }}}

# Prune redundant store-internal EPW copies only when every referencing run's
# external delivery exists on disk and passes full SHA-256 verification against
# both the manifest and the internal EPW copy.
# shift_prune__scope_exported_outputs {{{
shift_prune__scope_exported_outputs <- function(
    store,
    conn,
    tables,
    store_path,
    target_ids,
    dry_run,
    cutoff,
    active,
    now,
    blocked_export_paths = character()
) {
    empty <- list(items = shift_prune__empty_items(), skipped_active = 0L)
    if (!"epw_output" %in% tables) {
        return(empty)
    }
    if (!is.null(target_ids) && !length(target_ids$output_ids)) {
        return(empty)
    }
    if (isTRUE(active$active_batch_unknown)) {
        return(list(items = shift_prune__empty_items(), skipped_active = 1L))
    }
    full_table_outs <- NULL
    rows <- if (!is.null(target_ids)) {
        store_catalog__read_in(
            conn,
            "epw_output",
            "output_id",
            target_ids$output_ids
        )
    } else {
        full_table_outs <- data.table::as.data.table(ddb_read_table(
            conn,
            "epw_output"
        ))
        full_table_outs
    }
    rows <- store_catalog__normalize_storage_state(
        rows,
        default_state = "internal",
        include_export = TRUE
    )
    if (!nrow(rows)) {
        return(empty)
    }
    rows <- rows[rows[["storage_state"]] == "internal"]
    if (!nrow(rows)) {
        return(empty)
    }
    is_act <- shift_prune__output_blocked_mask(rows, active)
    skipped <- sum(is_act)
    rows <- rows[!is_act]
    if (!nrow(rows)) {
        return(list(
            items = shift_prune__empty_items(),
            skipped_active = skipped
        ))
    }

    rel_p <- as.character(rows[["path"]])
    has_rel <- !is.na(rel_p) & nzchar(rel_p)
    rows <- rows[has_rel]
    if (!nrow(rows)) {
        return(list(
            items = shift_prune__empty_items(),
            skipped_active = skipped
        ))
    }
    abs_int <- vapply(
        rows[["path"]],
        store_abs_path,
        character(1L),
        root = store_path,
        USE.NAMES = FALSE
    )
    in_store <- shift_prune__path_in_subtree(
        abs_int,
        file.path(store_path, "outputs"),
        store_path = store_path,
        expected_rel = "outputs"
    )
    rows <- rows[in_store]
    abs_int <- abs_int[in_store]
    if (!nrow(rows)) {
        return(list(
            items = shift_prune__empty_items(),
            skipped_active = skipped
        ))
    }
    st <- shift_prune__stat_filter(abs_int, cutoff)
    keep <- st$keep
    rows <- rows[keep]
    abs_int <- abs_int[keep]
    sizes <- st$size[keep]
    if (!nrow(rows)) {
        return(list(
            items = shift_prune__empty_items(),
            skipped_active = skipped
        ))
    }

    # Preload full epw_output once to map store-wide delivery paths and detect
    # any co-owning internal output rows sharing the same canonical file path.
    if (is.null(full_table_outs)) {
        full_table_outs <- data.table::as.data.table(ddb_read_table(
            conn,
            "epw_output"
        ))
    }
    full_outs_norm <- store_catalog__normalize_storage_state(
        full_table_outs,
        default_state = "internal",
        include_export = TRUE
    )
    all_delivery_paths <- shift_prune__collect_delivery_paths(
        conn,
        tables,
        store_path,
        all_outs = full_outs_norm,
        include_internal_step_paths = FALSE
    )

    live_internal <- full_outs_norm[
        full_outs_norm[["storage_state"]] == "internal" &
            !is.na(full_outs_norm[["path"]]) &
            nzchar(full_outs_norm[["path"]])
    ]
    owners_by_int_path <- list()
    if (nrow(live_internal)) {
        live_norms <- normalizePath(
            vapply(
                live_internal[["path"]],
                store_abs_path,
                character(1L),
                root = store_path,
                USE.NAMES = FALSE
            ),
            winslash = "/",
            mustWork = FALSE
        )
        owners_by_int_path <- split(live_internal, live_norms)
    }

    cand_norms <- normalizePath(abs_int, winslash = "/", mustWork = FALSE)
    matched_owners <- owners_by_int_path[intersect(
        collapse::funique(cand_norms, sort = FALSE),
        names(owners_by_int_path)
    )]
    co_owner_rows <- if (length(matched_owners)) {
        data.table::rbindlist(matched_owners, use.names = TRUE, fill = TRUE)
    } else {
        rows
    }

    cand_mids <- collapse::funique(
        state__chr_nonempty(c(
            rows[["morph_id"]],
            co_owner_rows[["morph_id"]]
        )),
        sort = FALSE
    )
    preload <- shift_prune__preload_output_maps(
        conn,
        tables,
        cand_mids,
        store_path = store_path,
        all_outs = full_outs_norm,
        extra_art_ids = c(rows[["artifact_id"]], co_owner_rows[["artifact_id"]])
    )

    cand_oids <- state__chr_nonempty(rows[["output_id"]])
    skipped_co_owner <- 0L
    keep_verified <- vapply(
        seq_len(nrow(rows)),
        function(k) {
            int_norm <- cand_norms[[k]]
            if (int_norm %in% all_delivery_paths) {
                return(FALSE)
            }
            owners_k <- if (int_norm %in% names(owners_by_int_path)) {
                owners_by_int_path[[int_norm]]
            } else {
                rows[k]
            }
            # Never delete an internal file if any active, resumable, or
            # out-of-target output registration shares the same physical EPW path.
            owner_blocked <- shift_prune__output_blocked_mask(owners_k, active)
            if (any(owner_blocked)) {
                skipped_co_owner <<- skipped_co_owner + 1L
                return(FALSE)
            }
            if (any(!(owners_k[["output_id"]] %in% cand_oids))) {
                return(FALSE)
            }
            n_own <- nrow(owners_k)
            owner_reqs <- vector("list", n_own)
            owner_integs <- vector("list", n_own)
            for (j in seq_len(n_own)) {
                row_j <- owners_k[j]
                req_j <- shift_prune__required_export_paths(
                    row_j,
                    delivery_index = preload$delivery_index,
                    allow_missing_run_export = FALSE
                )
                if (is.null(req_j) || !length(req_j)) {
                    return(FALSE)
                }
                integ_j <- shift_prune__resolve_output_integrity(
                    row_j,
                    preload$art_map
                )
                if (
                    !shift_prune__export_candidates_stat_ok(
                        req_exports = req_j,
                        int_norm = int_norm,
                        integ = integ_j,
                        blocked_export_paths = blocked_export_paths
                    )
                ) {
                    return(FALSE)
                }
                owner_reqs[[j]] <- req_j
                owner_integs[[j]] <- integ_j
            }
            int_sha <- tryCatch(
                tolower(store_hash_file(int_norm, "sha256")),
                error = function(e) NA_character_
            )
            if (is.na(int_sha) || !nzchar(int_sha)) {
                return(FALSE)
            }
            for (j in seq_len(n_own)) {
                if (
                    !all(vapply(
                        owner_reqs[[j]],
                        shift_prune__verify_export_copy,
                        logical(1L),
                        int_sha = int_sha,
                        integ = owner_integs[[j]],
                        USE.NAMES = FALSE
                    ))
                ) {
                    return(FALSE)
                }
            }
            TRUE
        },
        logical(1L),
        USE.NAMES = FALSE
    )
    rows <- rows[keep_verified]
    abs_int <- abs_int[keep_verified]
    norm_keep <- cand_norms[keep_verified]
    sizes <- sizes[keep_verified]
    skipped <- skipped + skipped_co_owner
    if (!nrow(rows)) {
        return(list(
            items = shift_prune__empty_items(),
            skipped_active = skipped
        ))
    }
    dup_int <- duplicated(norm_keep)
    sizes[dup_int] <- 0

    pruned <- rep.int(FALSE, nrow(rows))
    if (!isTRUE(dry_run)) {
        store__with_store_lock(store, {
            shift_prune__unlink_entries(
                abs_int[!dup_int],
                recursive = FALSE,
                store_path = store_path
            )
            pruned <- !file.exists(abs_int)
            pruned_idx <- collapse::whichv(pruned, TRUE)
            if (length(pruned_idx)) {
                mark_arts <- collapse::funique(
                    state__chr_nonempty(rows[["artifact_id"]][pruned_idx]),
                    sort = FALSE
                )
                store_catalog__with_tx(store, {
                    store_catalog__mark_pruned(
                        store,
                        "epw_output",
                        "output_id",
                        rows[["output_id"]][pruned_idx],
                        pruned_at = now
                    )
                    if (length(mark_arts)) {
                        store_catalog__mark_pruned(
                            store,
                            "artifact",
                            "artifact_id",
                            mark_arts,
                            pruned_at = now
                        )
                    }
                })
            }
        })
    }
    items <- data.table::data.table(
        scope = "exported_outputs",
        action = if (isTRUE(dry_run)) {
            "prune_internal_epw"
        } else {
            "pruned_internal_epw"
        },
        path = normalizePath(abs_int, winslash = "/", mustWork = FALSE),
        relative_path = as.character(rows[["path"]]),
        id = as.character(rows[["output_id"]]),
        artifact_id = as.character(rows[["artifact_id"]]),
        size = sizes,
        pruned = pruned,
        dry_run = isTRUE(dry_run)
    )
    list(items = items, skipped_active = skipped)
}
# }}}

# Collect store-level temporary files under tmp/ and orphaned staging/temp files
# under outputs/ within managed subtrees without deleting symlinks outside or
# registered deliverables.
# shift_prune__scope_tmp {{{
# Deduplicate regular files by canonical target path and symlink aliases by
# link entry path so aliases are unlinked separately with zero extra byte count.
# shift_prune__select_unique_entries {{{
shift_prune__select_unique_entries <- function(
    target_norm,
    entry_p,
    is_link,
    sizes
) {
    reg_idx <- collapse::whichv(is_link, FALSE)
    link_idx <- collapse::whichv(is_link, TRUE)
    if (length(reg_idx)) {
        reg_idx <- reg_idx[!duplicated(target_norm[reg_idx])]
    }
    if (length(link_idx)) {
        link_idx <- link_idx[!duplicated(entry_p[link_idx])]
    }
    list(
        paths = c(entry_p[link_idx], target_norm[reg_idx]),
        sizes = c(rep.int(0, length(link_idx)), as.numeric(sizes[reg_idx]))
    )
}
# }}}

# Compute store-relative paths without dereferencing leaf symlink names.
# shift_prune__entry_rel_paths {{{
shift_prune__entry_rel_paths <- function(paths, store_path) {
    if (!length(paths)) {
        return(character())
    }
    store_norm <- sub(
        "/+$",
        "",
        normalizePath(store_path, winslash = "/", mustWork = TRUE)
    )
    store_pfx <- paste0(store_norm, "/")
    has_pfx <- startsWith(paths, store_pfx)
    out <- character(length(paths))
    if (any(has_pfx)) {
        out[has_pfx] <- substring(paths[has_pfx], nchar(store_pfx) + 1L)
    }
    if (any(!has_pfx)) {
        out[!has_pfx] <- vapply(
            paths[!has_pfx],
            store_rel_path,
            character(1L),
            root = store_path,
            USE.NAMES = FALSE
        )
    }
    out
}
# }}}

# Collect files inside tmp/ plus temporary export/process files under outputs/
# (excluding *.rds process metadata and protected paths) without creating dirs.
# shift_prune__scope_tmp {{{
shift_prune__scope_tmp <- function(
    store_path,
    target,
    dry_run,
    cutoff,
    active,
    get_protected_paths
) {
    empty <- list(items = shift_prune__empty_items(), skipped_active = 0L)
    if (!identical(target$mode, "store")) {
        return(empty)
    }
    if (isTRUE(active$has_any_active)) {
        return(list(items = shift_prune__empty_items(), skipped_active = 1L))
    }

    tmp_root <- file.path(store_path, "tmp")
    f_tmp <- if (
        isTRUE(shift_prune__managed_root_ok(tmp_root, store_path, "tmp"))
    ) {
        cand <- list.files(
            tmp_root,
            all.files = TRUE,
            no.. = TRUE,
            full.names = TRUE,
            recursive = TRUE
        )
        cand <- cand[!dir.exists(cand)]
        cand[shift_prune__path_in_subtree(
            cand,
            tmp_root,
            store_path = store_path,
            expected_rel = "tmp"
        )]
    } else {
        character()
    }

    out_root <- file.path(store_path, "outputs")
    f_out <- if (
        isTRUE(shift_prune__managed_root_ok(out_root, store_path, "outputs"))
    ) {
        cand <- list.files(
            out_root,
            all.files = TRUE,
            no.. = TRUE,
            full.names = TRUE,
            recursive = TRUE
        )
        cand <- cand[!dir.exists(cand)]
        bn <- basename(cand)
        is_temp_artifact <- startsWith(bn, ".tmp-export-") |
            startsWith(bn, "epw-write-") |
            (startsWith(bn, "process-") & !endsWith(bn, ".rds")) |
            endsWith(bn, ".tmp")
        cand <- cand[is_temp_artifact]
        cand[shift_prune__path_in_subtree(
            cand,
            out_root,
            store_path = store_path,
            expected_rel = "outputs"
        )]
    } else {
        character()
    }

    all_paths <- c(f_tmp, f_out)
    if (!length(all_paths)) {
        return(empty)
    }
    protected_paths <- get_protected_paths()
    target_norm <- normalizePath(all_paths, winslash = "/", mustWork = FALSE)
    keep_prot <- !(target_norm %in% protected_paths)
    all_paths <- all_paths[keep_prot]
    target_norm <- target_norm[keep_prot]
    if (!length(all_paths)) {
        return(empty)
    }

    st <- shift_prune__stat_filter(all_paths, cutoff)
    keep <- st$keep
    all_paths <- all_paths[keep]
    target_norm <- target_norm[keep]
    sizes <- st$size[keep]
    if (!length(all_paths)) {
        return(empty)
    }

    rl <- Sys.readlink(all_paths)
    is_link <- !is.na(rl) & nzchar(rl)
    entry_p <- shift_prune__entry_paths(all_paths)
    sel <- shift_prune__select_unique_entries(
        target_norm = target_norm,
        entry_p = entry_p,
        is_link = is_link,
        sizes = sizes
    )
    report_paths <- sel$paths
    report_sizes <- sel$sizes
    if (!length(report_paths)) {
        return(empty)
    }

    pruned <- rep.int(FALSE, length(report_paths))
    if (!isTRUE(dry_run)) {
        pruned <- shift_prune__unlink_entries(
            report_paths,
            recursive = FALSE,
            store_path = store_path
        )
    }
    action_label <- if (isTRUE(dry_run)) "delete_file" else "deleted_file"
    items <- data.table::data.table(
        scope = "tmp",
        action = action_label,
        path = report_paths,
        relative_path = shift_prune__entry_rel_paths(
            report_paths,
            store_path = store_path
        ),
        id = NA_character_,
        artifact_id = NA_character_,
        size = report_sizes,
        pruned = pruned,
        dry_run = isTRUE(dry_run)
    )
    list(items = items, skipped_active = 0L)
}
# }}}

# Map untracked files inside downloads/ (excluding _downloader/, symlinks outside,
# registered catalog/artifacts, and EPW deliveries) into the unified schema.
# shift_prune__scope_untracked_files {{{
shift_prune__scope_untracked_files <- function(
    conn,
    tables,
    store_path,
    target,
    dry_run,
    cutoff,
    active,
    get_protected_paths
) {
    empty <- list(items = shift_prune__empty_items(), skipped_active = 0L)
    if (!identical(target$mode, "store")) {
        return(empty)
    }
    if (isTRUE(active$has_any_active)) {
        return(list(items = shift_prune__empty_items(), skipped_active = 1L))
    }
    if (!all(c("artifact", "file_catalog") %in% tables)) {
        return(empty)
    }
    priv <- shift_prune__ro_private(conn, store_path)
    dl_dir <- priv$download_dir
    if (
        !isTRUE(shift_prune__managed_root_ok(dl_dir, store_path, "downloads"))
    ) {
        return(empty)
    }
    cand <- list.files(
        dl_dir,
        recursive = TRUE,
        full.names = TRUE,
        all.files = TRUE,
        no.. = TRUE
    )
    cand <- cand[file.exists(cand) & !dir.exists(cand)]
    # Enforce canonical containment inside downloads/ and store_path BEFORE
    # computing relative paths so external symlinks cannot abort discovery.
    cand <- cand[shift_prune__path_in_subtree(
        cand,
        dl_dir,
        store_path = store_path,
        expected_rel = "downloads"
    )]
    if (!length(cand)) {
        return(empty)
    }
    target_norm <- normalizePath(cand, winslash = "/", mustWork = FALSE)
    dl_mgmt_prefix <- paste0(
        normalizePath(
            file.path(dl_dir, "_downloader"),
            winslash = "/",
            mustWork = FALSE
        ),
        "/"
    )
    keep_dl <- !startsWith(target_norm, dl_mgmt_prefix)
    cand <- cand[keep_dl]
    target_norm <- target_norm[keep_dl]
    if (!length(cand)) {
        return(empty)
    }
    registered <- store_download__registered_paths(priv)
    registered_paths <- collapse::funique(
        state__chr_nonempty(registered[["path"]]),
        sort = FALSE
    )
    dl_target_paths <- shift_prune__downloader_target_paths(store_path)
    if (is.null(dl_target_paths)) {
        return(list(items = shift_prune__empty_items(), skipped_active = 1L))
    }
    excluded_paths <- collapse::funique(
        c(registered_paths, dl_target_paths, get_protected_paths()),
        sort = FALSE
    )
    entry_p <- shift_prune__entry_paths(cand)
    keep_unprot <- !(target_norm %in% excluded_paths) &
        !(entry_p %in% excluded_paths)
    cand <- cand[keep_unprot]
    target_norm <- target_norm[keep_unprot]
    entry_p <- entry_p[keep_unprot]
    if (!length(cand)) {
        return(empty)
    }
    st <- shift_prune__stat_filter(cand, cutoff)
    keep_st <- st$keep
    cand <- cand[keep_st]
    target_norm <- target_norm[keep_st]
    entry_p <- entry_p[keep_st]
    sizes <- st$size[keep_st]
    if (!length(cand)) {
        return(empty)
    }
    rl <- Sys.readlink(cand)
    is_link <- !is.na(rl) & nzchar(rl)
    sel <- shift_prune__select_unique_entries(
        target_norm = target_norm,
        entry_p = entry_p,
        is_link = is_link,
        sizes = sizes
    )
    report_paths <- sel$paths
    report_sizes <- sel$sizes
    if (!length(report_paths)) {
        return(empty)
    }
    pruned <- rep.int(FALSE, length(report_paths))
    if (!isTRUE(dry_run)) {
        pruned <- shift_prune__unlink_entries(
            report_paths,
            recursive = FALSE,
            store_path = store_path
        )
    }
    items <- data.table::data.table(
        scope = "untracked_files",
        action = if (isTRUE(dry_run)) "delete_file" else "deleted_file",
        path = report_paths,
        relative_path = shift_prune__entry_rel_paths(
            report_paths,
            store_path = store_path
        ),
        id = NA_character_,
        artifact_id = NA_character_,
        size = report_sizes,
        pruned = pruned,
        dry_run = isTRUE(dry_run)
    )
    list(items = items, skipped_active = 0L)
}
# }}}

# Prune store-wide orphan ESGF file records (and their unlinked local NetCDFs)
# not referenced by any extraction plan/lineage, honoring older_than and
# keeping records when physical unlinking fails.
# shift_prune__scope_orphan_records {{{
shift_prune__scope_orphan_records <- function(
    store,
    conn,
    tables,
    store_path,
    target,
    dry_run,
    cutoff,
    active,
    now = state__now_utc()
) {
    empty <- list(items = shift_prune__empty_items(), skipped_active = 0L)
    if (!identical(target$mode, "store")) {
        return(empty)
    }
    if (isTRUE(active$has_any_active)) {
        return(list(items = shift_prune__empty_items(), skipped_active = 1L))
    }
    if (!all(c("esg_file", "esg_query_file") %in% tables)) {
        return(empty)
    }
    priv <- if (!is.null(store)) {
        store__private(store)
    } else {
        shift_prune__ro_private(conn, store_path)
    }
    orphans <- store_catalog__orphaned_files(priv)
    if (!nrow(orphans)) {
        return(empty)
    }

    # Exclude file_keys still referenced by extraction plans, grid sources, or
    # extraction results even when their originating search query was deleted.
    ext_ref_tables <- intersect(
        c("extraction_plan", "extraction_grid_source", "extraction_result"),
        tables
    )
    if (length(ext_ref_tables)) {
        ref_chunks <- lapply(ext_ref_tables, function(tbl) {
            dt <- ddb_query(
                conn,
                sprintf(
                    "SELECT DISTINCT file_key FROM %s WHERE file_key IS NOT NULL AND file_key <> ''",
                    ddb_ident(conn, tbl)
                )
            )
            if (nrow(dt)) as.character(dt[["file_key"]]) else character()
        })
        ext_keys <- collapse::funique(
            state__chr_nonempty(unlist(ref_chunks, use.names = FALSE)),
            sort = FALSE
        )
        if (length(ext_keys)) {
            orphans <- orphans[!orphans[["file_key"]] %in% ext_keys]
            if (!nrow(orphans)) {
                return(empty)
            }
        }
    }

    # Stat orphan local files BEFORE unlinking so sizes and mtimes remain intact.
    st <- shift_prune__stat_filter(orphans[["local_file"]], cutoff = NULL)
    has_local <- (orphans[["local_exists"]] %in% TRUE) & st$exists
    local_norm <- rep.int(NA_character_, nrow(orphans))
    if (any(has_local)) {
        local_norm[has_local] <- normalizePath(
            orphans[["local_file"]][has_local],
            winslash = "/",
            mustWork = FALSE
        )
    }
    raw_sizes <- st$size

    # Apply older_than cutoff BEFORE collecting surviving registrations so
    # younger orphans skipped by older_than keep any shared NetCDF or
    # local_artifact_id protected and available for artifact re-homing.
    if (!is.null(cutoff)) {
        keep <- rep.int(FALSE, nrow(orphans))
        keep[has_local] <- !is.na(st$mtime[has_local]) &
            st$mtime[has_local] <= cutoff
        if (any(!has_local)) {
            missing_keys <- orphans[["file_key"]][!has_local]
            esg_rows <- store_catalog__read_in(
                conn,
                "esg_file",
                "file_key",
                missing_keys
            )
            m <- match(missing_keys, esg_rows[["file_key"]])
            ts_raw <- esg_rows[["updated_at"]][m]
            na_ts <- is.na(ts_raw)
            if (any(na_ts)) {
                ts_raw[na_ts] <- esg_rows[["created_at"]][m][na_ts]
            }
            ts <- as.POSIXct(ts_raw, tz = "UTC")
            keep[!has_local] <- !is.na(ts) & ts <= cutoff
        }
        orphans <- orphans[keep]
        has_local <- has_local[keep]
        local_norm <- local_norm[keep]
        raw_sizes <- raw_sizes[keep]
        if (!nrow(orphans)) {
            return(empty)
        }
    }

    # Check whether another non-orphan or cutoff-skipped registration owns the
    # same local file so cleaning one orphaned file_key never deletes a shared
    # NetCDF on disk.
    orph_keys <- collapse::funique(
        state__chr_nonempty(orphans[["file_key"]]),
        sort = FALSE
    )
    orph_art_ids <- if ("local_artifact_id" %in% names(orphans)) {
        collapse::funique(
            state__chr_nonempty(orphans[["local_artifact_id"]]),
            sort = FALSE
        )
    } else {
        character()
    }
    surv_chunks <- vector("list", 3L)
    surv_art_chunks <- vector("list", 2L)
    surv_fk_by_aid <- character()
    surv_fk_by_path <- character()
    abs_surv <- function(vals) {
        vals <- state__chr_nonempty(vals)
        if (!length(vals)) {
            return(character())
        }
        abs_v <- vapply(
            vals,
            store_abs_path,
            character(1L),
            root = store_path,
            USE.NAMES = FALSE
        )
        normalizePath(abs_v, winslash = "/", mustWork = FALSE)
    }
    record_surv_map <- function(tbl_rows, keep_mask) {
        if (!any(keep_mask)) {
            return(invisible(NULL))
        }
        sub_r <- tbl_rows[keep_mask]
        fks <- as.character(sub_r[["file_key"]])
        ok_fk <- !is.na(fks) & nzchar(fks)
        if (!any(ok_fk)) {
            return(invisible(NULL))
        }
        if ("local_artifact_id" %in% names(sub_r)) {
            aids <- as.character(sub_r[["local_artifact_id"]][ok_fk])
            ok_aid <- !is.na(aids) & nzchar(aids)
            if (any(ok_aid)) {
                new_map <- stats::setNames(fks[ok_fk][ok_aid], aids[ok_aid])
                surv_fk_by_aid <<- c(
                    surv_fk_by_aid,
                    new_map[setdiff(names(new_map), names(surv_fk_by_aid))]
                )
            }
        }
        if ("local_path" %in% names(sub_r)) {
            lps <- as.character(sub_r[["local_path"]][ok_fk])
            ok_lp <- !is.na(lps) & nzchar(lps)
            if (any(ok_lp)) {
                lp_norm <- abs_surv(lps[ok_lp])
                new_map <- stats::setNames(fks[ok_fk][ok_lp], lp_norm)
                surv_fk_by_path <<- c(
                    surv_fk_by_path,
                    new_map[setdiff(names(new_map), names(surv_fk_by_path))]
                )
            }
        }
        invisible(NULL)
    }
    if ("esg_file" %in% tables) {
        ef <- data.table::as.data.table(ddb_read_table(conn, "esg_file"))
        if (nrow(ef) && "local_path" %in% names(ef)) {
            ef_keep <- !(as.character(ef[["file_key"]]) %in% orph_keys)
            surv_chunks[[1L]] <- abs_surv(ef[["local_path"]][ef_keep])
            if ("local_artifact_id" %in% names(ef)) {
                surv_art_chunks[[1L]] <- state__chr_nonempty(
                    ef[["local_artifact_id"]][ef_keep]
                )
            }
            record_surv_map(ef, ef_keep)
        }
    }
    if ("file_catalog" %in% tables) {
        fc <- data.table::as.data.table(ddb_read_table(conn, "file_catalog"))
        if (nrow(fc) && "local_path" %in% names(fc)) {
            fc_keep <- if ("file_key" %in% names(fc)) {
                !(as.character(fc[["file_key"]]) %in% orph_keys)
            } else {
                rep.int(TRUE, nrow(fc))
            }
            surv_chunks[[2L]] <- abs_surv(fc[["local_path"]][fc_keep])
            if ("local_artifact_id" %in% names(fc)) {
                surv_art_chunks[[2L]] <- state__chr_nonempty(
                    fc[["local_artifact_id"]][fc_keep]
                )
            }
            if ("file_key" %in% names(fc)) {
                record_surv_map(fc, fc_keep)
            }
        }
    }
    surv_art_ids <- collapse::funique(
        unlist(surv_art_chunks, use.names = FALSE),
        sort = FALSE
    )
    excl_art_ids <- setdiff(orph_art_ids, surv_art_ids)
    if ("artifact" %in% tables) {
        arts <- data.table::as.data.table(ddb_read_table(conn, "artifact"))
        if (nrow(arts) && "relative_path" %in% names(arts)) {
            st_col <- if ("storage_state" %in% names(arts)) {
                as.character(arts[["storage_state"]])
            } else {
                rep.int("internal", nrow(arts))
            }
            live_art <- is.na(st_col) | st_col != "pruned"
            fk_ok <- if ("file_key" %in% names(arts)) {
                fk_col <- as.character(arts[["file_key"]])
                is.na(fk_col) | !nzchar(fk_col) | !(fk_col %in% orph_keys)
            } else {
                rep.int(TRUE, nrow(arts))
            }
            aid_ok <- if (
                "artifact_id" %in% names(arts) && length(excl_art_ids)
            ) {
                !(as.character(arts[["artifact_id"]]) %in% excl_art_ids)
            } else {
                rep.int(TRUE, nrow(arts))
            }
            in_surv_art <- if (
                "artifact_id" %in% names(arts) && length(surv_art_ids)
            ) {
                as.character(arts[["artifact_id"]]) %in% surv_art_ids
            } else {
                rep.int(FALSE, nrow(arts))
            }
            art_keep <- live_art & (in_surv_art | (fk_ok & aid_ok))
            surv_chunks[[3L]] <- abs_surv(arts[["relative_path"]][art_keep])
        }
    }
    surviving_paths <- collapse::funique(
        state__chr_nonempty(unlist(surv_chunks, use.names = FALSE)),
        sort = FALSE
    )

    in_store <- rep.int(FALSE, nrow(orphans))
    if (any(has_local)) {
        in_store[has_local] <- shift_prune__path_in_subtree(
            orphans[["local_file"]][has_local],
            store_path
        )
    }
    shared_path <- has_local & (local_norm %in% surviving_paths)
    dup_local <- rep.int(FALSE, nrow(orphans))
    if (any(has_local & in_store & !shared_path)) {
        unshared_idx <- which(has_local & in_store & !shared_path)
        dup_local[unshared_idx] <- duplicated(local_norm[unshared_idx])
    }
    should_unlink <- has_local & in_store & !shared_path & !dup_local
    sizes <- data.table::fifelse(should_unlink, raw_sizes, 0)

    pruned <- rep.int(FALSE, nrow(orphans))
    if (!isTRUE(dry_run)) {
        store__with_store_lock(store, {
            if (any(should_unlink)) {
                shift_prune__unlink_entries(
                    orphans[["local_file"]][should_unlink],
                    recursive = FALSE,
                    store_path = store_path
                )
            }
            unshared_need_del <- has_local & in_store & !shared_path
            local_gone <- rep.int(TRUE, nrow(orphans))
            if (any(unshared_need_del)) {
                local_gone[unshared_need_del] <- !file.exists(
                    orphans[["local_file"]][unshared_need_del]
                )
            }
            can_remove_record <- !unshared_need_del | local_gone
            removed <- rep.int(FALSE, nrow(orphans))
            store_catalog__with_tx(store, {
                if (any(can_remove_record)) {
                    rem_keys <- orphans[["file_key"]][can_remove_record]
                    # Re-home any surviving shared artifact row before
                    # remove_file_records() deletes artifacts keyed by rem_keys.
                    if ("artifact" %in% tables) {
                        shared_arts <- store_catalog__read_in(
                            conn,
                            "artifact",
                            "file_key",
                            rem_keys,
                            extra_where = "kind = 'netcdf'"
                        )
                        if (nrow(shared_arts)) {
                            for (j in seq_len(nrow(shared_arts))) {
                                aid_j <- state__chr1(shared_arts[[
                                    "artifact_id"
                                ]][[
                                    j
                                ]])
                                rel_j <- state__chr1(shared_arts[[
                                    "relative_path"
                                ]][[j]])
                                norm_j <- if (!is.na(rel_j) && nzchar(rel_j)) {
                                    abs_surv(rel_j)[[1L]]
                                } else {
                                    NA_character_
                                }
                                is_surv <- (!is.na(aid_j) &&
                                    aid_j %in% surv_art_ids) ||
                                    (!is.na(norm_j) &&
                                        norm_j %in% surviving_paths)
                                if (is_surv) {
                                    new_fk <- if (
                                        !is.na(aid_j) &&
                                            aid_j %in% names(surv_fk_by_aid)
                                    ) {
                                        surv_fk_by_aid[[aid_j]]
                                    } else if (
                                        !is.na(norm_j) &&
                                            norm_j %in% names(surv_fk_by_path)
                                    ) {
                                        surv_fk_by_path[[norm_j]]
                                    } else {
                                        NA_character_
                                    }
                                    if (is.na(new_fk) || !nzchar(new_fk)) {
                                        ddb_exec(
                                            conn,
                                            sprintf(
                                                "UPDATE artifact SET file_key = NULL WHERE artifact_id = %s",
                                                ddb_literal(conn, aid_j)
                                            )
                                        )
                                    } else {
                                        ddb_exec(
                                            conn,
                                            sprintf(
                                                "UPDATE artifact SET file_key = %s WHERE artifact_id = %s",
                                                ddb_literal(conn, new_fk),
                                                ddb_literal(conn, aid_j)
                                            )
                                        )
                                    }
                                }
                            }
                        }
                    }
                    result <- store_catalog__remove_file_records(
                        priv,
                        rem_keys,
                        delete_local = FALSE,
                        force = TRUE
                    )
                    removed <- (orphans[["file_key"]] %in%
                        result[["file_key"]]) &
                        can_remove_record
                }
                if (
                    "artifact" %in%
                        tables &&
                        "local_artifact_id" %in% names(orphans)
                ) {
                    unshared_del_aids <- collapse::funique(
                        state__chr_nonempty(orphans[["local_artifact_id"]][
                            unshared_need_del & local_gone & removed
                        ]),
                        sort = FALSE
                    )
                    dangling_aids <- setdiff(unshared_del_aids, surv_art_ids)
                    if (length(dangling_aids)) {
                        still_arts <- store_catalog__read_in(
                            conn,
                            "artifact",
                            "artifact_id",
                            dangling_aids
                        )
                        if (nrow(still_arts)) {
                            store_catalog__mark_pruned(
                                store,
                                "artifact",
                                "artifact_id",
                                still_arts[["artifact_id"]],
                                pruned_at = now
                            )
                        }
                    }
                }
            })
            pruned <- (should_unlink & local_gone) |
                (!should_unlink & removed)
        })
    }
    items <- data.table::data.table(
        scope = "orphan_records",
        action = if (isTRUE(dry_run)) "remove_record" else "removed_record",
        path = as.character(orphans[["local_file"]]),
        relative_path = as.character(orphans[["local_path"]]),
        id = as.character(orphans[["file_key"]]),
        artifact_id = as.character(orphans[["local_artifact_id"]]),
        size = as.numeric(sizes),
        pruned = pruned,
        dry_run = isTRUE(dry_run)
    )
    list(items = items, skipped_active = 0L)
}
# }}}

# Prune opt-in process-*.rds morph provenance files and mark matching artifact
# rows as pruned while guarding active morph plans.
# shift_prune__scope_morph_process {{{
shift_prune__scope_morph_process <- function(
    store,
    conn,
    tables,
    store_path,
    target_ids,
    dry_run,
    cutoff,
    active,
    now
) {
    empty <- list(items = shift_prune__empty_items(), skipped_active = 0L)
    base_dir <- file.path(store_path, "outputs", "epw-morph")
    if (
        !isTRUE(shift_prune__managed_root_ok(
            base_dir,
            store_path,
            "outputs/epw-morph"
        ))
    ) {
        return(empty)
    }
    if (!is.null(target_ids) && !length(target_ids$morph_ids)) {
        return(empty)
    }
    if (isTRUE(active$active_batch_unknown)) {
        return(list(items = shift_prune__empty_items(), skipped_active = 1L))
    }
    scan_dirs <- if (!is.null(target_ids)) {
        cand <- file.path(base_dir, target_ids$morph_ids)
        cand[dir.exists(cand)]
    } else {
        base_dir
    }
    if (!length(scan_dirs)) {
        return(empty)
    }
    files <- unlist(
        lapply(scan_dirs, function(d) {
            list.files(
                d,
                pattern = "^process-.*\\.rds$",
                full.names = TRUE,
                recursive = TRUE
            )
        }),
        use.names = FALSE
    )
    files <- files[!dir.exists(files)]
    files <- files[shift_prune__path_in_subtree(
        files,
        base_dir,
        store_path = store_path,
        expected_rel = "outputs/epw-morph"
    )]
    if (!length(files)) {
        return(empty)
    }
    rel_from_morph <- vapply(
        files,
        store_rel_path,
        character(1L),
        root = base_dir,
        USE.NAMES = FALSE
    )
    morph_ids <- vapply(
        strsplit(rel_from_morph, "/", fixed = TRUE),
        function(parts) if (length(parts)) parts[[1L]] else NA_character_,
        character(1L),
        USE.NAMES = FALSE
    )
    is_act <- morph_ids %in% active$morph_ids
    skipped <- sum(is_act)
    files <- files[!is_act]
    if (!length(files)) {
        return(list(
            items = shift_prune__empty_items(),
            skipped_active = skipped
        ))
    }
    st <- shift_prune__stat_filter(files, cutoff)
    keep <- st$keep
    files <- files[keep]
    sizes <- st$size[keep]
    if (!length(files)) {
        return(list(
            items = shift_prune__empty_items(),
            skipped_active = skipped
        ))
    }

    rel_paths <- vapply(
        files,
        store_rel_path,
        character(1L),
        root = store_path,
        USE.NAMES = FALSE
    )
    art_ids <- rep.int(NA_character_, length(files))
    if ("artifact" %in% tables) {
        arts <- store_catalog__read_in(
            conn,
            "artifact",
            "relative_path",
            rel_paths
        )
        if (nrow(arts)) {
            m <- match(rel_paths, arts[["relative_path"]])
            has_m <- !is.na(m)
            art_ids[has_m] <- as.character(arts[["artifact_id"]][m[has_m]])
        }
    }

    pruned <- rep.int(FALSE, length(files))
    if (!isTRUE(dry_run)) {
        pruned <- shift_prune__unlink_and_mark_pruned(
            store = store,
            paths = files,
            store_path = store_path,
            artifact_ids = art_ids,
            now = now,
            remove_empty_parents = TRUE
        )
    }
    items <- data.table::data.table(
        scope = "morph_process",
        action = if (isTRUE(dry_run)) {
            "prune_morph_process"
        } else {
            "pruned_morph_process"
        },
        path = normalizePath(files, winslash = "/", mustWork = FALSE),
        relative_path = rel_paths,
        id = basename(files),
        artifact_id = art_ids,
        size = sizes,
        pruned = pruned,
        dry_run = isTRUE(dry_run)
    )
    list(items = items, skipped_active = skipped)
}
# }}}

# Prune opt-in extracted climate Parquet artifacts residing directly within
# store_path/extracts/, deduplicating multi-year extraction_result rows by file
# path while marking linked rows atomically under the manifest lock.
# shift_prune__scope_extracts {{{
shift_prune__scope_extracts <- function(
    store,
    conn,
    tables,
    store_path,
    target_ids,
    dry_run,
    cutoff,
    active,
    now
) {
    empty <- list(items = shift_prune__empty_items(), skipped_active = 0L)
    if (!"extraction_result" %in% tables) {
        return(empty)
    }
    extracts_root <- file.path(store_path, "extracts")
    if (
        !isTRUE(shift_prune__managed_root_ok(
            extracts_root,
            store_path,
            "extracts"
        ))
    ) {
        return(empty)
    }
    if (!is.null(target_ids) && !length(target_ids$plan_ids)) {
        return(empty)
    }
    if (isTRUE(active$active_batch_unknown)) {
        return(list(items = shift_prune__empty_items(), skipped_active = 1L))
    }
    all_ext_rows <- data.table::as.data.table(ddb_read_table(
        conn,
        "extraction_result"
    ))
    all_ext_rows <- store_catalog__normalize_storage_state(
        all_ext_rows,
        default_state = "internal",
        include_export = FALSE
    )
    if (!nrow(all_ext_rows)) {
        return(empty)
    }
    all_ext_rows <- all_ext_rows[all_ext_rows[["storage_state"]] == "internal"]
    if (!nrow(all_ext_rows)) {
        return(empty)
    }

    is_imported_all <- rep.int(FALSE, nrow(all_ext_rows))
    if ("artifact" %in% tables && "artifact_id" %in% names(all_ext_rows)) {
        ext_aids <- collapse::funique(
            state__chr_nonempty(all_ext_rows[["artifact_id"]]),
            sort = FALSE
        )
        if (length(ext_aids)) {
            ext_arts <- store_catalog__read_in(
                conn,
                "artifact",
                "artifact_id",
                ext_aids
            )
            if (nrow(ext_arts) && "metadata_json" %in% names(ext_arts)) {
                imported_flag <- vapply(
                    ext_arts[["metadata_json"]],
                    function(raw) {
                        meta <- shift_run_store__decode_json(
                            state__chr1(raw),
                            default = NULL,
                            strict = FALSE
                        )
                        if (!is.list(meta)) {
                            return(FALSE)
                        }
                        rcpt <- state__chr1(meta$extraction_receipt_sha256)
                        orig <- state__chr1(meta$original_artifact_id)
                        (!is.na(rcpt) && nzchar(rcpt)) ||
                            (!is.na(orig) && nzchar(orig))
                    },
                    logical(1L),
                    USE.NAMES = FALSE
                )
                imported_art_ids <- state__chr_nonempty(ext_arts[[
                    "artifact_id"
                ]][imported_flag])
                if (length(imported_art_ids)) {
                    is_imported_all <- all_ext_rows[["artifact_id"]] %in%
                        imported_art_ids
                }
            }
        }
    }

    is_act_all <- all_ext_rows[["plan_id"]] %in% active$plan_ids
    out_of_target_all <- if (!is.null(target_ids)) {
        !(all_ext_rows[["plan_id"]] %in% target_ids$plan_ids)
    } else {
        rep.int(FALSE, nrow(all_ext_rows))
    }
    raw_rel_all <- as.character(all_ext_rows[["output_path"]])
    has_raw_all <- !is.na(raw_rel_all) & nzchar(raw_rel_all)
    all_norm_paths <- rep.int(NA_character_, nrow(all_ext_rows))
    if (any(has_raw_all)) {
        raw_abs_all <- vapply(
            raw_rel_all[has_raw_all],
            store_abs_path,
            character(1L),
            root = store_path,
            USE.NAMES = FALSE
        )
        all_norm_paths[has_raw_all] <- normalizePath(
            raw_abs_all,
            winslash = "/",
            mustWork = FALSE
        )
    }

    # Protect any extract Parquet referenced by an active plan, zero-copy
    # imported receipt (even under extracts/), or out-of-target extraction plan.
    active_norm <- collapse::funique(
        state__chr_nonempty(all_norm_paths[is_act_all]),
        sort = FALSE
    )
    protected_norm <- collapse::funique(
        state__chr_nonempty(all_norm_paths[
            is_act_all | is_imported_all | out_of_target_all
        ]),
        sort = FALSE
    )
    rows <- all_ext_rows[!out_of_target_all]
    if (!nrow(rows)) {
        return(empty)
    }
    rows_norm <- all_norm_paths[!out_of_target_all]
    is_act <- rows[["plan_id"]] %in% active$plan_ids
    is_imported <- is_imported_all[!out_of_target_all]
    is_blocked_active <- is_act |
        (!is.na(rows_norm) & (rows_norm %in% active_norm))
    skipped <- length(collapse::funique(
        state__chr_nonempty(rows_norm[is_blocked_active]),
        sort = FALSE
    ))
    keep_cand <- !is_act &
        !is_imported &
        (is.na(rows_norm) | !(rows_norm %in% protected_norm))
    rows <- rows[keep_cand]
    rows_norm <- rows_norm[keep_cand]
    if (!nrow(rows)) {
        return(list(
            items = shift_prune__empty_items(),
            skipped_active = skipped
        ))
    }

    rel_p <- as.character(rows[["output_path"]])
    has_rel <- !is.na(rel_p) &
        nzchar(rel_p) &
        !is.na(rows_norm) &
        nzchar(rows_norm)
    rows <- rows[has_rel]
    rows_norm <- rows_norm[has_rel]
    if (!nrow(rows)) {
        return(list(
            items = shift_prune__empty_items(),
            skipped_active = skipped
        ))
    }
    keep_uniq <- !duplicated(rows_norm)
    uniq_rel <- as.character(rows[["output_path"]][keep_uniq])
    uniq_abs <- rows_norm[keep_uniq]
    # Zero-copy imported extracts live under their source child stores and
    # must never be physically unlinked by an importing parent store.
    owned_mask <- shift_prune__path_in_subtree(
        uniq_abs,
        extracts_root,
        store_path = store_path,
        expected_rel = "extracts"
    )
    uniq_rel <- uniq_rel[owned_mask]
    uniq_abs <- uniq_abs[owned_mask]
    if (!length(uniq_rel)) {
        return(list(
            items = shift_prune__empty_items(),
            skipped_active = skipped
        ))
    }
    st <- shift_prune__stat_filter(uniq_abs, cutoff)
    keep <- st$keep
    uniq_rel <- uniq_rel[keep]
    uniq_abs <- uniq_abs[keep]
    sizes <- st$size[keep]
    if (!length(uniq_rel)) {
        return(list(
            items = shift_prune__empty_items(),
            skipped_active = skipped
        ))
    }

    pruned <- rep.int(FALSE, length(uniq_rel))
    if (!isTRUE(dry_run)) {
        pruned <- shift_prune__unlink_and_mark_pruned(
            store = store,
            paths = uniq_abs,
            store_path = store_path,
            table = "extraction_result",
            id_col = "result_id",
            resolve_marks = function(pruned_idx) {
                affected <- rows[rows_norm %in% uniq_abs[pruned_idx]]
                list(
                    ids = affected[["result_id"]],
                    artifact_ids = affected[["artifact_id"]]
                )
            },
            now = now,
            remove_empty_parents = FALSE
        )
    }

    rep_idx <- match(uniq_abs, rows_norm)
    items <- data.table::data.table(
        scope = "extracts",
        action = if (isTRUE(dry_run)) "prune_extract" else "pruned_extract",
        path = normalizePath(uniq_abs, winslash = "/", mustWork = FALSE),
        relative_path = as.character(uniq_rel),
        id = as.character(rows[["plan_id"]][rep_idx]),
        artifact_id = as.character(rows[["artifact_id"]][rep_idx]),
        size = sizes,
        pruned = pruned,
        dry_run = isTRUE(dry_run)
    )
    list(items = items, skipped_active = skipped)
}
# }}}

# vim: fdm=marker :
