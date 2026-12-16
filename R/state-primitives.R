#' @include utils.R
NULL

# Operational state primitives shared across store, batch, execution, inspection,
# UI, and morphing workflows. Standalone downloader and cache modules stay
# decoupled so they can be copied independently.

# Schema-version tags & domain column-key vectors {{{

STATE_STORE_SCHEMA_VERSION <- "3.0.0"
STATE_EXTRACTION_RECEIPT_SCHEMA <- "epwshiftr-extraction-receipt-1"
STATE_PLAN_RECEIPT_SCHEMA <- "epwshiftr-plan-receipt-1"
STATE_BATCH_RECEIPT_VERSION <- 2L
STATE_SHIFT_PLAN_SCHEMA_VERSION <- 2L
STATE_SHIFT_PLAN_COVERAGE_VERSION <- 2L
STATE_SHIFT_STAGE_ENVELOPE_VERSION <- 1L
STATE_SHIFT_JOB_SPEC_VERSION <- 1L
STATE_SHIFT_LIVE_SNAPSHOT_VERSION <- 1L

STATE_STORE_EXCHANGE_PLAN_COLS <- c(
    "plan_id",
    "query_id",
    "file_key",
    "site_id",
    "variable_id",
    "lon",
    "lat",
    "method",
    "time_start",
    "time_stop"
)

STATE_STORE_EXCHANGE_FILE_COLS <- c(
    "file_key",
    "source_id",
    "experiment_id",
    "variant_label",
    "grid_label",
    "table_id",
    "variable_id",
    "title",
    "version",
    "tracking_id",
    "checksum",
    "checksum_type",
    "size"
)

STATE_STORE_EXCHANGE_QUERY_RUN_COLS <- c(
    "query_id",
    "result_type",
    "index_node",
    "time_filter_start",
    "time_filter_stop",
    "time_filter_method"
)

STATE_STORE_EXCHANGE_QUERY_FILE_COLS <- c(
    "link_id",
    "query_id",
    "file_key"
)

STATE_STORE_EXCHANGE_FILE_CATALOG_COLS <- c(
    "query_id",
    STATE_STORE_EXCHANGE_FILE_COLS
)

STATE_SHIFT_BATCH_IDENTITY_COLS <- c(
    "site_id",
    "child_key",
    "method",
    "scale",
    "reconstruction",
    "model",
    "member",
    "grid"
)

# }}}

# Canonical lifecycle status constants & folding {{{

# Highest-to-lowest severity/activity precedence used across batch folding,
# history inspection, and compact UI ordering so all observers agree.
STATE_STATUS_PRECEDENCE <- c(
    "unavailable",
    "failed",
    "blocked",
    "stopping",
    "running",
    "queued",
    "waiting",
    "planned",
    "partial",
    "cancelled",
    "completed"
)

# Persisted stage-level states emitted before or between workflow runs.
STATE_STAGE_STATUSES <- c(
    "new",
    "collected",
    "downloaded",
    "extracted",
    "morphed",
    "written"
)

STATE_ACTIVE_STATUSES <- c("queued", "running", "stopping")
STATE_LIVE_STATUSES <- c("completed", STATE_ACTIVE_STATUSES, "waiting")
STATE_TERMINAL_STATUSES <- c("completed", "partial", "failed", "cancelled")
STATE_WATCH_TERMINAL_STATUSES <- c("waiting", STATE_TERMINAL_STATUSES)

STATE_DOWNLOAD_TASK_STATUSES <- c(
    "queued",
    "downloading",
    "done",
    "error",
    "cancelled",
    "skipped"
)
STATE_DOWNLOAD_ACTIVE_STATUSES <- c("queued", "downloading")
STATE_DOWNLOAD_RETRYABLE_STATUSES <- c("error", "cancelled")

# Persisted artifact/output storage lifecycle states used across catalog
# tables, auto-reclaim paths, shift_inspect(), and shift_prune().
STATE_STORAGE_STATES <- c("internal", "external", "pruned")

# Fold a vector of child or run statuses into one canonical status using
# STATE_STATUS_PRECEDENCE. Missing or blank inputs become "unavailable" so
# unreadable receipts cannot be masked by "completed" or "planned".
# state__fold_status {{{
state__fold_status <- function(
    statuses,
    empty = "empty",
    unknown = "partial"
) {
    if (is.null(statuses) || !length(statuses)) {
        return(empty)
    }
    if (is.list(statuses)) {
        statuses <- vapply(
            statuses,
            state__chr1,
            character(1L),
            default = NA_character_,
            USE.NAMES = FALSE
        )
    } else {
        statuses <- as.character(statuses)
    }
    missing <- is.na(statuses) | !nzchar(trimws(statuses))
    if (any(missing)) {
        statuses[missing] <- "unavailable"
    }
    known <- c(STATE_STATUS_PRECEDENCE, STATE_STAGE_STATUSES)
    unrecognized <- !statuses %in% known
    if (any(unrecognized)) {
        statuses[unrecognized] <- unknown
    }
    uniq <- unique(statuses)
    if (length(uniq) == 1L) {
        return(uniq[[1L]])
    }
    non_prec <- !statuses %in% STATE_STATUS_PRECEDENCE
    if (any(non_prec)) {
        statuses[non_prec] <- unknown
    }
    selected <- STATE_STATUS_PRECEDENCE[
        STATE_STATUS_PRECEDENCE %in% statuses
    ]
    if (length(selected)) selected[[1L]] else unknown
}
# }}}

# }}}

# UTC clock, hashing, and scalar coercers {{{

# Return the current timestamp tagged with the target timezone (default UTC).
# state__now_utc {{{
state__now_utc <- function(tz = "UTC") {
    t <- Sys.time()
    attr(t, "tzone") <- tz
    t
}
# }}}

# Return a UTC POSIXct missing-value vector of length n for nullable DuckDB
# TIMESTAMP columns without repeating origin/tz boilerplate across callers.
# state__na_utc {{{
state__na_utc <- function(n = 1L, tz = "UTC") {
    rep(as.POSIXct(NA_real_, origin = "1970-01-01", tz = tz), n)
}
# }}}

# Compute file digest ("md5" or "sha256").
# state__checksum_file {{{
state__checksum_file <- function(path, algo = "sha256") {
    checkmate::assert_file_exists(path, access = "r")
    checkmate::assert_choice(algo, c("md5", "sha256"))

    out <- if (identical(algo, "sha256")) {
        tools::sha256sum(path)
    } else {
        tools::md5sum(path)
    }
    unname(as.character(out))
}
# }}}

# Compute raw byte digest ("md5" or "sha256").
# state__checksum_bytes {{{
state__checksum_bytes <- function(bytes, algo = "sha256") {
    if (!is.raw(bytes)) {
        stop("`bytes` must be a raw vector.", call. = FALSE)
    }
    checkmate::assert_choice(algo, c("md5", "sha256"))

    out <- if (identical(algo, "sha256")) {
        tools::sha256sum(bytes = bytes)
    } else {
        tools::md5sum(bytes = bytes)
    }
    unname(as.character(out))
}
# }}}

# Encode one value deterministically for store/morpher SHA-256 identity keys.
# state__hash_piece {{{
state__hash_piece <- function(x) {
    if (is.null(x)) {
        return("<NULL>")
    }

    x <- unlist(x, recursive = TRUE, use.names = FALSE)
    x <- as.character(x)
    x[is.na(x)] <- "<NA>"
    paste(x, collapse = "\r")
}
# }}}

# Compute the canonical SHA-256 hex digest over character-encoded arguments.
# state__hash {{{
state__hash <- function(...) {
    text <- paste(
        vapply(list(...), state__hash_piece, character(1L)),
        collapse = "\n"
    )
    state__checksum_bytes(charToRaw(text), "sha256")
}
# }}}

# Hash serialized R values directly so types, names, and numeric precision
# remain part of the digest (used by ERA5 reference-weather receipts).
# state__hash_object {{{
state__hash_object <- function(value, version = 2L, algo = "sha256") {
    state__checksum_bytes(
        serialize(value, NULL, version = version),
        algo = algo
    )
}
# }}}

# Coerce to scalar character preserving empty string "".
# state__chr1 {{{
state__chr1 <- function(x, default = NA_character_) {
    if (!length(x)) {
        return(default)
    }

    value <- x[[1L]]
    if (!length(value) || is.na(value[[1L]])) {
        return(default)
    }

    as.character(value[[1L]])
}
# }}}

# Coerce to non-empty scalar character, returning default on NULL, empty, NA, or "".
# state__nonempty_chr1 {{{
state__nonempty_chr1 <- function(x, default = NULL) {
    val <- state__chr1(x, default = NA_character_)
    if (is.na(val) || !nzchar(val)) {
        return(default)
    }
    val
}
# }}}

# Filter character elements to non-missing, non-empty values.
# state__chr_nonempty {{{
state__chr_nonempty <- function(x) {
    x <- as.character(x)
    x[!is.na(x) & nzchar(x)]
}
# }}}

# Vector-preserving character coercion with configurable NULL default.
# state__chr {{{
state__chr <- function(x, default = character()) {
    if (is.null(x)) {
        return(default)
    }
    x <- as.character(x)
    x[is.na(x)] <- NA_character_
    x
}
# }}}

# Flatten a list or vector into an unnamed character vector.
# state__chr_vec {{{
state__chr_vec <- function(x) {
    as.character(unlist(x, use.names = FALSE))
}
# }}}

# Coerce a scalar logical flag defaulting to FALSE on missing/empty inputs.
# state__flag {{{
state__flag <- function(x) {
    if (!length(x)) {
        return(FALSE)
    }
    value <- x[[1L]]
    if (!length(value) || is.list(value) || is.na(value[[1L]])) {
        return(FALSE)
    }

    isTRUE(as.logical(value[[1L]]))
}
# }}}

# Extract a named list element or return default when absent.
# state__pluck {{{
state__pluck <- function(x, name, default = NA_character_) {
    if (is.null(x) || !is.list(x) || !name %in% names(x)) {
        return(default)
    }

    x[[name]]
}
# }}}

# Return y when x is NULL, otherwise x.
# state__coalesce {{{
state__coalesce <- function(x, y) {
    if (is.null(x)) y else x
}
# }}}

# }}}

# File locks & PID liveness {{{

# Canonical directory-based lock path for a file or manifest target.
# state__lock_path {{{
state__lock_path <- function(path) {
    paste0(normalizePath(path, mustWork = FALSE, winslash = "/"), ".lock")
}
# }}}

# Path to the ownership metadata file inside a lock directory.
# state__lock_metadata {{{
state__lock_metadata <- function(lock_dir) {
    file.path(lock_dir, "owner.json")
}
# }}}

# Check owner identity fields before trusting them in local process lookup.
# state__owner_identity_valid {{{
state__owner_identity_valid <- function(pid, hostname) {
    # Check integrality explicitly: checkmate 2.0.0 rejects double PIDs with
    # zero tolerance even when their value is an exact integer, and pid == trunc(pid)
    # prevents fractional values from passing tolerance checks.
    is.numeric(pid) &&
        checkmate::test_count(pid, positive = TRUE) &&
        pid == trunc(pid) &&
        checkmate::test_string(hostname, min.chars = 1L)
}
# }}}

# Read only ownership records whose host and PID pass validation.
# state__lock_owner {{{
state__lock_owner <- function(lock_dir) {
    owner <- tryCatch(
        suppressWarnings(jsonlite::read_json(
            state__lock_metadata(lock_dir)
        )),
        error = function(error) NULL
    )
    if (
        !is.list(owner) ||
            !state__owner_identity_valid(owner$pid, owner$hostname)
    ) {
        return(NULL)
    }
    owner
}
# }}}

# Prove that a lock or job owner PID is absent on the local host. Foreign hosts,
# malformed PIDs, and ambiguous query errors never authorize stale takeover.
# state__local_pid_absent {{{
state__local_pid_absent <- function(pid, hostname) {
    if (
        !state__owner_identity_valid(pid, hostname) ||
            !identical(hostname, unname(Sys.info()[["nodename"]]))
    ) {
        return(FALSE)
    }
    if (pid == Sys.getpid()) {
        return(FALSE)
    }
    pid <- as.integer(pid)
    # An unreaped process may retain its PID after releasing its resources.
    tryCatch(
        ps::ps_status(ps::ps_handle(pid)) %in% c("dead", "zombie"),
        no_such_process = function(error) TRUE,
        os_error = function(error) {
            if (
                !identical(Sys.info()[["sysname"]], "Linux") ||
                    !identical(error$errno, 2L)
            ) {
                return(FALSE)
            }
            # On Linux ps_handle() reports ENOENT for an absent /proc entry.
            # Confirm ESRCH with a zero signal, which cannot alter a process.
            output <- tryCatch(
                suppressWarnings(system2(
                    "kill",
                    c("-0", pid),
                    stdout = TRUE,
                    stderr = TRUE,
                    env = "LC_ALL=C"
                )),
                error = function(error) NULL
            )
            identical(attr(output, "status"), 1L) &&
                any(endsWith(output, ": No such process"))
        },
        error = function(error) FALSE
    )
}
# }}}

# Determine whether an existing lock directory belongs to an absent local PID.
# state__lock_stale {{{
state__lock_stale <- function(lock_dir) {
    if (!dir.exists(lock_dir)) {
        return(FALSE)
    }
    owner <- state__lock_owner(lock_dir)
    !is.null(owner) && state__local_pid_absent(owner$pid, owner$hostname)
}
# }}}

# Serialize stale lock reclamation under a .reclaim guard directory, rechecking
# staleness after winning the guard so two waiters cannot displace each other.
# state__reclaim_lock {{{
state__reclaim_lock <- function(lock_dir) {
    guard <- paste0(lock_dir, ".reclaim")
    if (!dir.create(guard, showWarnings = FALSE)) {
        return(FALSE)
    }
    on.exit(unlink(guard, recursive = TRUE), add = TRUE)
    if (!state__lock_stale(lock_dir)) {
        return(FALSE)
    }
    archived <- tempfile(
        pattern = paste0(basename(lock_dir), ".orphan-"),
        tmpdir = dirname(lock_dir)
    )
    file.rename(lock_dir, archived)
}
# }}}

# Acquire a stale-PID-aware directory lock and return an ownership-verified
# release closure.
# state__acquire_lock {{{
state__acquire_lock <- function(path, timeout = 30) {
    lock_dir <- state__lock_path(path)
    checkmate::assert_count(timeout, positive = FALSE)
    started <- Sys.time()

    repeat {
        ok <- dir.create(lock_dir, showWarnings = FALSE)
        if (isTRUE(ok)) {
            meta <- list(
                pid = Sys.getpid(),
                hostname = unname(Sys.info()[["nodename"]]),
                token = basename(tempfile("lock-owner-")),
                created_at = format(
                    state__now_utc(),
                    "%Y-%m-%dT%H:%M:%SZ",
                    tz = "UTC"
                )
            )
            publication_error <- tryCatch(
                {
                    jsonlite::write_json(
                        meta,
                        state__lock_metadata(lock_dir),
                        auto_unbox = TRUE,
                        pretty = TRUE
                    )
                    current <- state__lock_owner(lock_dir)
                    if (!identical(current, meta)) {
                        stop("Manifest lock owner readback did not match.")
                    }
                    NULL
                },
                error = identity
            )
            if (inherits(publication_error, "error")) {
                owner_path <- state__lock_metadata(lock_dir)
                current <- if (file.exists(owner_path)) {
                    state__lock_owner(lock_dir)
                } else {
                    NULL
                }
                entries <- list.files(lock_dir, all.files = TRUE, no.. = TRUE)
                if (
                    (is.null(current) || identical(current, meta)) &&
                        all(entries %in% "owner.json")
                ) {
                    unlink(lock_dir, recursive = TRUE, force = TRUE)
                }
                cli::cli_abort(
                    "Cannot publish manifest lock ownership: {.path {lock_dir}}.",
                    parent = publication_error
                )
            }
            return(function() {
                current <- state__lock_owner(lock_dir)
                if (!is.null(current) && identical(current, meta)) {
                    unlink(lock_dir, recursive = TRUE, force = TRUE)
                }
                invisible(NULL)
            })
        }

        if (state__lock_stale(lock_dir) && state__reclaim_lock(lock_dir)) {
            next
        }

        elapsed <- as.numeric(difftime(Sys.time(), started, units = "secs"))
        if (elapsed >= timeout) {
            cli::cli_abort(
                "Manifest is locked by another process: {.path {lock_dir}}."
            )
        }
        Sys.sleep(min(0.2, max(0.01, timeout - elapsed)))
    }
}
# }}}

# Execute expr while holding the file lock for path.
# state__with_lock {{{
state__with_lock <- function(path, expr, timeout = 30) {
    release <- state__acquire_lock(path, timeout = timeout)
    on.exit(release(), add = TRUE)
    force(expr)
}
# }}}

# Check process existence without delivering a signal on Windows (pskill calls
# TerminateProcess there even for signal zero).
# state__pid_alive {{{
state__pid_alive <- function(pid) {
    if (!length(pid)) {
        return(FALSE)
    }
    value <- pid[[1L]]
    if (!length(value) || is.list(value)) {
        return(FALSE)
    }
    pid <- suppressWarnings(as.integer(value[[1L]]))
    if (!length(pid) || is.na(pid) || pid <= 0L) {
        return(FALSE)
    }
    if (pid == Sys.getpid()) {
        return(TRUE)
    }
    if (.Platform$OS.type == "windows") {
        rows <- tryCatch(
            suppressWarnings(system2(
                "tasklist",
                c("/FI", shQuote(paste("PID eq", pid)), "/FO", "CSV", "/NH"),
                stdout = TRUE,
                stderr = FALSE
            )),
            error = function(error) character()
        )
        return(any(grepl(sprintf('^"[^"]*","%d",', pid), rows)))
    }
    out <- tryCatch(tools::pskill(pid, 0), error = function(e) FALSE)
    isTRUE(out)
}
# }}}

# Terminate another local process by PID.
# state__pid_kill {{{
state__pid_kill <- function(pid) {
    if (!length(pid)) {
        return(FALSE)
    }
    value <- pid[[1L]]
    if (!length(value) || is.list(value)) {
        return(FALSE)
    }
    pid <- suppressWarnings(as.integer(value[[1L]]))
    if (!length(pid) || is.na(pid) || pid <= 0L || pid == Sys.getpid()) {
        return(FALSE)
    }
    tryCatch(tools::pskill(pid), error = function(e) FALSE)
}
# }}}

# }}}

# Atomic JSON publication {{{

# Stage JSON in a hidden sibling temporary file and publish atomically via rename
# (with optional copy fallback only when allow_copy = TRUE). Cleans up any
# staged temp file on error or fallback so failures never leave partial payloads.
# state__write_json_atomic {{{
state__write_json_atomic <- function(
    x,
    path,
    ...,
    allow_copy = TRUE,
    error_message = "Could not publish the JSON file."
) {
    checkmate::assert_string(path, min.chars = 1L)
    path <- store_normalize_path(path)

    dir <- dirname(path)
    if (!dir.exists(dir)) {
        dir.create(dir, recursive = TRUE, showWarnings = FALSE)
    }
    path <- store_normalize_path(path)
    dir <- dirname(path)
    # Short prefix avoids exceeding Windows MAX_PATH near content-addressed names.
    tmp <- tempfile(pattern = ".epw-", tmpdir = dir)
    on.exit(if (file.exists(tmp)) unlink(tmp, force = TRUE), add = TRUE)
    jsonlite::write_json(x, tmp, ...)
    published <- suppressWarnings(file.rename(tmp, path))
    if (!isTRUE(published) && isTRUE(allow_copy)) {
        published <- suppressWarnings(file.copy(tmp, path, overwrite = TRUE))
    }
    if (!isTRUE(published)) {
        cli::cli_abort(error_message)
    }
    path
}
# }}}

# Write an R-typed payload to JSON preserving atomic vectors, Inf/NA/NULL,
# and full IEEE-754 precision without repeating jsonlite flags across callers.
# state__json_write_typed {{{
state__json_write_typed <- function(x, path) {
    jsonlite::write_json(
        x,
        path,
        auto_unbox = TRUE,
        null = "null",
        na = "null",
        digits = NA
    )
    invisible(path)
}
# }}}

# Convert a list of JSON scalar elements into a character vector, mapping JSON
# null entries back to NA_character_.
# state__json_chr_vec {{{
state__json_chr_vec <- function(values) {
    vapply(
        values,
        function(el) if (is.null(el)) NA_character_ else as.character(el),
        character(1L)
    )
}
# }}}

# Serialize a numeric vector preserving NA, NaN, Inf, -Inf, and full binary64
# precision (via %.17g) in JSON.
# state__float_vec_to_json {{{
state__float_vec_to_json <- function(x) {
    lapply(unclass(as.double(x)), function(el) {
        if (is.nan(el)) {
            "NaN"
        } else if (is.na(el)) {
            NULL
        } else if (is.infinite(el)) {
            if (el > 0) "Inf" else "-Inf"
        } else {
            sprintf("%.17g", el)
        }
    })
}
# }}}

# Restore a numeric vector from JSON tokens emitted by state__float_vec_to_json().
# state__float_vec_from_json {{{
state__float_vec_from_json <- function(values) {
    n <- length(values)
    if (!n) {
        return(double())
    }
    out <- rep.int(NA_real_, n)
    lit <- character(n)
    is_fin <- rep.int(FALSE, n)
    for (i in seq_len(n)) {
        el <- values[[i]]
        if (is.null(el)) {
            next
        }
        if (is.character(el)) {
            if (is.na(el) || identical(el, "NA")) {
                next
            } else if (identical(el, "NaN")) {
                out[[i]] <- NaN
            } else if (identical(el, "Inf")) {
                out[[i]] <- Inf
            } else if (identical(el, "-Inf")) {
                out[[i]] <- -Inf
            } else {
                s <- trimws(el)
                if (!nzchar(s)) {
                    next
                }
                lit[[i]] <- if (identical(s, "-0")) "-0.0" else s
                is_fin[[i]] <- TRUE
            }
        } else if (is.numeric(el) && length(el) == 1L) {
            if (is.nan(el)) {
                out[[i]] <- NaN
            } else if (is.na(el)) {
                next
            } else if (!is.finite(el)) {
                out[[i]] <- as.double(el)
            } else {
                s <- sprintf("%.17g", as.double(el))
                lit[[i]] <- if (identical(s, "-0")) "-0.0" else s
                is_fin[[i]] <- TRUE
            }
        } else {
            out[[i]] <- as.double(el)
        }
    }
    if (any(is_fin)) {
        out[is_fin] <- as.double(jsonlite::fromJSON(paste0(
            "[",
            paste(lit[is_fin], collapse = ","),
            "]"
        )))
    }
    out
}
# }}}

# Encode an atomic R vector (character, integer, logical, double, Date, POSIXct)
# with explicit type, timezone, and optional names for lossless JSON storage.
# state__atomic_to_json {{{
state__atomic_to_json <- function(x) {
    nm <- names(x)
    nm_json <- if (!is.null(nm)) unname(as.list(nm)) else NULL
    if (inherits(x, "POSIXct")) {
        tz_attr <- attr(x, "tzone")
        tz <- if (
            is.character(tz_attr) &&
                length(tz_attr) >= 1L &&
                nzchar(tz_attr[[1L]])
        ) {
            tz_attr[[1L]]
        } else {
            "UTC"
        }
        return(list(
            kind = "posixct",
            tz = tz,
            names = nm_json,
            values = state__float_vec_to_json(as.numeric(x))
        ))
    }
    if (inherits(x, "Date")) {
        return(list(
            kind = "date",
            names = nm_json,
            values = state__float_vec_to_json(as.numeric(x))
        ))
    }
    kind <- if (is.integer(x)) {
        "integer"
    } else if (is.logical(x)) {
        "logical"
    } else if (is.double(x)) {
        "double"
    } else {
        "character"
    }
    vals <- if (identical(kind, "double")) {
        state__float_vec_to_json(x)
    } else {
        unname(as.list(x))
    }
    list(kind = kind, names = nm_json, values = vals)
}
# }}}

# Decode an atomic R vector produced by state__atomic_to_json().
# state__atomic_from_json {{{
state__atomic_from_json <- function(x) {
    if (!is.list(x) || is.null(x$kind) || !is.list(x$values)) {
        cli::cli_abort("Invalid serialized JSON atomic vector payload.")
    }
    vals <- x$values
    out <- switch(
        x$kind,
        character = state__json_chr_vec(vals),
        integer = vapply(
            vals,
            function(el) if (is.null(el)) NA_integer_ else as.integer(el),
            integer(1L)
        ),
        logical = vapply(
            vals,
            function(el) if (is.null(el)) NA else isTRUE(el),
            logical(1L)
        ),
        double = state__float_vec_from_json(vals),
        date = as.Date(state__float_vec_from_json(vals), origin = "1970-01-01"),
        posixct = as.POSIXct(
            state__float_vec_from_json(vals),
            origin = "1970-01-01",
            tz = state__chr1(x$tz, default = "UTC")
        ),
        cli::cli_abort("Unsupported serialized JSON atomic kind: {x$kind}.")
    )
    if (!is.null(x$names)) {
        names(out) <- state__json_chr_vec(x$names)
    }
    out
}
# }}}

# Encode a data.frame / data.table column-by-column preserving 0-row schemas and
# nested list columns without row-wise unboxing ambiguities.
# state__table_to_json {{{
state__table_to_json <- function(x) {
    dt <- data.table::as.data.table(x)
    cols <- lapply(names(dt), function(col) {
        val <- dt[[col]]
        if (is.list(val) && !is.data.frame(val)) {
            list(
                name = col,
                kind = "list",
                values = lapply(unname(val), state__value_to_json)
            )
        } else {
            c(list(name = col), state__atomic_to_json(val))
        }
    })
    list(kind = "data.table", nrow = nrow(dt), columns = cols)
}
# }}}

# Decode a data.table produced by state__table_to_json().
# state__table_from_json {{{
state__table_from_json <- function(x) {
    if (
        !is.list(x) || !identical(x$kind, "data.table") || !is.list(x$columns)
    ) {
        cli::cli_abort("Invalid serialized JSON table payload.")
    }
    if (!length(x$columns)) {
        return(data.table::data.table())
    }
    cols <- vector("list", length(x$columns))
    col_names <- character(length(x$columns))
    for (i in seq_along(x$columns)) {
        col <- x$columns[[i]]
        col_names[[i]] <- state__chr1(col$name, default = "")
        cols[[i]] <- if (identical(col$kind, "list")) {
            lapply(col$values, state__value_from_json)
        } else {
            state__atomic_from_json(col)
        }
    }
    names(cols) <- col_names
    data.table::setDT(cols)
    cols
}
# }}}

# Recursively encode R values (NULL, tables, lists, atomic vectors) for JSON.
# state__value_to_json {{{
state__value_to_json <- function(x) {
    if (is.null(x)) {
        return(list(kind = "null"))
    }
    if (is.data.frame(x)) {
        return(state__table_to_json(x))
    }
    if (is.list(x)) {
        nm <- names(x)
        return(list(
            kind = "list",
            names = if (!is.null(nm)) unname(as.list(nm)) else NULL,
            values = lapply(unname(x), state__value_to_json)
        ))
    }
    state__atomic_to_json(x)
}
# }}}

# Recursively decode R values serialized by state__value_to_json().
# state__value_from_json {{{
state__value_from_json <- function(x) {
    if (!is.list(x) || is.null(x$kind)) {
        cli::cli_abort("Invalid serialized JSON value payload.")
    }
    if (identical(x$kind, "null")) {
        return(NULL)
    }
    if (identical(x$kind, "data.table")) {
        return(state__table_from_json(x))
    }
    if (identical(x$kind, "list")) {
        out <- lapply(x$values, state__value_from_json)
        if (!is.null(x$names)) {
            names(out) <- state__json_chr_vec(x$names)
        }
        return(out)
    }
    state__atomic_from_json(x)
}
# }}}

# }}}

# Shared diagnostic table builder & abort interface {{{

# Morpher diagnostics use integer month matching DuckDB epw_morph_diagnostic,
# whereas shift stage diagnostics retain character month across stages.
STATE_MORPHER_DIAGNOSTIC_SCHEMA <- c(
    stage = "character",
    severity = "character",
    code = "character",
    message = "character",
    plan_id = "character",
    summary_id = "character",
    baseline_id = "character",
    morph_id = "character",
    case_id = "character",
    variable_id = "character",
    epw_field = "character",
    period = "character",
    month = "integer",
    action = "character"
)

STATE_SHIFT_DIAGNOSTIC_SCHEMA <- c(
    stage = "character",
    severity = "character",
    code = "character",
    message = "character",
    query_id = "character",
    session_id = "character",
    plan_id = "character",
    summary_id = "character",
    baseline_id = "character",
    morph_id = "character",
    case_id = "character",
    variable_id = "character",
    epw_field = "character",
    period = "character",
    month = "character",
    action = "character"
)

STATE_MORPHER_DIAGNOSTIC_COLUMNS <- names(STATE_MORPHER_DIAGNOSTIC_SCHEMA)
STATE_SHIFT_DIAGNOSTIC_COLUMNS <- names(STATE_SHIFT_DIAGNOSTIC_SCHEMA)

# Build a 0-row typed diagnostic data.table for the requested schema.
# state__diagnostics_empty {{{
state__diagnostics_empty <- function(schema = STATE_SHIFT_DIAGNOSTIC_SCHEMA) {
    cols <- lapply(unname(schema), function(type) {
        if (identical(type, "integer")) integer() else character()
    })
    names(cols) <- names(schema)
    data.table::as.data.table(cols)
}
# }}}

# Normalize a diagnostic table to exact column order and types via set().
# state__diagnostics_normalize {{{
state__diagnostics_normalize <- function(
    x = NULL,
    schema = STATE_SHIFT_DIAGNOSTIC_SCHEMA
) {
    if (is.null(x)) {
        return(state__diagnostics_empty(schema))
    }
    out <- data.table::copy(data.table::as.data.table(x))
    if (!nrow(out)) {
        return(state__diagnostics_empty(schema))
    }
    cols <- names(schema)
    for (col in cols) {
        if (!col %in% names(out)) {
            na_val <- if (identical(schema[[col]], "integer")) {
                NA_integer_
            } else {
                NA_character_
            }
            data.table::set(out, j = col, value = rep(na_val, nrow(out)))
        }
    }
    out <- out[, cols, with = FALSE]
    for (col in cols) {
        raw_val <- out[[col]]
        val <- if (identical(schema[[col]], "integer")) {
            if (is.factor(raw_val)) {
                suppressWarnings(as.integer(as.character(raw_val)))
            } else {
                suppressWarnings(as.integer(raw_val))
            }
        } else {
            as.character(raw_val)
        }
        data.table::set(out, j = col, value = val)
    }
    out[]
}
# }}}

# Construct one normalized diagnostic row matching schema.
# state__diagnostic {{{
state__diagnostic <- function(
    stage,
    severity,
    code,
    message,
    ...,
    schema = STATE_SHIFT_DIAGNOSTIC_SCHEMA
) {
    dots <- list(...)
    cols <- names(schema)
    row <- stats::setNames(vector("list", length(cols)), cols)
    for (col in cols) {
        row[[col]] <- if (identical(schema[[col]], "integer")) {
            NA_integer_
        } else {
            NA_character_
        }
    }
    row$stage <- state__chr1(stage)
    row$severity <- state__chr1(severity)
    row$code <- state__chr1(code)
    row$message <- state__chr1(message)
    for (name in intersect(names(dots), cols)) {
        val <- dots[[name]]
        row[[name]] <- if (identical(schema[[name]], "integer")) {
            if (!length(val)) {
                NA_integer_
            } else if (is.factor(val)) {
                suppressWarnings(as.integer(as.character(val[[1L]])))
            } else {
                suppressWarnings(as.integer(val[[1L]]))
            }
        } else {
            state__chr1(val)
        }
    }
    state__diagnostics_normalize(
        data.table::as.data.table(row),
        schema = schema
    )
}
# }}}

# Bind flat or nested lists of diagnostic tables into one normalized table.
# state__bind_diagnostics {{{
state__bind_diagnostics <- function(
    ...,
    schema = STATE_SHIFT_DIAGNOSTIC_SCHEMA
) {
    parts <- list()
    collect <- function(item) {
        if (is.null(item)) {
            return(invisible(NULL))
        }
        if (is.data.frame(item)) {
            if (nrow(item) > 0L) {
                parts[[length(parts) + 1L]] <<- item
            }
            return(invisible(NULL))
        }
        if (is.list(item)) {
            for (sub in item) {
                collect(sub)
            }
        }
    }
    collect(list(...))
    if (!length(parts)) {
        return(state__diagnostics_empty(schema))
    }
    out <- data.table::rbindlist(parts, use.names = TRUE, fill = TRUE)
    state__diagnostics_normalize(out, schema = schema)
}
# }}}

# Check whether any normalized diagnostic row has severity == "error".
# state__diagnostics_has_errors {{{
state__diagnostics_has_errors <- function(
    x,
    schema = STATE_SHIFT_DIAGNOSTIC_SCHEMA
) {
    diagnostics <- state__diagnostics_normalize(x, schema = schema)
    any(diagnostics$severity %in% "error")
}
# }}}

# Abort with cli_abort() when error diagnostics are present, escaping literal
# glue braces in diagnostic messages so arbitrary error payloads cannot crash cli.
# state__abort_diagnostics {{{
state__abort_diagnostics <- function(
    diagnostics,
    message = "Blocking diagnostic(s) were found.",
    schema = STATE_SHIFT_DIAGNOSTIC_SCHEMA,
    max_errors = Inf
) {
    diagnostics <- state__diagnostics_normalize(diagnostics, schema = schema)
    errors <- diagnostics[diagnostics[["severity"]] %in% "error"]
    if (!nrow(errors)) {
        return(invisible(diagnostics))
    }
    n_keep <- if (is.finite(max_errors)) {
        min(nrow(errors), as.integer(max_errors))
    } else {
        nrow(errors)
    }
    escape_braces <- function(text) {
        gsub("}", "}}", gsub("{", "{{", text, fixed = TRUE), fixed = TRUE)
    }
    header <- escape_braces(state__chr1(
        message,
        default = "Blocking diagnostic(s) were found."
    ))
    msgs <- errors$message[seq_len(n_keep)]
    msgs[is.na(msgs)] <- ""
    escaped <- escape_braces(msgs)
    bullets <- stats::setNames(escaped, rep("x", length(escaped)))
    cli::cli_abort(c(header, bullets))
}
# }}}

# }}}

# vim: fdm=marker :
