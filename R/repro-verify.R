REPRO_VERIFY_EXTRACT_PIPELINES <- c("extract_era5", "extract_cmip6")

REPRO_VERIFY_EXTRACT_STORE_HINT <- paste(
    "Extraction lock paths are store-relative; pass `store = <store_dir>`",
    "(or `dir = <store_dir>`) when `lock.json` is stored outside the store root."
)

#' Verify Local Artifacts Against a Reproducibility Lock
#'
#' Performs offline-only integrity verification of local output artifacts
#' recorded in an `epwshiftr` reproducibility lock (`lock.json` or an
#' in-memory `shift_lock` list). No network requests or climate recomputations
#' are performed.
#'
#' Each output entry in `lock$outputs` is checked in the following status
#' precedence order:
#' 1. `"missing"`: resolved path does not exist or is a directory (or neither
#'    `files` nor `path_hint` supplies a path).
#' 2. `"size_mismatch"`: file exists but its byte size differs from
#'    `expected_size`.
#' 3. `"sha256_mismatch"`: file exists and matches size, but its lowercase
#'    SHA-256 digest differs from `expected_sha256`.
#' 4. `"readback_failed"`: file exists and matches size and SHA-256, but
#'    format-specific readback verification fails when `readback = TRUE`.
#' 5. `"qa_failed"`: file bytes and readback pass, but the lock's recorded QA
#'    block indicates `qa$status == "fail"` or `qa$readback_verified == FALSE`.
#' 6. `"ok"`: all checks pass. Under the loose-audit policy, outputs whose
#'    recorded `qa$status` is `"warn"` (with `readback_verified = TRUE`) still
#'    receive `status = "ok"` while surfacing `recorded_qa_status = "warn"`.
#'
#' When an output file exists and `readback = TRUE`, size, SHA-256, and
#' format-specific readback are all evaluated so every diagnostic column
#' (`size_ok`, `sha256_ok`, `readback_ok`) reports its true outcome even when
#' multiple checks fail simultaneously (for example, a truncated EPW reports
#' `status = "size_mismatch"` alongside `size_ok = FALSE`, `sha256_ok = FALSE`,
#' and `readback_ok = FALSE`).
#'
#' @param lock Path to a `lock.json` file (`character(1)`) or an already-parsed
#'   lock list (such as a `shift_lock` object). Validated strictly against the
#'   bundled Draft 2020-12 `lock.schema.json` before inspecting any files.
#' @param dir Optional base directory (`character(1)`) used to resolve relative
#'   `outputs[*].path_hint` entries. Takes precedence over `store` when both are
#'   supplied. Defaults to `store` when provided for store-backed extraction
#'   locks (`extract_era5`, `extract_cmip6`), otherwise `dirname(lock)` when
#'   `lock` is a file path, or `getwd()` when `lock` is an in-memory list.
#' @param files Optional named character vector mapping `product_id` to local
#'   file paths, allowing verification of relocated artifacts regardless of
#'   `path_hint`.
#' @param readback Logical flag (default `TRUE`). When `TRUE`, performs
#'   format-specific offline readback on each existing artifact:
#'   - `"epw"`: re-parses with `EpwFile` and validates hourly timeline
#'     continuity (8760/8784 rows, contiguous calendar).
#'   - `"parquet"`: runs `SELECT COUNT(*) FROM read_parquet(...)` on a
#'     temporary in-memory DuckDB connection.
#'   When `FALSE`, readback is skipped and `readback_ok` is `NA`.
#' @param strict Logical flag (default `FALSE`). When `TRUE`, aborts with a
#'   structured summary if any output has `status != "ok"`.
#' @param store Optional `epwshiftr` store root directory (`character(1)`) used
#'   as the fallback base directory when `dir` is `NULL` for store-backed
#'   extraction locks (`extract_era5` and `extract_cmip6`), whose
#'   `outputs[*].path_hint` entries are store-relative (`extracts/...`,
#'   `subset_blocks/...`) even when `lock.json` is saved outside the store root.
#'   Delivered EPW locks (`future_epw`, `reanalysis_epw`, `aggregate_epw`) keep
#'   their `dirname(lock)` default unless `dir` is set. Never opens or
#'   initializes an `EsgStore`.
#'
#' @return A [data.table::data.table()] with class
#'   `c("shift_verify_result", "data.table", "data.frame")` containing one row
#'   per entry in `lock$outputs` (0-row safe with all columns typed) and
#'   columns: `product_id`, `pipeline`, `artifact_type`, `site_id`, `path`,
#'   `status`, `exists`, `size_ok`, `sha256_ok`, `readback_ok`,
#'   `expected_size`, `actual_size`, `expected_sha256`, `actual_sha256`,
#'   `recorded_qa_status`, `recorded_acquisition_status`,
#'   `recorded_usability_status`, and `message`.
#'
#'   The returned object carries attributes `lock_sha256`, `spec_sha256`,
#'   `pipeline`, and `all_valid` (`TRUE` iff all rows have `status == "ok"`,
#'   including vacuously `TRUE` for 0-output locks).
#' @export
# shift_verify {{{
shift_verify <- function(
    lock,
    dir = NULL,
    files = NULL,
    readback = TRUE,
    strict = FALSE,
    store = NULL
) {
    checkmate::assert_string(dir, min.chars = 1L, null.ok = TRUE)
    checkmate::assert_string(store, min.chars = 1L, null.ok = TRUE)
    checkmate::assert_flag(readback)
    checkmate::assert_flag(strict)
    files <- repro_verify__validate_files(files)

    loaded <- repro_verify__load_lock(lock, dir = dir, store = store)
    lock_obj <- loaded$lock
    base_dir <- loaded$base_dir
    base_dir_defaulted <- isTRUE(loaded$base_dir_defaulted)
    lock_sha256 <- loaded$lock_sha256

    outputs <- lock_obj[["outputs"]]
    n <- length(outputs)

    ddb_conn <- NULL
    on.exit(
        if (!is.null(ddb_conn) && ddb_is_valid(ddb_conn)) {
            ddb_disconnect(ddb_conn, shutdown = TRUE)
        },
        add = TRUE
    )

    get_ddb_conn <- function() {
        if (is.null(ddb_conn)) {
            ddb_conn <<- ddb_connect(":memory:")
        }
        ddb_conn
    }

    res <- if (n > 0L) {
        rows <- vector("list", n)
        for (i in seq_len(n)) {
            rows[[i]] <- repro_verify__check_one(
                item = outputs[[i]],
                base_dir = base_dir,
                files = files,
                readback = readback,
                get_ddb_conn = get_ddb_conn,
                base_dir_defaulted = base_dir_defaulted
            )
        }
        data.table::rbindlist(rows, use.names = TRUE)
    } else {
        repro_verify__empty_result()
    }

    all_valid <- all(res[["status"]] == "ok")
    data.table::setattr(
        res,
        "class",
        c("shift_verify_result", "data.table", "data.frame")
    )
    data.table::setattr(res, "lock_sha256", lock_sha256)
    data.table::setattr(res, "spec_sha256", state__chr1(lock_obj$spec_sha256))
    data.table::setattr(res, "pipeline", state__chr1(lock_obj$pipeline))
    data.table::setattr(res, "all_valid", all_valid)

    if (isTRUE(strict) && !isTRUE(all_valid)) {
        repro_verify__abort_strict(res)
    }

    res
}
# }}}

#' @rdname shift_verify
#' @param x A `shift_verify_result` object returned by [shift_verify()].
#' @param n Maximum number of output rows to display in the compact receipt
#'   table. Use `Inf` or `NULL` to show all rows. Default: `10L`.
#' @param width Optional console width override in characters. Default: `NULL`.
#' @param verbose Whether to display full SHA-256 digests and print the full
#'   underlying `data.table` with all columns (including local file paths).
#'   Default: `FALSE`.
#' @param ... Additional arguments passed to the underlying `data.table`
#'   `print()` method when `verbose = TRUE`.
#' @export
# print.shift_verify_result {{{
print.shift_verify_result <- function(
    x,
    n = 10L,
    width = NULL,
    verbose = FALSE,
    ...
) {
    if (is.null(n)) {
        n <- Inf
    }
    checkmate::assert_number(n, lower = 1, finite = FALSE)
    checkmate::assert_integerish(width, lower = 40L, len = 1L, null.ok = TRUE)
    checkmate::assert_flag(verbose)

    pipeline <- state__chr1(
        attr(x, "pipeline", exact = TRUE),
        default = "unknown"
    )
    all_valid <- isTRUE(attr(x, "all_valid", exact = TRUE))
    lock_sha <- state__chr1(attr(x, "lock_sha256", exact = TRUE))
    spec_sha <- state__chr1(attr(x, "spec_sha256", exact = TRUE))

    n_total <- nrow(x)
    statuses <- if (n_total > 0L && "status" %in% names(x)) {
        as.character(x[["status"]])
    } else {
        character()
    }
    n_valid <- sum(statuses == "ok")
    n_qa_warn <- if (n_total > 0L && "recorded_qa_status" %in% names(x)) {
        sum(
            !is.na(x[["recorded_qa_status"]]) &
                x[["recorded_qa_status"]] == "warn"
        )
    } else {
        0L
    }

    status_summary <- if (n_total > 0L) {
        counts <- table(statuses)
        ordered_keys <- intersect(
            c(
                "ok",
                "missing",
                "size_mismatch",
                "sha256_mismatch",
                "readback_failed",
                "qa_failed"
            ),
            names(counts)
        )
        other_keys <- setdiff(names(counts), ordered_keys)
        keys <- c(ordered_keys, other_keys)
        paste(
            sprintf("%s: %d", keys, as.integer(counts[keys])),
            collapse = ", "
        )
    } else {
        "no outputs"
    }

    fmt_sha <- function(s) {
        if (is.na(s) || !nzchar(s)) {
            return(NULL)
        }
        if (isTRUE(verbose)) s else substr(s, 1L, 12L)
    }

    result_badge <- term__colorize(
        if (all_valid) "completed" else "failed",
        sprintf("%d/%d output(s) valid (%s)", n_valid, n_total, status_summary)
    )
    facts <- list(
        "Result" = result_badge,
        "Lock SHA-256" = fmt_sha(lock_sha),
        "Spec SHA-256" = fmt_sha(spec_sha)
    )
    if (n_qa_warn > 0L) {
        facts[["QA warnings"]] <- sprintf(
            "%d output(s) carry recorded QA status 'warn'",
            n_qa_warn
        )
    }

    term__use_width(width)
    lines <- cli::cli_fmt({
        esg__print_header(sprintf("Lock Verification [%s]", pipeline))
        esg__print_facts(facts)
        if (!isTRUE(verbose)) {
            cli::cli_rule("Outputs")
            if (!n_total) {
                cli::cli_alert_info("No outputs recorded in lock.")
            } else {
                max_rows <- if (is.infinite(n)) n_total else as.integer(n)
                tbl <- repro_verify__display_table(
                    x,
                    max_rows = max_rows,
                    pipeline = pipeline,
                    width = width
                )
                disp <- tbl$disp
                shown_dt <- tbl$shown
                term__render_table(
                    disp,
                    max_rows = max_rows,
                    show_types = FALSE,
                    more_hint = "pass n = Inf or verbose = TRUE for all rows.",
                    hidden_hint = "Pass verbose = TRUE for all columns.",
                    total_rows = n_total,
                    width = width,
                    column_max_widths = c(product_id = tbl$pid_max_w)
                )
                if ("message" %in% names(shown_dt)) {
                    msgs <- as.character(shown_dt[["message"]])
                    bad_idx <- which(!is.na(msgs) & nzchar(trimws(msgs)))
                    if (length(bad_idx)) {
                        cli::cli_rule("Details")
                        for (i in bad_idx) {
                            lbl <- disp$product_id[[i]]
                            msg_i <- msgs[[i]]
                            cli::cli_bullets(c("x" = "{lbl}: {msg_i}"))
                        }
                    }
                }
            }
        }
    })
    cat(lines, sep = "\n")

    if (isTRUE(verbose)) {
        out <- data.table::copy(x)
        data.table::setattr(
            out,
            "class",
            setdiff(class(out), "shift_verify_result")
        )
        print(out, ...)
    }
    invisible(x)
}
# }}}

# Build the compact display table and responsive `product_id` width shared by
# `print.shift_verify_result()` and `cli_render__shift_verify()`.
# repro_verify__display_table {{{
repro_verify__display_table <- function(
    x,
    max_rows = 10L,
    pipeline = NULL,
    width = NULL
) {
    n_total <- nrow(x)
    n_show <- min(
        n_total,
        if (is.infinite(max_rows)) n_total else as.integer(max_rows)
    )
    shown_dt <- x[seq_len(n_show), , drop = FALSE]
    sib_df <- data.frame(
        status = as.character(shown_dt[["status"]]),
        size = as.logical(shown_dt[["size_ok"]]),
        sha = as.logical(shown_dt[["sha256_ok"]]),
        readback = as.logical(shown_dt[["readback_ok"]]),
        qa = as.character(shown_dt[["recorded_qa_status"]]),
        stringsAsFactors = FALSE
    )
    pid_max_w <- repro__product_id_width(sib_df, width = width)
    all_disp_pids <- repro__display_product_id(
        x[["product_id"]],
        pipeline = pipeline,
        max_width = pid_max_w
    )
    disp <- cbind(
        data.frame(
            product_id = all_disp_pids[seq_len(n_show)],
            stringsAsFactors = FALSE
        ),
        sib_df
    )
    list(
        disp = disp,
        shown = shown_dt,
        all_disp_pids = all_disp_pids,
        pid_max_w = pid_max_w
    )
}
# }}}

# Validate optional `files` mapping (`product_id -> local_path`).
# repro_verify__validate_files {{{
repro_verify__validate_files <- function(files) {
    if (is.null(files)) {
        return(NULL)
    }
    checkmate::assert_character(
        files,
        any.missing = FALSE,
        min.chars = 1L
    )
    if (length(files) > 0L) {
        checkmate::assert_names(names(files), type = "unique")
    }
    files
}
# }}}

# Load, compute lock_sha256, and strictly validate a lock file or parsed list
# against lock.schema.json.
# repro_verify__load_lock {{{
repro_verify__load_lock <- function(lock, dir = NULL, store = NULL) {
    lock_dir <- NULL
    if (is.character(lock)) {
        checkmate::assert_string(lock, min.chars = 1L)
        if (!file.exists(lock) || dir.exists(lock)) {
            cli::cli_abort("Lock file does not exist: {.path {lock}}.")
        }
        lock_path <- store_normalize_path(lock)
        lock_sha256 <- repro__sha256_file(lock_path)
        lock_obj <- tryCatch(
            jsonlite::fromJSON(lock_path, simplifyVector = FALSE),
            error = function(e) {
                err_msg <- conditionMessage(e)
                cli::cli_abort(
                    c(
                        "Failed to parse lock JSON file {.path {lock_path}}.",
                        "x" = "{err_msg}"
                    ),
                    parent = e
                )
            }
        )
        lock_dir <- dirname(lock_path)
    } else if (is.list(lock) && !is.data.frame(lock)) {
        lock_obj <- unclass(lock)
        lock_sha256 <- repro__canonical_sha256(lock_obj)
    } else {
        cli::cli_abort(
            "{.arg lock} must be a path to a lock JSON file or a parsed lock list."
        )
    }

    schema__validate_lock(lock_obj, mode = "assert", name = "lock")

    pipeline <- state__chr1(lock_obj$pipeline, default = "")
    explicit_dir <- if (!is.null(dir)) {
        dir
    } else if (
        !is.null(store) && pipeline %in% REPRO_VERIFY_EXTRACT_PIPELINES
    ) {
        store
    } else {
        NULL
    }
    base_dir_defaulted <- is.null(explicit_dir)
    base_dir <- if (!base_dir_defaulted) {
        explicit_dir
    } else if (!is.null(lock_dir)) {
        lock_dir
    } else {
        getwd()
    }

    list(
        lock = lock_obj,
        base_dir = base_dir,
        base_dir_defaulted = base_dir_defaulted,
        lock_sha256 = lock_sha256
    )
}
# }}}

# Construct an empty, fully typed shift_verify_result data.table.
# repro_verify__empty_result {{{
repro_verify__empty_result <- function() {
    data.table::data.table(
        product_id = character(),
        pipeline = character(),
        artifact_type = character(),
        site_id = character(),
        path = character(),
        status = character(),
        exists = logical(),
        size_ok = logical(),
        sha256_ok = logical(),
        readback_ok = logical(),
        expected_size = numeric(),
        actual_size = numeric(),
        expected_sha256 = character(),
        actual_sha256 = character(),
        recorded_qa_status = character(),
        recorded_acquisition_status = character(),
        recorded_usability_status = character(),
        message = character()
    )
}
# }}}

# Construct one typed 18-field verification row with missing/unchecked defaults.
# repro_verify__row {{{
repro_verify__row <- function(
    product_id,
    pipeline,
    artifact_type,
    site_id,
    status,
    expected_size = NA_real_,
    expected_sha256 = NA_character_,
    path = NA_character_,
    exists = FALSE,
    size_ok = NA,
    sha256_ok = NA,
    readback_ok = NA,
    actual_size = NA_real_,
    actual_sha256 = NA_character_,
    recorded_qa_status = NA_character_,
    recorded_acquisition_status = NA_character_,
    recorded_usability_status = NA_character_,
    message = NA_character_
) {
    list(
        product_id = product_id,
        pipeline = pipeline,
        artifact_type = artifact_type,
        site_id = site_id,
        path = path,
        status = status,
        exists = exists,
        size_ok = size_ok,
        sha256_ok = sha256_ok,
        readback_ok = readback_ok,
        expected_size = expected_size,
        actual_size = actual_size,
        expected_sha256 = expected_sha256,
        actual_sha256 = actual_sha256,
        recorded_qa_status = recorded_qa_status,
        recorded_acquisition_status = recorded_acquisition_status,
        recorded_usability_status = recorded_usability_status,
        message = message
    )
}
# }}}

# Resolve the local filesystem path for one output item, honoring explicit
# `files` overrides before `path_hint` relative to `base_dir`.
# repro_verify__resolve_path {{{
repro_verify__resolve_path <- function(item, base_dir, files) {
    pid <- state__chr1(item$product_id)
    if (!is.null(files) && length(files) > 0L && pid %in% names(files)) {
        return(store_normalize_path(files[[pid]]))
    }
    hint <- state__nonempty_chr1(item$path_hint, default = NULL)
    if (is.null(hint)) {
        return(NA_character_)
    }
    store_normalize_path(file.path(base_dir, hint))
}
# }}}

# Verify a single lock output entry across existence, byte size, SHA-256,
# optional format-specific readback, and recorded QA status.
# repro_verify__check_one {{{
repro_verify__check_one <- function(
    item,
    base_dir,
    files,
    readback,
    get_ddb_conn,
    base_dir_defaulted = FALSE
) {
    pid <- state__chr1(item$product_id)
    pipe <- state__chr1(item$pipeline)
    atype <- state__chr1(item$artifact_type)
    sid <- state__chr1(item$site_id)
    exp_size <- as.numeric(item$file_size)
    exp_sha <- tolower(state__chr1(item$sha256))
    acq_status <- state__chr1(item$acquisition_status)
    use_status <- state__chr1(item$usability_status)

    qa <- item$qa
    rec_qa_status <- if (!is.null(qa)) {
        state__chr1(qa$status)
    } else {
        NA_character_
    }
    rec_readback_ok <- if (!is.null(qa)) qa$readback_verified else NA
    qa_failed <- !is.null(qa) &&
        (identical(rec_qa_status, "fail") || isFALSE(rec_readback_ok))

    make_row <- function(
        status,
        path = NA_character_,
        exists = FALSE,
        size_ok = NA,
        sha256_ok = NA,
        readback_ok = NA,
        actual_size = NA_real_,
        actual_sha256 = NA_character_,
        message = NA_character_
    ) {
        repro_verify__row(
            product_id = pid,
            pipeline = pipe,
            artifact_type = atype,
            site_id = sid,
            path = path,
            status = status,
            exists = exists,
            size_ok = size_ok,
            sha256_ok = sha256_ok,
            readback_ok = readback_ok,
            expected_size = exp_size,
            actual_size = actual_size,
            expected_sha256 = exp_sha,
            actual_sha256 = actual_sha256,
            recorded_qa_status = rec_qa_status,
            recorded_acquisition_status = acq_status,
            recorded_usability_status = use_status,
            message = message
        )
    }

    resolved <- repro_verify__resolve_path(item, base_dir, files)
    if (is.na(resolved)) {
        return(make_row(
            status = "missing",
            message = "Output has no `path_hint` and no entry in `files`."
        ))
    }

    is_dir <- dir.exists(resolved)
    file_ok <- file.exists(resolved) && !is_dir
    if (!file_ok) {
        from_files_override <- !is.null(files) &&
            length(files) > 0L &&
            pid %in% names(files)
        missing_default_extract <- !is_dir &&
            isTRUE(base_dir_defaulted) &&
            !isTRUE(from_files_override) &&
            pipe %in% REPRO_VERIFY_EXTRACT_PIPELINES
        msg <- if (is_dir) {
            sprintf("Resolved path is a directory, not a file: %s", resolved)
        } else if (isTRUE(missing_default_extract)) {
            sprintf(
                "File not found: %s (%s)",
                resolved,
                REPRO_VERIFY_EXTRACT_STORE_HINT
            )
        } else {
            sprintf("File not found: %s", resolved)
        }
        return(make_row(
            status = "missing",
            path = resolved,
            message = msg
        ))
    }

    issues <- character()

    act_size <- as.numeric(file.info(resolved)$size)
    size_match <- is.finite(act_size) &&
        is.finite(exp_size) &&
        act_size == exp_size
    if (!size_match) {
        issues <- c(
            issues,
            sprintf(
                "File size mismatch (expected %.0f bytes, actual %.0f bytes)",
                exp_size,
                act_size
            )
        )
    }

    sha_res <- tryCatch(
        list(
            ok = TRUE,
            value = repro__sha256_file(resolved)
        ),
        error = function(e) {
            list(ok = FALSE, value = NA_character_, error = conditionMessage(e))
        }
    )
    act_sha <- sha_res$value
    sha_match <- isTRUE(sha_res$ok) &&
        !is.na(act_sha) &&
        identical(act_sha, exp_sha)
    if (!sha_match) {
        if (!isTRUE(sha_res$ok)) {
            issues <- c(
                issues,
                sprintf("SHA-256 computation failed: %s", sha_res$error)
            )
        } else {
            issues <- c(
                issues,
                sprintf(
                    "SHA-256 mismatch (expected %s, actual %s)",
                    substr(exp_sha, 1L, 12L),
                    substr(act_sha, 1L, 12L)
                )
            )
        }
    }

    rb_ok <- NA
    if (isTRUE(readback)) {
        rb <- repro_verify__readback(
            path = resolved,
            artifact_type = atype,
            get_ddb_conn = get_ddb_conn
        )
        rb_ok <- isTRUE(rb$ok)
        if (!rb_ok) {
            issues <- c(issues, rb$message)
        }
    }

    if (qa_failed) {
        qa_parts <- character()
        if (identical(rec_qa_status, "fail")) {
            qa_parts <- c(qa_parts, "qa$status == 'fail'")
        }
        if (isFALSE(rec_readback_ok)) {
            qa_parts <- c(qa_parts, "qa$readback_verified == FALSE")
        }
        issues <- c(
            issues,
            sprintf(
                "Recorded QA failed (%s)",
                paste(qa_parts, collapse = ", ")
            )
        )
    }

    row_status <- if (!size_match) {
        "size_mismatch"
    } else if (!sha_match) {
        "sha256_mismatch"
    } else if (isTRUE(readback) && !isTRUE(rb_ok)) {
        "readback_failed"
    } else if (qa_failed) {
        "qa_failed"
    } else {
        "ok"
    }

    row_msg <- if (length(issues) > 0L) {
        paste(issues, collapse = "; ")
    } else if (identical(rec_qa_status, "warn")) {
        "Recorded QA status is 'warn'."
    } else {
        NA_character_
    }

    make_row(
        status = row_status,
        path = resolved,
        exists = TRUE,
        size_ok = size_match,
        sha256_ok = sha_match,
        readback_ok = rb_ok,
        actual_size = act_size,
        actual_sha256 = act_sha,
        message = row_msg
    )
}
# }}}

# Dispatch format-specific offline readback checks by artifact_type.
# repro_verify__readback {{{
repro_verify__readback <- function(path, artifact_type, get_ddb_conn) {
    if (identical(artifact_type, "epw")) {
        return(repro_verify__readback_epw(path))
    }
    if (identical(artifact_type, "parquet")) {
        return(repro_verify__readback_parquet(path, get_ddb_conn()))
    }
    list(
        ok = FALSE,
        message = sprintf(
            "Unsupported artifact_type for readback: '%s'",
            artifact_type
        )
    )
}
# }}}

# Re-parse an EPW file and confirm hourly timeline integrity (8760/8784 rows).
# repro_verify__readback_epw {{{
repro_verify__readback_epw <- function(path) {
    tryCatch(
        {
            epw <- suppressWarnings(EpwFile$new(path))
            morph_writer__validate_timeline(epw$data())
            list(ok = TRUE, message = NA_character_)
        },
        error = function(e) {
            list(
                ok = FALSE,
                message = sprintf(
                    "EPW readback failed: %s",
                    conditionMessage(e)
                )
            )
        }
    )
}
# }}}

# Readback a Parquet file via DuckDB to confirm format and metadata integrity.
# repro_verify__readback_parquet {{{
repro_verify__readback_parquet <- function(path, conn) {
    tryCatch(
        {
            sql <- sprintf(
                "SELECT COUNT(*) AS n FROM read_parquet(%s)",
                ddb_literal(conn, path)
            )
            res <- ddb_query(conn, sql)
            n_rows <- if (is.data.frame(res) && nrow(res) == 1L) {
                as.numeric(res[[1L]][[1L]])
            } else {
                NA_real_
            }
            if (!is.finite(n_rows) || n_rows < 0) {
                return(list(
                    ok = FALSE,
                    message = "Parquet readback failed: invalid row count returned."
                ))
            }
            list(ok = TRUE, message = NA_character_)
        },
        error = function(e) {
            list(
                ok = FALSE,
                message = sprintf(
                    "Parquet readback failed: %s",
                    conditionMessage(e)
                )
            )
        }
    )
}
# }}}

# Abort with a structured failure summary when strict = TRUE.
# repro_verify__abort_strict {{{
repro_verify__abort_strict <- function(res) {
    bad <- which(res[["status"]] != "ok")
    n_fail <- length(bad)
    n_total <- nrow(res)

    max_show <- 10L
    shown_idx <- bad[seq_len(min(n_fail, max_show))]
    bullet_lines <- vapply(
        shown_idx,
        function(i) {
            msg <- res[["message"]][[i]]
            if (is.na(msg) || !nzchar(msg)) {
                sprintf(
                    "[%s] %s",
                    res[["status"]][[i]],
                    res[["product_id"]][[i]]
                )
            } else {
                sprintf(
                    "[%s] %s: %s",
                    res[["status"]][[i]],
                    res[["product_id"]][[i]],
                    msg
                )
            }
        },
        character(1L)
    )
    # Reference pre-built strings via cli glue interpolation so literal braces
    # inside dynamic paths or error messages are never parsed as cli templates.
    bullets <- stats::setNames(
        sprintf("{bullet_lines[[%d]]}", seq_along(bullet_lines)),
        rep("x", length(bullet_lines))
    )

    if (n_fail > max_show) {
        n_more <- n_fail - max_show
        bullets <- c(
            bullets,
            "i" = "... and {n_more} more failing output(s)."
        )
    }

    cli::cli_abort(c(
        "Lock verification failed: {n_fail} of {n_total} output(s) did not pass.",
        bullets
    ))
}
# }}}

# vim: fdm=marker :
