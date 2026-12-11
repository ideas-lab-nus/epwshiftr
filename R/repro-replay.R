#' @include repro-core.R repro-verify.R repro-replay-compare.R repro-replay-pin.R repro-replay-exec.R
NULL

#' Replay or Verify a Reproducible Workflow from `Spec` and `Lock`
#'
#' Re-executes or verifies an `epwshiftr` workflow across all native pipelines
#' (`future_epw`, `extract_cmip6`, `extract_era5`, `reanalysis_epw`, and
#' `aggregate_epw`) using a declarative `Spec` (`spec.json` or `shift_spec`)
#' and a provenance `Lock` (`lock.json` or `shift_lock`).
#'
#' Three explicit replay modes are supported:
#' - `"strict"`: Requires `spec` whose canonical SHA-256 matches
#'   `lock$spec_sha256`. Enforces exact SHA-256 matching on rebound local
#'   baselines/inputs, pins CMIP6 queries to the exact locked file versions,
#'   `tracking_id`, and publisher checksums across any healthy replica data
#'   node (honoring OPeNDAP boundaries without silent whole-file HTTP fallback),
#'   restores fully expanded transform options and stochastic seeds from
#'   `lock$resolved_execution`, and compares every reproduced output against the
#'   original lock.
#' - `"upgrade"`: Re-executes under the declarative intent of `spec` (allowing
#'   newer upstream CMIP6/ERA5 versions, updated local baselines/inputs, or
#'   current package recipes/defaults), pairs outputs with the original lock,
#'   classifies each artifact into `"bit_exact"`, `"numerically_equivalent"`,
#'   or `"materially_drifted"` using explicit per-field physical tolerances,
#'   attributes observed differences strictly from recorded evidence, and writes
#'   a chained `Lock` recording `parent_lock_sha256`.
#' - `"verify"`: Performs offline-only artifact integrity verification by
#'   delegating directly to [shift_verify()] without network access or
#'   recomputation.
#'
#' @param spec Path to a `spec.json` file (`character(1)`) or a parsed
#'   `shift_spec` list. Required for `mode = "strict"` and `mode = "upgrade"`;
#'   optional for `mode = "verify"` (when provided in `"verify"`, validated
#'   against `spec.schema.json` and checked against `lock$spec_sha256`).
#' @param lock Path to a `lock.json` file (`character(1)`) or an already-parsed
#'   `shift_lock` list. Always validated strictly against `lock.schema.json`.
#' @param mode Replay mode: one of `"strict"` (default), `"upgrade"`, or
#'   `"verify"`.
#' @param dir Output delivery directory for `future_epw`, `reanalysis_epw`, and
#'   `aggregate_epw` (required in `"strict"`/`"upgrade"` for those pipelines),
#'   optional base directory in `"verify"`, or optional default destination for
#'   `lock.json` in `extract_cmip6`/`extract_era5`.
#' @param store Optional `epwshiftr` store directory for replay execution. Must
#'   not be nested inside `dir` (or vice versa). When `NULL` and `dir` is set,
#'   defaults to the sibling path `<dir>-store`.
#' @param baselines Optional local baseline EPW rebinding for `future_epw`:
#'   a directory path (scanned recursively for `*.epw`), a named character
#'   vector (`site_id -> path`), a character vector of EPW paths, a
#'   `data.frame(site_id, path)`, or `NULL` (resolved relative to
#'   `dirname(lock)`).
#' @param inputs Optional local non-baseline input rebinding:
#'   - `aggregate_epw`: directory of annual EPWs, character vector of paths, or
#'     `data.frame(site_id, year, path)`.
#'   - `reanalysis_epw` / `extract_era5`: local NetCDF path(s), directory of
#'     NetCDF files, existing reanalysis store directory, pre-extracted bundle
#'     list, or named list keyed by `site_id`.
#' @param files Optional named character vector mapping `product_id` to local
#'   file paths. Passed directly to [shift_verify()] in `mode = "verify"`, or
#'   used in `"strict"`/`"upgrade"` to locate original reference artifacts for
#'   numeric comparison when SHA-256 differs.
#' @param reference_dir Optional base directory holding original reference
#'   artifacts referenced by `lock$outputs[*]$path_hint`. Defaults to
#'   `dirname(lock)` when `lock` is a file path, or `NULL` otherwise.
#' @param tolerances Optional numeric comparison tolerances overriding
#'   per-field defaults (a single non-negative numeric scalar or a named
#'   numeric vector of per-field tolerances).
#' @param write_lock Optional logical flag controlling whether a new chained
#'   `lock.json` (`parent_lock_sha256`) is written after replay. Defaults to
#'   `TRUE` when `mode == "upgrade"` or `!is.null(lock_path)`, and `FALSE`
#'   otherwise.
#' @param lock_path Optional destination file path for writing the replayed
#'   `Lock` JSON. Defaults to `file.path(dir, "lock.json")` (or inside `store`
#'   for extraction pipelines) when `write_lock = TRUE`.
#' @param spec_path Optional destination file path for writing the paired
#'   `Spec` JSON alongside the replayed lock.
#' @param readback Logical flag (default `TRUE`). Forwarded to [shift_verify()]
#'   in `mode = "verify"`.
#' @param overwrite Logical scalar (default `FALSE`). When `FALSE`, refuses to
#'   overwrite an existing file at `lock_path` or `spec_path`.
#' @param ui A `ShiftUiOptions` object created by [shift_ui()].
#' @param ... Additional mode-specific arguments (in `mode = "verify"`,
#'   optional `strict = FALSE` forwarded to [shift_verify()]).
#'
#' @return In `mode = "verify"`, returns a `shift_verify_result` object from
#'   [shift_verify()]. In `mode = "strict"` or `mode = "upgrade"`, returns a
#'   [data.table::data.table()] with class
#'   `c("shift_replay_result", "data.table", "data.frame")` containing columns
#'   `product_id`, `original_product_id`, `pipeline`, `site_id`,
#'   `classification`, `expected_sha256`, `actual_sha256`, `max_abs_diff`,
#'   `max_abs_diff_field`, `drift_causes`, `qa_status`, `path`, and `message`,
#'   carrying attributes `mode`, `pipeline`, `original_lock_sha256`,
#'   `new_lock_sha256`, `spec_sha256`, `new_lock`, `new_lock_path`,
#'   `all_bit_exact`, and `all_equivalent`.
#' @examples
#' \dontrun{
#' # 1. Offline-only integrity verification (no network or recomputation)
#' shift_replay(lock = "outputs/lock.json", mode = "verify")
#'
#' # 2. Strict pinned replay with relocated local baseline EPWs
#' shift_replay(
#'     spec = "outputs/spec.json",
#'     lock = "outputs/lock.json",
#'     mode = "strict",
#'     dir = "replay-strict",
#'     baselines = "relocated-baselines/"
#' )
#'
#' # 3. Upgrade replay with explicit physical tolerances and chained lock
#' shift_replay(
#'     spec = "outputs/spec.json",
#'     lock = "outputs/lock.json",
#'     mode = "upgrade",
#'     dir = "replay-upgrade",
#'     tolerances = c(dry_bulb_temperature = 0.05, relative_humidity = 0.5)
#' )
#' }
#' @export
# shift_replay {{{
shift_replay <- function(
    spec = NULL,
    lock,
    mode = c("strict", "upgrade", "verify"),
    dir = NULL,
    store = NULL,
    baselines = NULL,
    inputs = NULL,
    files = NULL,
    reference_dir = NULL,
    tolerances = NULL,
    write_lock = NULL,
    lock_path = NULL,
    spec_path = NULL,
    readback = TRUE,
    overwrite = FALSE,
    ui = shift_ui(),
    ...
) {
    mode <- match.arg(mode)
    checkmate::assert_string(dir, min.chars = 1L, null.ok = TRUE)
    checkmate::assert_string(store, min.chars = 1L, null.ok = TRUE)
    checkmate::assert_string(reference_dir, min.chars = 1L, null.ok = TRUE)
    checkmate::assert_flag(write_lock, null.ok = TRUE)
    checkmate::assert_string(lock_path, min.chars = 1L, null.ok = TRUE)
    checkmate::assert_string(spec_path, min.chars = 1L, null.ok = TRUE)
    checkmate::assert_flag(readback)
    checkmate::assert_flag(overwrite)
    if (is.null(ui)) {
        ui <- shift_ui()
    }
    if (!S7::S7_inherits(ui, ShiftUiOptions)) {
        cli::cli_abort("{.arg ui} must be created by {.fn shift_ui}.")
    }

    dots <- list(...)
    if (identical(mode, "verify")) {
        unknown <- setdiff(names(dots), "strict")
        if (length(unknown)) {
            cli::cli_abort(
                "Unknown argument(s) for {.fn shift_replay} in verify mode: {.arg {unknown}}."
            )
        }
    } else if (length(dots)) {
        cli::cli_abort(
            "Unexpected additional argument(s) passed to {.fn shift_replay}: {.arg {names(dots)}}."
        )
    }

    files <- repro_verify__validate_files(files)
    if (!is.null(tolerances)) {
        repro_replay__default_tolerances("epw", overrides = tolerances)
    }

    lock_is_path <- is.character(lock)
    loaded_lock <- repro_verify__load_lock(lock, dir = NULL)
    orig_lock <- loaded_lock$lock
    original_lock_sha256 <- loaded_lock$lock_sha256
    lock_dir <- if (isTRUE(lock_is_path)) loaded_lock$base_dir else NULL
    pipeline <- state__chr1(orig_lock$pipeline)

    if (identical(mode, "verify")) {
        if (!is.null(spec)) {
            loaded_spec <- repro_replay__load_spec(spec)
            if (!identical(loaded_spec$spec$pipeline, pipeline)) {
                cli::cli_abort(
                    c(
                        "Spec pipeline ({.val {loaded_spec$spec$pipeline}}) does not match lock pipeline ({.val {pipeline}})."
                    ),
                    class = "epwshiftr_replay_spec_mismatch"
                )
            }
            if (!identical(loaded_spec$spec_sha256, orig_lock$spec_sha256)) {
                cli::cli_abort(
                    c(
                        "Spec canonical SHA-256 does not match `lock$spec_sha256`.",
                        "x" = "Lock `spec_sha256`: {.val {orig_lock$spec_sha256}}",
                        "x" = "Spec `sha256`:      {.val {loaded_spec$spec_sha256}}"
                    ),
                    class = "epwshiftr_replay_spec_mismatch"
                )
            }
        }
        verify_strict <- if ("strict" %in% names(dots)) {
            checkmate::assert_flag(dots$strict, .var.name = "strict")
            isTRUE(dots$strict)
        } else {
            FALSE
        }
        return(shift_verify(
            lock = lock,
            dir = dir,
            files = files,
            readback = readback,
            strict = verify_strict
        ))
    }

    if (is.null(spec)) {
        cli::cli_abort(
            "{.arg spec} is required when {.arg mode} is {.val {mode}}."
        )
    }
    loaded_spec <- repro_replay__load_spec(spec)
    spec_obj <- loaded_spec$spec
    spec_sha256 <- loaded_spec$spec_sha256

    if (!identical(spec_obj$pipeline, pipeline)) {
        cli::cli_abort(
            c(
                "Spec pipeline ({.val {spec_obj$pipeline}}) does not match lock pipeline ({.val {pipeline}})."
            ),
            class = "epwshiftr_replay_spec_mismatch"
        )
    }
    if (
        identical(mode, "strict") &&
            !identical(spec_sha256, orig_lock$spec_sha256)
    ) {
        cli::cli_abort(
            c(
                "Strict replay aborted: `spec` does not match `lock$spec_sha256`.",
                "x" = "Lock `spec_sha256`: {.val {orig_lock$spec_sha256}}",
                "x" = "Spec `sha256`:      {.val {spec_sha256}}",
                "i" = "Provide the exact `spec.json` paired with `lock.json`, or run with `mode = \"upgrade\"`."
            ),
            class = "epwshiftr_replay_spec_mismatch",
            expected_spec_sha256 = orig_lock$spec_sha256,
            actual_spec_sha256 = spec_sha256
        )
    }

    do_write_lock <- if (is.null(write_lock)) {
        identical(mode, "upgrade") || !is.null(lock_path)
    } else {
        isTRUE(write_lock)
    }

    # Pre-check lock/spec output overwrite guard before running heavy pipelines.
    prelim_lock_path <- if (!isTRUE(do_write_lock)) {
        NULL
    } else if (!is.null(lock_path)) {
        store_normalize_path(lock_path)
    } else if (!is.null(dir)) {
        file.path(store_normalize_path(dir), "lock.json")
    } else {
        NULL
    }
    if (!isTRUE(overwrite)) {
        if (!is.null(prelim_lock_path) && file.exists(prelim_lock_path)) {
            cli::cli_abort(
                "Output file already exists: {.path {prelim_lock_path}}. Set {.arg overwrite = TRUE} to replace it."
            )
        }
        if (!is.null(spec_path) && file.exists(spec_path)) {
            cli::cli_abort(
                "Output file already exists: {.path {spec_path}}. Set {.arg overwrite = TRUE} to replace it."
            )
        }
    }

    exec_res <- repro_replay__execute_pipeline(
        pipeline = pipeline,
        spec = spec_obj,
        lock = orig_lock,
        mode = mode,
        dir = dir,
        store = store,
        baselines = baselines,
        inputs = inputs,
        lock_dir = lock_dir,
        ui = ui
    )

    resolved_lock_path <- if (!isTRUE(do_write_lock)) {
        NULL
    } else if (!is.null(prelim_lock_path)) {
        prelim_lock_path
    } else {
        file.path(exec_res$output_dir, "lock.json")
    }

    spec_for_lock <- structure(
        unclass(spec_obj),
        class = c("shift_spec", "list")
    )
    new_lock <- shift_lock(
        x = exec_res$result,
        path = resolved_lock_path,
        spec = spec_for_lock,
        spec_path = spec_path,
        store = exec_res$store,
        output_dir = exec_res$output_dir,
        external_references = spec_obj$external_references,
        parent_lock_sha256 = original_lock_sha256,
        overwrite = overwrite
    )

    new_lock_sha256 <- if (
        !is.null(resolved_lock_path) && file.exists(resolved_lock_path)
    ) {
        repro__sha256_file(resolved_lock_path)
    } else {
        repro__canonical_sha256(new_lock)
    }

    resolved_ref_dir <- if (!is.null(reference_dir)) {
        store_normalize_path(reference_dir)
    } else {
        lock_dir
    }

    repro_replay__build_result(
        orig_lock = orig_lock,
        new_lock = new_lock,
        mode = mode,
        original_lock_sha256 = original_lock_sha256,
        new_lock_sha256 = new_lock_sha256,
        spec_sha256 = spec_sha256,
        new_lock_path = if (!is.null(resolved_lock_path)) {
            resolved_lock_path
        } else {
            NA_character_
        },
        new_dir = exec_res$output_dir,
        reference_dir = resolved_ref_dir,
        files = files,
        tolerances = tolerances
    )
}
# }}}

#' @rdname shift_replay
#' @param x A `shift_replay_result` object returned by [shift_replay()].
#' @export
# print.shift_replay_result {{{
print.shift_replay_result <- function(x, ...) {
    mode <- state__chr1(attr(x, "mode", exact = TRUE), default = "unknown")
    pipeline <- state__chr1(
        attr(x, "pipeline", exact = TRUE),
        default = "unknown"
    )
    all_bit <- isTRUE(attr(x, "all_bit_exact", exact = TRUE))
    all_eq <- isTRUE(attr(x, "all_equivalent", exact = TRUE))
    orig_sha <- state__chr1(attr(x, "original_lock_sha256", exact = TRUE))
    new_sha <- state__chr1(attr(x, "new_lock_sha256", exact = TRUE))
    spec_sha <- state__chr1(attr(x, "spec_sha256", exact = TRUE))
    new_path <- state__chr1(attr(x, "new_lock_path", exact = TRUE))

    n_total <- nrow(x)
    classes <- if (n_total > 0L && "classification" %in% names(x)) {
        as.character(x[["classification"]])
    } else {
        character()
    }
    n_eq <- sum(classes %in% c("bit_exact", "numerically_equivalent"))

    cls_summary <- if (n_total > 0L) {
        counts <- table(classes)
        ordered_keys <- intersect(
            c(
                "bit_exact",
                "numerically_equivalent",
                "materially_drifted",
                "missing",
                "failed"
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

    short_sha <- function(s) {
        if (is.na(s) || !nzchar(s)) "NA" else substr(s, 1L, 12L)
    }

    lines <- cli::cli_fmt({
        cli::cli_rule(
            left = "epwshiftr Workflow Replay ({.val {mode}})",
            right = "{.field {pipeline}}"
        )
        if (all_bit) {
            cli::cli_alert_success(
                "{n_eq}/{n_total} output(s) bit-exact ({cls_summary})."
            )
        } else if (all_eq) {
            cli::cli_alert_success(
                "{n_eq}/{n_total} output(s) equivalent ({cls_summary})."
            )
        } else {
            cli::cli_alert_danger(
                "{n_eq}/{n_total} output(s) equivalent ({cls_summary})."
            )
        }
        cli::cli_text(
            "parent lock: {.val {short_sha(orig_sha)}} | new lock: {.val {short_sha(new_sha)}} | spec: {.val {short_sha(spec_sha)}}"
        )
        if (!is.na(new_path) && nzchar(new_path)) {
            cli::cli_text("lock file: {.path {new_path}}")
        }
    })
    cat(lines, sep = "\n")

    out <- data.table::copy(x)
    data.table::setattr(
        out,
        "class",
        setdiff(class(out), "shift_replay_result")
    )
    print(out, ...)
    invisible(x)
}
# }}}

# Load, verify secret-free, compute canonical SHA-256, and strictly validate a
# Spec JSON file or parsed list against spec.schema.json.
# repro_replay__load_spec {{{
repro_replay__load_spec <- function(spec) {
    if (is.character(spec)) {
        checkmate::assert_string(spec, min.chars = 1L)
        if (!file.exists(spec) || dir.exists(spec)) {
            cli::cli_abort("Spec file does not exist: {.path {spec}}.")
        }
        spec_path <- store_normalize_path(spec)
        spec_obj <- tryCatch(
            jsonlite::fromJSON(spec_path, simplifyVector = FALSE),
            error = function(e) {
                err_msg <- conditionMessage(e)
                cli::cli_abort(
                    c(
                        "Failed to parse spec JSON file {.path {spec_path}}.",
                        "x" = "{err_msg}"
                    ),
                    parent = e
                )
            }
        )
    } else if (is.list(spec) && !is.data.frame(spec)) {
        spec_obj <- unclass(spec)
    } else {
        cli::cli_abort(
            "{.arg spec} must be a path to a spec JSON file or a parsed {.cls shift_spec} list."
        )
    }

    repro__assert_no_secrets(spec_obj, context = "spec")
    schema__validate_spec(spec_obj, mode = "assert", name = "spec")

    list(
        spec = spec_obj,
        spec_sha256 = repro__canonical_sha256(spec_obj)
    )
}
# }}}

# vim: fdm=marker :
