# CLI Reproducibility Subcommands & Option Parsers
#
# Exposes `epwshiftr shift spec`, `epwshiftr shift lock`,
# `epwshiftr shift verify`, and `epwshiftr shift replay`, plus shared CLI
# option parsers (`--baseline-dir`, `--baseline`, `--input`, `--file`,
# `--tolerance`) and JSON serialization adapters.

# Parse repeatable KEY=VALUE CLI options into a named character vector.
# Rejects duplicate keys unless `allow_duplicates = TRUE`.
# cli_repro__parse_kv_map {{{
cli_repro__parse_kv_map <- function(
    values,
    flag_name,
    allow_duplicates = FALSE
) {
    if (is.null(values) || !length(values)) {
        return(NULL)
    }
    n <- length(values)
    keys <- character(n)
    vals <- character(n)
    for (i in seq_len(n)) {
        entry <- values[[i]]
        if (!grepl("=", entry, fixed = TRUE)) {
            epwshiftr_cli_usage_abort(sprintf(
                "%s expects KEY=VALUE, got: %s",
                flag_name,
                entry
            ))
        }
        key <- trimws(sub("=.*$", "", entry))
        val <- sub("^[^=]*=", "", entry)
        if (!nzchar(key)) {
            epwshiftr_cli_usage_abort(sprintf(
                "%s has an empty key: %s",
                flag_name,
                entry
            ))
        }
        if (!nzchar(val)) {
            epwshiftr_cli_usage_abort(sprintf(
                "%s has an empty value for key '%s'.",
                flag_name,
                key
            ))
        }
        keys[[i]] <- key
        vals[[i]] <- val
    }
    if (!isTRUE(allow_duplicates)) {
        dup <- unique(keys[duplicated(keys)])
        if (length(dup)) {
            epwshiftr_cli_usage_abort(sprintf(
                "Duplicate key(s) for %s: %s.",
                flag_name,
                paste(dup, collapse = ", ")
            ))
        }
    }
    stats::setNames(vals, keys)
}
# }}}

# Parse mutually exclusive `--baseline-dir DIR` or repeatable `--baseline SITE=PATH`.
# Returns a list(dir = <chr1|NULL>, map = <named chr|NULL>, value = <arg for shift_replay>).
# cli_repro__parse_baseline_args {{{
cli_repro__parse_baseline_args <- function(
    baseline_dir = NULL,
    baseline_kv = character()
) {
    has_dir <- !is.null(baseline_dir) && nzchar(baseline_dir)
    has_kv <- length(baseline_kv) > 0L
    if (has_dir && has_kv) {
        epwshiftr_cli_usage_abort(
            "Supply either --baseline-dir or --baseline, not both."
        )
    }
    if (has_dir) {
        return(list(
            dir = baseline_dir,
            map = NULL,
            value = baseline_dir
        ))
    }
    if (has_kv) {
        kv_map <- cli_repro__parse_kv_map(baseline_kv, "--baseline")
        return(list(
            dir = NULL,
            map = kv_map,
            value = kv_map
        ))
    }
    list(dir = NULL, map = NULL, value = NULL)
}
# }}}

# Parse repeatable `--input PATH` or `--input KEY=PATH` for `shift replay`.
# Supports:
# - bare paths/directories -> unnamed character vector
# - `YEAR=PATH` -> data.frame(year, path) for `aggregate_epw`
# - `SITE:YEAR=PATH` -> data.frame(site_id, year, path) for `aggregate_epw`
# - `SITE=PATH` (repeatable per site) -> named list(site = chr paths) for reanalysis
# cli_repro__parse_inputs {{{
cli_repro__parse_inputs <- function(values) {
    if (is.null(values) || !length(values)) {
        return(NULL)
    }
    has_eq <- grepl("=", values, fixed = TRUE)
    if (!any(has_eq)) {
        if (any(!nzchar(trimws(values)))) {
            epwshiftr_cli_usage_abort("--input path cannot be empty.")
        }
        return(values)
    }
    if (!all(has_eq)) {
        epwshiftr_cli_usage_abort(
            "--input entries must all be PATH or all be KEY=PATH."
        )
    }
    kv <- cli_repro__parse_kv_map(
        values,
        "--input",
        allow_duplicates = TRUE
    )
    keys <- names(kv)
    vals <- unname(kv)

    if (all(grepl("^[0-9]{4}$", keys))) {
        return(data.frame(
            year = as.integer(keys),
            path = vals,
            stringsAsFactors = FALSE
        ))
    }
    if (all(grepl("^[^:]+:[0-9]{4}$", keys))) {
        sids <- sub(":[0-9]{4}$", "", keys)
        yrs <- as.integer(sub("^.*:([0-9]{4})$", "\\1", keys))
        return(data.frame(
            site_id = sids,
            year = yrs,
            path = vals,
            stringsAsFactors = FALSE
        ))
    }

    unique_keys <- unique(keys)
    grouped <- stats::setNames(vector("list", length(unique_keys)), unique_keys)
    for (k in unique_keys) {
        grouped[[k]] <- vals[keys == k]
    }
    grouped
}
# }}}

# Parse repeatable `--tolerance FIELD=VAL` (or single scalar `--tolerance VAL`).
# cli_repro__parse_tolerances {{{
cli_repro__parse_tolerances <- function(values) {
    if (is.null(values) || !length(values)) {
        return(NULL)
    }
    if (length(values) == 1L && !grepl("=", values[[1L]], fixed = TRUE)) {
        num <- suppressWarnings(as.numeric(values[[1L]]))
        if (!checkmate::test_number(num, lower = 0, finite = TRUE)) {
            epwshiftr_cli_usage_abort(sprintf(
                "--tolerance must be a non-negative finite number, got: %s",
                values[[1L]]
            ))
        }
        return(num)
    }
    kv <- cli_repro__parse_kv_map(values, "--tolerance")
    n <- length(kv)
    nums <- numeric(n)
    nms <- names(kv)
    for (i in seq_len(n)) {
        num <- suppressWarnings(as.numeric(kv[[i]]))
        if (!checkmate::test_number(num, lower = 0, finite = TRUE)) {
            epwshiftr_cli_usage_abort(sprintf(
                "--tolerance value for '%s' must be a non-negative finite number, got: %s",
                nms[[i]],
                kv[[i]]
            ))
        }
        nums[[i]] <- num
    }
    stats::setNames(nums, nms)
}
# }}}

# Resolve the mutually exclusive target (`--run`, `--batch`, or `--dir`) for
# `shift spec` and `shift lock` without creating a default store for `--dir`.
# cli_repro__resolve_export_target {{{
cli_repro__resolve_export_target <- function(parsed, store) {
    run_id <- parsed$options[["--run"]]
    batch_id <- parsed$options[["--batch"]]
    dir_opt <- parsed$options[["--dir"]]

    supplied <- c(
        !is.null(run_id),
        !is.null(batch_id),
        !is.null(dir_opt)
    )
    if (sum(supplied) != 1L) {
        epwshiftr_cli_usage_abort(
            "Supply exactly one of --run, --batch, or --dir."
        )
    }

    if (!is.null(dir_opt)) {
        expanded <- path.expand(dir_opt)
        if (!dir.exists(expanded)) {
            cli::cli_abort("Directory does not exist: {.path {dir_opt}}.")
        }
        return(list(
            x = store_normalize_path(expanded),
            store = store
        ))
    }

    effective_store <- if (is.null(store)) {
        esg_store_dir(init = FALSE)
    } else {
        store
    }
    id <- epwshiftr_cli_required_single_id(
        parsed,
        if (!is.null(batch_id)) "--batch" else "--run"
    )
    list(
        x = shift_get(id, store = effective_store),
        store = effective_store
    )
}
# }}}

# Export a Draft 2020-12 `Spec` from a persisted run, batch, or output dir.
# cli_repro__shift_spec {{{
cli_repro__shift_spec <- function(store, args) {
    parsed <- epwshiftr_cli_parse_command(
        args,
        flags = "--overwrite",
        options = c("--run", "--batch", "--dir", "--output"),
        no_positionals = TRUE
    )
    target <- cli_repro__resolve_export_target(parsed, store)
    output <- parsed$options[["--output"]]
    spec <- shift_spec(
        x = target$x,
        path = output,
        store = target$store,
        overwrite = isTRUE(parsed$flags[["--overwrite"]])
    )
    if (!is.null(output)) {
        attr(spec, "cli_output_path") <- store_normalize_path(output)
    }
    spec
}
# }}}

# Export a Draft 2020-12 `Lock` (and optional paired `Spec`) from a persisted
# run, batch, or output directory.
# cli_repro__shift_lock {{{
cli_repro__shift_lock <- function(store, args) {
    parsed <- epwshiftr_cli_parse_command(
        args,
        flags = "--overwrite",
        options = c(
            "--run",
            "--batch",
            "--dir",
            "--output",
            "--spec-output",
            "--output-dir"
        ),
        no_positionals = TRUE
    )
    target <- cli_repro__resolve_export_target(parsed, store)
    output <- parsed$options[["--output"]]
    spec_output <- parsed$options[["--spec-output"]]
    lock <- shift_lock(
        x = target$x,
        path = output,
        spec_path = spec_output,
        store = target$store,
        output_dir = parsed$options[["--output-dir"]],
        overwrite = isTRUE(parsed$flags[["--overwrite"]])
    )
    if (!is.null(output)) {
        attr(lock, "cli_output_path") <- store_normalize_path(output)
    }
    if (!is.null(spec_output)) {
        attr(lock, "cli_spec_output_path") <- store_normalize_path(spec_output)
    }
    lock
}
# }}}

# Offline-only artifact integrity verification against `lock.json` without
# opening or creating any `EsgStore`.
# cli_repro__shift_verify {{{
cli_repro__shift_verify <- function(store, args) {
    parsed <- epwshiftr_cli_parse_command(
        args,
        flags = c("--no-readback", "--strict"),
        options = c("--lock", "--dir"),
        multi_options = "--file",
        no_positionals = TRUE
    )
    lock_path <- epwshiftr_cli_required_option(parsed, "--lock")
    files_map <- cli_repro__parse_kv_map(parsed$options[["--file"]], "--file")
    shift_verify(
        lock = lock_path,
        dir = parsed$options[["--dir"]],
        files = files_map,
        readback = !isTRUE(parsed$flags[["--no-readback"]]),
        strict = isTRUE(parsed$flags[["--strict"]]),
        store = store
    )
}
# }}}

# Replay or verify a reproducible workflow from `lock.json` and `spec.json`.
# Never eagerly creates a default store in `mode = "verify"`.
# cli_repro__shift_replay {{{
cli_repro__shift_replay <- function(
    store,
    args,
    json = FALSE,
    jsonl = FALSE,
    quiet = FALSE
) {
    parsed <- epwshiftr_cli_parse_command(
        args,
        flags = c(
            "--no-write-lock",
            "--no-readback",
            "--overwrite",
            CLI_UI_FLAGS
        ),
        options = c(
            "--lock",
            "--spec",
            "--mode",
            "--dir",
            "--baseline-dir",
            "--reference-dir",
            "--lock-output",
            "--spec-output"
        ),
        multi_options = c("--baseline", "--input", "--file", "--tolerance"),
        no_positionals = TRUE
    )
    lock_path <- epwshiftr_cli_required_option(parsed, "--lock")
    mode <- epwshiftr_cli_choice(
        parsed$options[["--mode"]],
        c("strict", "upgrade", "verify"),
        "--mode",
        default = "strict"
    )
    spec_path <- parsed$options[["--spec"]]
    if (is.null(spec_path) && !identical(mode, "verify")) {
        epwshiftr_cli_usage_abort(sprintf(
            "--spec is required when --mode is %s.",
            mode
        ))
    }

    no_write_lock <- isTRUE(parsed$flags[["--no-write-lock"]])
    lock_output <- parsed$options[["--lock-output"]]
    if (no_write_lock && !is.null(lock_output)) {
        epwshiftr_cli_usage_abort(
            "--no-write-lock and --lock-output cannot be used together."
        )
    }

    baseline_args <- cli_repro__parse_baseline_args(
        baseline_dir = parsed$options[["--baseline-dir"]],
        baseline_kv = parsed$options[["--baseline"]]
    )
    inputs_arg <- cli_repro__parse_inputs(parsed$options[["--input"]])
    files_arg <- cli_repro__parse_kv_map(parsed$options[["--file"]], "--file")
    tolerances_arg <- cli_repro__parse_tolerances(
        parsed$options[["--tolerance"]]
    )

    ui <- epwshiftr_cli_task_ui(
        parsed,
        json = json,
        jsonl = jsonl,
        quiet = quiet
    )

    shift_replay(
        spec = spec_path,
        lock = lock_path,
        mode = mode,
        dir = parsed$options[["--dir"]],
        store = store,
        baselines = baseline_args$value,
        inputs = inputs_arg,
        files = files_arg,
        reference_dir = parsed$options[["--reference-dir"]],
        tolerances = tolerances_arg,
        write_lock = if (no_write_lock) FALSE else NULL,
        lock_path = lock_output,
        spec_path = parsed$options[["--spec-output"]],
        readback = !isTRUE(parsed$flags[["--no-readback"]]),
        overwrite = isTRUE(parsed$flags[["--overwrite"]]),
        ui = ui
    )
}
# }}}

# Convert reproducibility CLI results into self-describing JSON payloads while
# leaving all other CLI command results untouched.
# cli_repro__json_payload {{{
cli_repro__json_payload <- function(x) {
    na_to_null <- function(v) {
        if (is.null(v) || !length(v) || (length(v) == 1L && is.na(v))) {
            NULL
        } else {
            v
        }
    }
    if (inherits(x, "shift_spec") || inherits(x, "shift_lock")) {
        return(unclass(x))
    }
    if (inherits(x, "shift_verify_result")) {
        return(list(
            pipeline = na_to_null(attr(x, "pipeline", exact = TRUE)),
            lock_sha256 = na_to_null(attr(x, "lock_sha256", exact = TRUE)),
            spec_sha256 = na_to_null(attr(x, "spec_sha256", exact = TRUE)),
            all_valid = isTRUE(attr(x, "all_valid", exact = TRUE)),
            outputs = data.table::as.data.table(x)
        ))
    }
    if (inherits(x, "shift_replay_result")) {
        dt <- data.table::copy(data.table::as.data.table(x))
        if ("drift_causes" %in% names(dt) && nrow(dt) > 0L) {
            data.table::set(
                dt,
                j = "drift_causes",
                value = lapply(dt[["drift_causes"]], repro__json_array)
            )
        }
        return(list(
            mode = na_to_null(attr(x, "mode", exact = TRUE)),
            pipeline = na_to_null(attr(x, "pipeline", exact = TRUE)),
            original_lock_sha256 = na_to_null(attr(
                x,
                "original_lock_sha256",
                exact = TRUE
            )),
            new_lock_sha256 = na_to_null(attr(
                x,
                "new_lock_sha256",
                exact = TRUE
            )),
            spec_sha256 = na_to_null(attr(x, "spec_sha256", exact = TRUE)),
            new_lock_path = na_to_null(attr(x, "new_lock_path", exact = TRUE)),
            all_bit_exact = isTRUE(attr(x, "all_bit_exact", exact = TRUE)),
            all_equivalent = isTRUE(attr(x, "all_equivalent", exact = TRUE)),
            outputs = dt
        ))
    }
    x
}
# }}}

# vim: fdm=marker :
