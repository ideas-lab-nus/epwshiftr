#' @include shift-stage.R cmip6-availability.R
NULL

# Ergonomic future-weather batches
# ShiftBatch groups independently resumable future-weather plans or runs. It
# adds no comparison statistics and retains each method's ordinary ShiftStage
# result as the authoritative execution record.
# ShiftBatch {{{
ShiftBatch <- S7::new_class("ShiftBatch", parent = ShiftStage)
# }}}

SHIFT_BATCH_IDENTITY_COLS <- STATE_SHIFT_BATCH_IDENTITY_COLS

SHIFT_BATCH_ACTIVE_STATUSES <- STATE_ACTIVE_STATUSES
SHIFT_BATCH_LIVE_STATUSES <- STATE_LIVE_STATUSES

# Read child statuses consistently without repeating vapply boilerplate.
# shift_batch__child_statuses {{{
shift_batch__child_statuses <- function(children, refresh = FALSE) {
    vapply(
        children,
        function(child) shift_status(child, refresh = refresh),
        character(1L)
    )
}
# }}}

# Read a lock-protected sidecar file only when its batch directory exists.
# shift_batch__locked_read {{{
shift_batch__locked_read <- function(root, path, reader, timeout = 30) {
    if (!dir.exists(root)) {
        return(NULL)
    }
    state__with_lock(
        path,
        {
            if (file.exists(path)) reader(path) else NULL
        },
        timeout = timeout
    )
}
# }}}

# Return the active coordinator job record, or NULL when idle or terminal.
# shift_batch__active_job {{{
shift_batch__active_job <- function(root) {
    job <- shift_batch_execution__job_read(root)
    if (!is.null(job) && job$status %in% SHIFT_BATCH_ACTIVE_STATUSES) {
        return(job)
    }
    NULL
}
# }}}

# Construct a ShiftBatch stage object with uniform ids, metadata and diagnostics.
# shift_batch__new {{{
shift_batch__new <- function(
    batch_id,
    batch_root,
    children,
    manifest,
    periods,
    climate,
    discovery,
    shared_plan,
    output_dir,
    dry_run,
    shared_failure = NULL,
    shared_failure_history = NULL,
    selected_models = discovery$identities
) {
    shift_stage__new(
        ShiftBatch,
        "batch",
        store_path = batch_root,
        ids = list(
            batch_id = batch_id,
            child_ids = lapply(children, function(child) child@ids)
        ),
        meta = list(
            children = children,
            manifest = manifest,
            periods = periods,
            climate = climate,
            discovery = discovery,
            shared_plan = shared_plan,
            shared_failure = shared_failure,
            shared_failure_history = shared_failure_history,
            selected_models = selected_models,
            output_dir = output_dir,
            dry_run = dry_run
        ),
        diagnostics = shift_batch__diagnostics(
            children,
            manifest,
            refresh = FALSE
        )
    )
}
# }}}

# Resolve one unqualified method key from lightweight static records and build
# only its selected transform. Counting every reconstruction preserves the
# existing ambiguity rule across both scales and reconstruction choices.
# shift_batch__transform_from_method {{{
shift_batch__transform_from_method <- function(method, records) {
    matches <- Filter(
        function(record) identical(record$method, method),
        records
    )
    configurations <- sum(vapply(
        matches,
        function(record) length(record$reconstructions),
        integer(1L)
    ))
    if (!configurations) {
        cli::cli_abort(c(
            "Unknown weather method {.val {method}}.",
            "i" = "Use {.fn weather_transforms} to list method keys."
        ))
    }
    if (configurations != 1L) {
        cli::cli_abort(c(
            "Weather method {.val {method}} has more than one configuration.",
            "i" = paste(
                "Use the applicable scale-specific constructor and",
                "pass its result through `transform`."
            )
        ))
    }

    record <- matches[[1L]]
    transform__new(record$scale, record$method)
}
# }}}

# Resolve transforms or concise method keys through the canonical transform
# records. Keys with multiple valid configurations remain explicit errors
# instead of silently selecting a scale or reconstruction that the caller did
# not request.
# shift_batch__transforms {{{
shift_batch__transforms <- function(transform = NULL) {
    if (is.null(transform)) {
        cli::cli_abort(
            "Supply one or more weather transforms or unambiguous method keys in `transform`."
        )
    }
    values <- if (S7::S7_inherits(transform, WeatherTransformSpec)) {
        list(transform)
    } else if (is.character(transform)) {
        if (
            !length(transform) ||
                anyNA(transform) ||
                any(!nzchar(transform)) ||
                anyDuplicated(transform)
        ) {
            cli::cli_abort(
                "`transform` must contain unique, non-empty method keys or WeatherTransformSpec objects."
            )
        }
        records <- weather_method__transform_records()
        lapply(transform, function(method) {
            shift_batch__transform_from_method(method, records)
        })
    } else if (
        is.list(transform) &&
            length(transform) &&
            all(vapply(
                transform,
                function(value) {
                    S7::S7_inherits(value, WeatherTransformSpec)
                },
                logical(1L)
            ))
    ) {
        transform
    } else {
        cli::cli_abort(
            "`transform` must be a WeatherTransformSpec, a list of WeatherTransformSpec objects, or a character vector of method keys."
        )
    }
    keys <- vapply(values, shift_batch__transform_key, character(1L))
    if (anyDuplicated(keys)) {
        cli::cli_abort("Every selected weather transform must be unique.")
    }
    stats::setNames(values, keys)
}
# }}}

# Build a stable, path-safe identity that distinguishes scale and optional
# reconstruction while retaining the concise published method key in outputs.
# shift_batch__transform_key {{{
shift_batch__transform_key <- function(transform) {
    parts <- c(transform@scale, transform@method)
    if (
        !is.na(transform@reconstruction) &&
            nzchar(transform@reconstruction)
    ) {
        parts <- c(parts, transform@reconstruction)
    }
    paste(parts, collapse = "-")
}
# }}}

# Keep user-facing output and store paths portable across supported platforms.
# shift_batch__path_component {{{
shift_batch__path_component <- function(value) {
    value <- gsub("[^A-Za-z0-9._-]+", "-", as.character(value))
    value <- gsub("^-+|-+$", "", value)
    data.table::fifelse(nzchar(value), value, "item")
}
# }}}

# Keep batch selection and child-run identities in one small durable receipt.
# Encode an EpwAggregateSpec (or NULL/plain value) into JSON-safe structures.
# shift_batch__aggregate_to_json {{{
shift_batch__aggregate_to_json <- function(agg) {
    if (is.null(agg)) {
        return(NULL)
    }
    if (S7::S7_inherits(agg, EpwAggregateSpec)) {
        return(list(
            kind = "epw_aggregate_spec",
            method = agg@method,
            weights = state__atomic_to_json(agg@weights),
            boundary_smoothing_hours = as.integer(agg@boundary_smoothing_hours),
            options = state__value_to_json(agg@options),
            id = agg@id,
            fn_hash = agg@fn_hash,
            fn_rds_b64 = if (is.function(agg@fn)) {
                jsonlite::base64_enc(serialize(agg@fn, NULL, version = 3L))
            } else {
                NULL
            }
        ))
    }
    state__value_to_json(agg)
}
# }}}

# Restore an EpwAggregateSpec (or plain value) serialized into batch-receipt.json.
# shift_batch__aggregate_from_json {{{
shift_batch__aggregate_from_json <- function(raw) {
    if (is.null(raw)) {
        return(NULL)
    }
    if (is.list(raw) && identical(raw$kind, "epw_aggregate_spec")) {
        fn <- if (!is.null(raw$fn_rds_b64)) {
            unserialize(jsonlite::base64_dec(raw$fn_rds_b64))
        } else {
            NULL
        }
        return(EpwAggregateSpec(
            method = as.character(raw$method),
            weights = state__atomic_from_json(raw$weights),
            boundary_smoothing_hours = as.integer(raw$boundary_smoothing_hours),
            options = state__value_from_json(raw$options),
            id = as.character(raw$id),
            fn = fn,
            fn_hash = as.character(raw$fn_hash)
        ))
    }
    state__value_from_json(raw)
}
# }}}

# Encode a batch receipt list while preserving data.table schemas, list
# columns, Inf/NA/NULL distinctions, and EpwAggregateSpec S7 objects.
# shift_batch__receipt_to_json {{{
shift_batch__receipt_to_json <- function(receipt) {
    nms <- names(receipt)
    out <- stats::setNames(vector("list", length(receipt)), nms)
    for (nm in nms) {
        out[[nm]] <- if (identical(nm, "aggregate_spec")) {
            shift_batch__aggregate_to_json(receipt[[nm]])
        } else {
            state__value_to_json(receipt[[nm]])
        }
    }
    out
}
# }}}

# Decode a batch receipt JSON payload produced by shift_batch__receipt_to_json().
# shift_batch__receipt_from_json {{{
shift_batch__receipt_from_json <- function(raw) {
    if (!is.list(raw) || is.null(names(raw))) {
        cli::cli_abort("Invalid batch receipt JSON payload.")
    }
    nms <- names(raw)
    out <- stats::setNames(vector("list", length(raw)), nms)
    for (nm in nms) {
        out[[nm]] <- if (identical(nm, "aggregate_spec")) {
            shift_batch__aggregate_from_json(raw[[nm]])
        } else {
            state__value_from_json(raw[[nm]])
        }
    }
    out
}
# }}}

# Resolve the parent store root from a batches/<batch_id> directory path.
# shift_batch__root_from_batch_dir {{{
shift_batch__root_from_batch_dir <- function(batch_root, fallback = NULL) {
    if (
        checkmate::test_string(batch_root, min.chars = 1L) &&
            identical(basename(dirname(batch_root)), "batches")
    ) {
        return(dirname(dirname(batch_root)))
    }
    fallback
}
# }}}

# Attach unified root store references (reanalysis and subset caches) onto a
# reopened child stage when its physical store_path is the shared root store.
# shift_batch__attach_child_stores {{{
shift_batch__attach_child_stores <- function(
    child,
    store_root = NULL,
    from_subset_store = FALSE
) {
    if (!is.null(store_root)) {
        child@meta$reanalysis_store <- store_root
        if (isTRUE(from_subset_store)) {
            child@meta$subset_store <- store_root
        }
    }
    child
}
# }}}

# Build a lightweight child ShiftRun handle from receipt state and optional live
# JSON sidecars so remote pollers never open the shared DuckDB while a batch
# coordinator is executing children.
# shift_batch__receipt_child_run {{{
shift_batch__receipt_child_run <- function(
    child,
    store_root = NULL,
    from_subset_store = FALSE
) {
    live <- shift_run_store__live_run_get(child$run_id, child$store_path)
    if (is.null(live)) {
        live <- shift_run_store__build_run_handle(
            child$store_path,
            child$run_id,
            data.table::data.table(
                run_id = child$run_id,
                status = state__chr1(child$status, default = "running")
            ),
            cases = data.table::data.table(),
            events = data.table::data.table(),
            jobs = data.table::data.table(),
            steps = data.table::data.table(),
            extra_meta = list(live = TRUE)
        )
    }
    live@meta$shared_inputs <- child$shared_inputs
    shift_batch__attach_child_stores(live, store_root, from_subset_store)
}
# }}}

# Return TRUE when a batch job is active in another OS process so observers
# read receipt/live sidecars rather than contending on the shared DuckDB lock.
# shift_batch__remote_job_active {{{
shift_batch__remote_job_active <- function(batch_root) {
    job <- shift_batch__active_job(batch_root)
    !is.null(job) &&
        (is.na(suppressWarnings(as.integer(job$pid))) ||
            !identical(as.integer(job$pid), Sys.getpid()))
}
# }}}

# Scientific and weather artifacts remain authoritative in the unified root store;
# this sidecar only avoids repeating remote discovery to coordinate children.
# shift_batch__receipt_path {{{
shift_batch__receipt_path <- function(batch_root) {
    file.path(batch_root, "batch-receipt.json")
}
# }}}

# Read only receipts created for the requested stable batch identity. A stale,
# interrupted, or malformed sidecar is a cache miss rather than a workflow
# failure because child stores still contain the durable run records.
# shift_batch__receipt_read {{{
shift_batch__receipt_read <- function(batch_root, batch_id) {
    path <- shift_batch__receipt_path(batch_root)
    # Publication may replace an existing file on Windows. Share the short
    # receipt lock with writers so a reader cannot observe the removal gap.
    raw <- shift_batch__locked_read(
        batch_root,
        path,
        function(file) {
            tryCatch(
                jsonlite::read_json(file, simplifyVector = FALSE),
                error = identity
            )
        }
    )
    if (inherits(raw, "error") || !is.list(raw)) {
        return(NULL)
    }
    receipt <- tryCatch(
        shift_batch__receipt_from_json(raw),
        error = identity
    )
    required <- c(
        "version",
        "batch_id",
        "discovery",
        "manifest",
        "children",
        "output_dir",
        "status",
        "climate",
        "periods"
    )
    if (
        inherits(receipt, "error") ||
            !is.list(receipt) ||
            !all(required %in% names(receipt)) ||
            !identical(
                suppressWarnings(as.integer(receipt$version)),
                STATE_BATCH_RECEIPT_VERSION
            ) ||
            !identical(receipt$batch_id, batch_id) ||
            !is.list(receipt$discovery) ||
            !all(
                c("identities", "candidates", "selection") %in%
                    names(receipt$discovery)
            )
    ) {
        return(NULL)
    }
    receipt
}
# }}}

# Publish the batch sidecar after planning and after every resume. Temporary
# files are removed on interruption without touching child stores or any
# user-selected output directory.
# shift_batch__receipt_write {{{
shift_batch__receipt_write <- function(x) {
    path <- shift_batch__receipt_path(x@store_path)
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    children <- lapply(names(x@meta$children), function(child_key) {
        child <- x@meta$children[[child_key]]
        list(
            child_key = child_key,
            store_path = child@store_path,
            run_id = if (S7::S7_inherits(child, ShiftRun)) {
                state__chr1(child@ids$run_id)
            } else {
                NA_character_
            },
            plan = if (S7::S7_inherits(child, ShiftPlan)) {
                shift_persist__plan_spec(child)
            } else {
                NULL
            },
            status = shift_status(child, refresh = FALSE),
            shared_inputs = child@meta$shared_inputs
        )
    })
    receipt <- list(
        version = STATE_BATCH_RECEIPT_VERSION,
        batch_id = x@ids$batch_id,
        discovery = x@meta$discovery,
        shared_plan = x@meta$shared_plan,
        shared_failure = x@meta[["shared_failure"]],
        shared_failure_history = x@meta$shared_failure_history,
        manifest = data.table::copy(x@meta$manifest),
        children = children,
        output_dir = x@meta$output_dir,
        status = shift_batch__status(x, refresh = FALSE),
        climate = shift_persist__climate_spec_value(x@meta$climate),
        periods = data.table::copy(x@meta$periods),
        aggregate_spec = x@meta$aggregate_spec,
        write_lock = isTRUE(x@meta$write_lock),
        aggregated = if (is.data.frame(x@meta$aggregated)) {
            data.table::copy(x@meta$aggregated)
        } else {
            NULL
        },
        updated_at = Sys.time()
    )
    temporary <- tempfile(
        pattern = paste0(basename(path), "-"),
        tmpdir = dirname(path)
    )
    on.exit(if (file.exists(temporary)) unlink(temporary), add = TRUE)
    state__json_write_typed(shift_batch__receipt_to_json(receipt), temporary)
    # Serialize before taking the lock; hold it only across publication, not
    # child execution or store access, to keep polling independent of workers.
    state__with_lock(path, {
        if (file.exists(path)) {
            unlink(path)
        }
        if (!file.rename(temporary, path)) {
            cli::cli_abort(
                "Could not publish the future-weather batch receipt."
            )
        }
    })
    invisible(path)
}
# }}}

#' Read a persisted future-weather batch
#'
#' @description
#' Reopen a batch and its independent child plans or runs without querying
#' climate catalogs. Dry-run batches retain their child plans; executed batches
#' retain their durable child run identifiers.
#' @param batch_id Batch identifier recorded in [shift_history()].
#' @param store Root store used for [shift_epw_future()], or the batch directory.
#' @return A `ShiftBatch` accepted by the ordinary `shift_*()` inspectors,
#'   [shift_run()], [shift_resume()], [shift_cancel()], and [shift_watch()].
#' @keywords internal
#' @noRd
# shift_batch_get {{{
shift_batch_get <- function(batch_id, store = NULL) {
    checkmate::assert_string(
        batch_id,
        min.chars = 1L,
        pattern = "^[A-Za-z0-9_-]+$"
    )
    root <- shift_batch__store_root(store)
    batch_root <- if (identical(basename(root), batch_id)) {
        root
    } else {
        file.path(root, "batches", batch_id)
    }
    receipt <- shift_batch__receipt_read(batch_root, batch_id)
    if (is.null(receipt)) {
        cli::cli_abort(
            "No readable batch receipt for {.val {batch_id}} in {.path {root}}."
        )
    }
    store_root <- shift_batch__root_from_batch_dir(batch_root)
    from_subset_store <- isTRUE(receipt$discovery$from_subset_store)
    remote_active <- shift_batch__remote_job_active(batch_root)
    children <- lapply(receipt$children, function(child) {
        if (!is.na(state__chr1(child$run_id))) {
            if (isTRUE(remote_active)) {
                return(shift_batch__receipt_child_run(
                    child,
                    store_root = store_root,
                    from_subset_store = from_subset_store
                ))
            }
            run <- shift_run_get(child$run_id, store = child$store_path)
            run@meta$shared_inputs <- child$shared_inputs
            return(shift_batch__attach_child_stores(
                run,
                store_root,
                from_subset_store
            ))
        }
        if (!is.null(child$plan)) {
            plan <- shift_persist__plan_from_spec(
                child$plan,
                store = child$store_path
            )
            return(shift_batch__attach_child_stores(
                plan,
                store_root,
                from_subset_store
            ))
        }
        cli::cli_abort(
            "The batch receipt contains a child without a plan or run ID."
        )
    })
    store_root <- shift_batch__root_from_batch_dir(batch_root)
    from_subset_store <- isTRUE(receipt$discovery$from_subset_store)
    children <- lapply(children, function(child) {
        shift_batch__attach_child_stores(child, store_root, from_subset_store)
    })
    names(children) <- vapply(
        receipt$children,
        `[[`,
        character(1L),
        "child_key"
    )
    if (!length(children)) {
        cli::cli_abort("The batch receipt contains no children.")
    }
    manifest <- data.table::as.data.table(data.table::copy(receipt$manifest))
    batch <- shift_batch__new(
        batch_id = batch_id,
        batch_root = batch_root,
        children = children,
        manifest = manifest,
        periods = data.table::copy(receipt$periods),
        climate = shift_persist__climate_from_spec(receipt$climate),
        discovery = receipt$discovery,
        shared_plan = receipt$shared_plan,
        shared_failure = receipt[["shared_failure"]],
        shared_failure_history = receipt$shared_failure_history,
        output_dir = receipt$output_dir,
        dry_run = all(vapply(
            children,
            function(child) {
                S7::S7_inherits(child, ShiftPlan)
            },
            logical(1L)
        ))
    )
    if (is.data.frame(receipt$aggregated)) {
        batch@meta$aggregated <- data.table::as.data.table(
            data.table::copy(receipt$aggregated)
        )
    }
    if (!is.null(receipt$aggregate_spec)) {
        batch@meta$aggregate_spec <- receipt$aggregate_spec
    }
    batch@meta$write_lock <- isTRUE(receipt$write_lock)
    batch
}
# }}}

# Restore one child without querying ESGF. Completed children must still own
# all required artifacts; otherwise ordinary planning repairs the missing
# output instead of trusting a stale terminal status.
# shift_batch__restore_child {{{
shift_batch__restore_child <- function(reference) {
    run_id <- state__chr1(reference$run_id)
    store_path <- state__chr1(reference$store_path)
    if (
        is.na(run_id) ||
            !nzchar(run_id) ||
            is.na(store_path) ||
            !nzchar(store_path)
    ) {
        return(NULL)
    }

    child_store <- NULL
    # A completed receipt is only a hint that makes one authoritative store
    # connection safe to attempt. The run status is still read from DuckDB and
    # the same connection verifies every required persisted and exported file.
    if (identical(state__chr1(reference$status), "completed")) {
        opened <- tryCatch(
            shift_inspect__store(store_path, create = FALSE),
            error = identity
        )
        if (!inherits(opened, "error")) {
            child_store <- opened
            on.exit(try(child_store$close(), silent = TRUE), add = TRUE)
        }
    }

    # Non-terminal receipts and stores locked by a background worker retain the
    # existing path-based lookup, including its live-snapshot coordination.
    run <- tryCatch(
        shift_run_get(
            run_id,
            store = if (is.null(child_store)) store_path else child_store
        ),
        error = function(error) NULL
    )
    if (is.null(run)) {
        return(NULL)
    }
    if (identical(shift_status(run, refresh = FALSE), "completed")) {
        if (is.null(child_store)) {
            child_store <- shift_inspect__store(run)
            on.exit(try(child_store$close(), silent = TRUE), add = TRUE)
        }
        if (!shift_run__run_artifacts_complete(child_store, run_id)) {
            return(NULL)
        }
    }
    run@meta$shared_inputs <- reference$shared_inputs
    run
}
# }}}

# Restore every child independently so one invalid receipt entry turns the
# complete batch into a cache miss without weakening other child checks.
# shift_batch__restore {{{
shift_batch__restore <- function(
    receipt,
    batch_root,
    climate,
    periods,
    output_dir
) {
    if (
        !identical(
            normalizePath(receipt$output_dir, winslash = "/", mustWork = FALSE),
            output_dir
        ) ||
            !length(receipt$children)
    ) {
        return(NULL)
    }
    children <- lapply(receipt$children, shift_batch__restore_child)
    if (any(vapply(children, is.null, logical(1L)))) {
        return(NULL)
    }
    store_root <- shift_batch__root_from_batch_dir(batch_root)
    from_subset_store <- isTRUE(receipt$discovery$from_subset_store)
    children <- lapply(children, function(child) {
        shift_batch__attach_child_stores(child, store_root, from_subset_store)
    })
    names(children) <- vapply(
        receipt$children,
        `[[`,
        character(1L),
        "child_key"
    )
    manifest <- data.table::as.data.table(data.table::copy(receipt$manifest))
    batch <- shift_batch__new(
        batch_id = receipt$batch_id,
        batch_root = batch_root,
        children = children,
        manifest = manifest,
        periods = periods,
        climate = climate,
        discovery = receipt$discovery,
        shared_plan = receipt$shared_plan,
        shared_failure = receipt[["shared_failure"]],
        shared_failure_history = receipt$shared_failure_history,
        selected_models = data.table::as.data.table(
            data.table::copy(receipt$discovery$identities)
        ),
        output_dir = output_dir,
        dry_run = FALSE
    )
    if (is.data.frame(receipt$aggregated)) {
        batch@meta$aggregated <- data.table::as.data.table(
            data.table::copy(receipt$aggregated)
        )
    }
    if (!is.null(receipt$aggregate_spec)) {
        batch@meta$aggregate_spec <- receipt$aggregate_spec
    }
    batch@meta$write_lock <- isTRUE(receipt$write_lock)
    batch
}
# }}}

# Extract the model-future role and fail early when a registered recipe cannot
# describe the source variables needed for model discovery.
# shift_batch__future_requirement {{{
shift_batch__future_requirement <- function(transform) {
    requirement <- transform@required_inputs[["model_future"]]
    if (is.null(requirement)) {
        requirement <- transform@optional_inputs[["model_future"]]
    }
    if (is.null(requirement) || !length(requirement@variable_sets)) {
        cli::cli_abort(
            "Weather method {.val {transform@method}} has no model-future variable contract."
        )
    }
    requirement
}
# }}}

# Subset a named table override to one variable alternative while retaining a
# scalar table pin unchanged.
# shift_batch__table_spec {{{
shift_batch__table_spec <- function(table, variables) {
    if (is.null(table) || is.null(names(table))) {
        return(table)
    }
    table[intersect(names(table), variables)]
}
# }}}

# Translate neutral coverage progress updates into discovery UI context events
# so shift-resolve.R stays decoupled from shift-ui-render.R.
# shift_batch__coverage_progress {{{
shift_batch__coverage_progress <- function(scope, periods) {
    shift_batch_ui__discovery_update(
        list(
            scope = scope,
            scope_periods = shift_ui_view__ui_periods(periods)
        ),
        reset = TRUE
    )
}
# }}}

# Build a call-scoped reader of method/alternative candidates. Each native
# node is collected, normalized and matched once; custom adapters retain their
# existing variable-query interface.
# shift_batch__candidate_reader {{{
shift_batch__candidate_reader <- function(
    climate,
    transforms,
    references,
    store,
    ui,
    catalog_reader = NULL
) {
    member <- shift_stage__coalesce(climate@member, "r1i1p1f1")
    if (
        is.null(climate@model) && !identical(as.character(member), "r1i1p1f1")
    ) {
        cli::cli_abort("Automatic model discovery requires member `r1i1p1f1`.")
    }
    historical <- vapply(
        references,
        function(value) {
            S7::S7_inherits(value$reference, ShiftReferenceSpec) &&
                identical(value$reference@mode, "historical")
        },
        logical(1L)
    )
    names(historical) <- names(transforms)
    role <- transform_key <- experiment_id <- variable_id <- frequency <-
        frequency_rank <- allowed <- wanted_table <- table_id <- complete <- NULL
    requirements <- eligibility__requirements(
        transforms,
        climate@scenarios,
        historical
    )
    if (!is.null(climate@frequency)) {
        # Apply an explicit execution frequency once to the compiled contract.
        frequencies <- shift_spec__cmip6_variable_frequencies(
            unique(requirements$pairs$variable_id),
            climate@frequency
        )
        data.table::set(
            requirements$pairs,
            j = "allowed",
            value = unname(as.list(frequencies[requirements$pairs$variable_id]))
        )
        requirements$lookup <- unique(requirements$lookup[,
            c("transform_key", "path_id", "variable_id", "experiment_id"),
            with = FALSE
        ])
        data.table::set(
            requirements$lookup,
            j = "frequency",
            value = unname(frequencies[requirements$lookup$variable_id])
        )
        data.table::set(
            requirements$lookup,
            j = "frequency_rank",
            value = rep(1L, nrow(requirements$lookup))
        )
    }
    # All nodes receive the same selection; only the endpoint changes on failover.
    variables <- sort(unique(requirements$pairs$variable_id))
    frequencies <- sort(unique(requirements$lookup$frequency))
    experiments <- sort(unique(requirements$pairs$experiment_id))
    source <- sort(climate@model)
    member <- sort(member)
    filters <- availability__filters(
        climate@filters,
        list(
            activity_id = unique(c(
                climate@activity,
                if ("historical" %in% experiments) "CMIP"
            )),
            grid_label = climate@grid,
            data_node = climate@data_node
        )
    )
    if (!is.null(shift_run__scope_get("cmip6_pin"))) {
        filters[c("latest", "replica", "data_node")] <- NULL
        filters$distrib <- TRUE
    }
    cache <- list()
    function(transform_key, alternative, index_node) {
        if (is.null(cache[[index_node]])) {
            cache[[index_node]] <<- tryCatch(
                {
                    request <- shift_request(
                        provider = "esgf",
                        project = "CMIP6",
                        model = source,
                        scenarios = experiments,
                        member = member,
                        variables = variables,
                        frequency = frequencies,
                        filters = filters,
                        options = list(index_node = index_node)
                    )
                    catalog <- eligibility__catalog(
                        eligibility__read_datasets(
                            request,
                            store = store,
                            ui = ui,
                            catalog_reader = catalog_reader
                        )
                    )
                    catalog <- catalog[variant_label %in% member]
                    if (!is.null(climate@model)) {
                        catalog <- catalog[source_id %in% climate@model]
                    }
                    if (!is.null(climate@grid)) {
                        catalog <- catalog[grid_label == climate@grid]
                    }
                    if (!is.null(climate@table) && nrow(catalog)) {
                        partitions <- unique(requirements$lookup[, .(
                            variable_id,
                            frequency
                        )])
                        partitions[,
                            wanted_table := unname(shift_spec__cmip6_variable_tables(
                                variable_id,
                                .BY$frequency,
                                shift_batch__table_spec(
                                    climate@table,
                                    variable_id
                                )
                            )),
                            by = "frequency"
                        ]
                        catalog <- collapse::join(
                            catalog,
                            partitions,
                            on = c("variable_id", "frequency"),
                            how = "inner",
                            multiple = TRUE,
                            verbose = 0L,
                            overid = 2L
                        )
                        catalog <- catalog[table_id == wanted_table]
                        data.table::set(
                            catalog,
                            j = "wanted_table",
                            value = NULL
                        )
                    }
                    details <- eligibility__match(catalog, requirements)
                    group <- c(
                        "source_id",
                        "variant_label",
                        "grid_label",
                        "transform_key",
                        "path_id"
                    )
                    status <- details[,
                        list(complete = all(complete)),
                        by = group
                    ]
                    # Retain every metadata-complete alternative so File coverage
                    # can reject one combination without hiding another valid one.
                    future <- details[
                        role == "model_future" &
                            experiment_id == climate@scenarios[[1L]],
                        c(group, "alternative", "frequency_spec", "table"),
                        with = FALSE
                    ]
                    collapse::join(
                        status,
                        future,
                        on = group,
                        how = "left",
                        multiple = TRUE,
                        verbose = 0L,
                        overid = 2L
                    )
                },
                error = identity
            )
        }
        result <- cache[[index_node]]
        if (inherits(result, "error")) {
            stop(result)
        }
        key <- transform_key
        choice <- alternative
        result[transform_key == key & alternative == choice]
    }
}
# }}}

# Query one variable alternative with index-node failover and return complete
# model/member/grid identities whose files cover the requested periods.
# shift_batch__available_alternative {{{
shift_batch__available_alternative <- function(
    climate,
    transform,
    variables,
    periods,
    reference,
    store,
    ui,
    read_candidates,
    coverage_cache = NULL,
    record = NULL,
    progress = NULL,
    catalog_reader = NULL
) {
    frequency <- shift_spec__transform_cmip6_frequencies(
        transform,
        variables,
        climate@frequency
    )
    coverage <- shift_resolve__cmip6_period_coverage
    errors <- character()
    last_pin_error <- NULL
    for (node in climate@index_nodes) {
        if (identical(ui@batch_context$kind, "discovery")) {
            shift_batch_ui__discovery_update(
                list(
                    node = node,
                    node_index = match(node, climate@index_nodes),
                    node_total = length(climate@index_nodes),
                    scope = "Candidate catalog",
                    scope_periods = NULL
                ),
                reset = TRUE
            )
        }
        current <- tryCatch(
            read_candidates(node),
            error = function(error) error
        )
        if (inherits(current, "error")) {
            errors <- c(errors, conditionMessage(current))
            shift_batch_ui__discovery_notice(
                paste(
                    shift_ui_view__node_label(node),
                    "candidate query failed:",
                    conditionMessage(current)
                ),
                "fallback"
            )
            next
        }
        current <- data.table::as.data.table(current)
        current <- current[complete %in% TRUE]
        if (nrow(current)) {
            current <- tryCatch(
                {
                    # Most methods use one frequency mapping. Explicit contracts
                    # may select different mappings for different candidates.
                    # Nested lists preserve names in singleton-map matching.
                    groups <- if ("frequency_spec" %in% names(current)) {
                        mappings <- lapply(current$frequency_spec, as.list)
                        distinct <- unique(mappings)
                        keys <- vapply(
                            distinct,
                            shift_persist__spec_json,
                            character(1L)
                        )
                        split(
                            seq_len(nrow(current)),
                            keys[match(mappings, distinct)]
                        )
                    } else {
                        list(seq_len(nrow(current)))
                    }
                    data.table::rbindlist(
                        lapply(groups, function(rows) {
                            candidates <- current[rows]
                            selected_frequency <- if (
                                "frequency_spec" %in% names(candidates)
                            ) {
                                candidates$frequency_spec[[1L]]
                            } else {
                                frequency
                            }
                            args <- list(
                                candidates = candidates,
                                climate = climate,
                                transform = transform,
                                variables = variables,
                                frequency = selected_frequency,
                                periods = periods,
                                reference = reference,
                                node = node,
                                store = store,
                                ui = ui
                            )
                            if (!is.null(coverage_cache)) {
                                args$cache <- coverage_cache
                            }
                            if (!is.null(record)) {
                                args$record <- record
                            }
                            if (!is.null(progress)) {
                                args$progress <- progress
                            }
                            if (!is.null(catalog_reader)) {
                                args$catalog_reader <- catalog_reader
                            }
                            do.call(coverage, args)
                        }),
                        use.names = TRUE,
                        fill = TRUE
                    )
                },
                error = function(error) error
            )
            if (inherits(current, "error")) {
                if (
                    inherits(
                        current,
                        "epwshiftr_replay_pinned_file_unavailable"
                    )
                ) {
                    last_pin_error <- current
                }
                errors <- c(errors, conditionMessage(current))
                shift_batch_ui__discovery_notice(
                    paste(
                        shift_ui_view__node_label(node),
                        "coverage query failed:",
                        conditionMessage(current)
                    ),
                    "fallback"
                )
                next
            }
            current <- data.table::as.data.table(current)
        }
        if (nrow(current)) {
            data.table::set(
                current,
                j = "identity",
                value = paste(
                    current$source_id,
                    current$variant_label,
                    current$grid_label,
                    sep = "\r"
                )
            )
            return(current[])
        }
        shift_batch_ui__discovery_notice(
            paste(
                shift_ui_view__node_label(node),
                "has no model with complete requested coverage"
            ),
            "rejected"
        )
    }
    if (!is.null(last_pin_error)) {
        stop(last_pin_error)
    }
    if (length(errors) == length(climate@index_nodes)) {
        cli::cli_abort(c(
            "CMIP6 availability discovery failed at every configured index node.",
            "x" = unique(errors)
        ))
    }
    data.table::data.table()
}
# }}}

# Resolve alternatives against one shared catalog, checking actual File-year
# coverage before selecting common or method-specific model pools.
# shift_batch__discover_candidates {{{
shift_batch__discover_candidates <- function(
    climate,
    transforms,
    periods,
    references,
    store,
    ui,
    catalog_reader = NULL,
    progress = NULL
) {
    if (is.null(references)) {
        references <- stats::setNames(
            rep(list(list(reference = NULL)), length(transforms)),
            names(transforms)
        )
    }
    read_candidates <- if (is.null(catalog_reader)) {
        shift_batch__candidate_reader(
            climate,
            transforms,
            references,
            store,
            ui
        )
    } else {
        shift_batch__candidate_reader(
            climate,
            transforms,
            references,
            store,
            ui,
            catalog_reader = catalog_reader
        )
    }
    coverage_progress <- if (is.null(progress)) {
        shift_batch__coverage_progress
    } else {
        progress
    }
    # Reuse exact File requests and their coverage reductions across methods.
    # The cache exists only for this discovery call, never across stores/runs.
    coverage_cache <- new.env(parent = emptyenv())
    rejected_coverage <- list()
    by_transform <- lapply(names(transforms), function(transform_key) {
        transform <- transforms[[transform_key]]
        method_ui <- ui
        method_ui@batch_context <- list(
            kind = "discovery",
            current = match(transform_key, names(transforms)),
            total = length(transforms),
            message = transform@label
        )
        reference <- references[[transform_key]]$reference
        requirement <- shift_batch__future_requirement(transform)
        alternatives <- lapply(
            seq_along(requirement@variable_sets),
            function(index) {
                variables <- as.character(requirement@variable_sets[[index]])
                shift_batch_ui__discovery_update(
                    list(
                        current = match(transform_key, names(transforms)),
                        total = length(transforms),
                        method = transform@method,
                        method_label = transform@label,
                        alternative = index,
                        alternatives = length(requirement@variable_sets),
                        variables = variables,
                        scope = "Candidate catalog",
                        scope_periods = NULL
                    ),
                    reset = TRUE
                )
                result <- shift_batch__available_alternative(
                    climate,
                    transform,
                    variables,
                    periods = periods,
                    reference = reference,
                    store = store,
                    ui = method_ui,
                    read_candidates = function(node) {
                        read_candidates(transform_key, index, node)
                    },
                    coverage_cache = coverage_cache,
                    record = function(diagnostic) {
                        # Keep the first concrete File rejection in discovery
                        # order while allowing the other alternatives to run.
                        if (
                            length(diagnostic$missing) &&
                                is.null(rejected_coverage[[transform_key]])
                        ) {
                            rejected_coverage[[transform_key]] <<- diagnostic
                        }
                    },
                    progress = coverage_progress,
                    catalog_reader = catalog_reader
                )
                if (nrow(result)) {
                    data.table::set(
                        result,
                        j = "alternative",
                        value = rep(index, nrow(result))
                    )
                    data.table::set(
                        result,
                        j = "selected_variables",
                        value = rep(list(variables), nrow(result))
                    )
                }
                shift_batch_ui__discovery_notice(
                    sprintf(
                        "%s / combination %d: %d GCM(s) with complete coverage",
                        transform@label,
                        index,
                        length(unique(result$source_id))
                    ),
                    if (nrow(result)) "completed" else "rejected"
                )
                result
            }
        )
        candidates <- data.table::rbindlist(
            alternatives,
            use.names = TRUE,
            fill = TRUE
        )
        if (!nrow(candidates)) {
            return(candidates)
        }
        if (!"source_file_count" %in% names(candidates)) {
            data.table::set(
                candidates,
                j = "source_file_count",
                value = rep(NA_real_, nrow(candidates))
            )
        } else {
            data.table::set(
                candidates,
                j = "source_file_count",
                value = as.numeric(candidates[["source_file_count"]])
            )
        }
        data.table::setorderv(
            candidates,
            c("alternative", "source_id", "variant_label", "grid_label")
        )
        candidates[!duplicated(identity)]
    })
    names(by_transform) <- names(transforms)
    empty <- names(by_transform)[!vapply(by_transform, nrow, integer(1L))]
    if (length(empty)) {
        evidence <- rejected_coverage[intersect(
            empty,
            names(rejected_coverage)
        )]
        missing <- unique(unlist(
            lapply(evidence, `[[`, "missing"),
            use.names = FALSE
        ))
        cli::cli_abort(
            c(
                "No complete CMIP6 identity satisfies weather method(s) {.val {empty}}.",
                if (length(missing)) c("x" = utils::head(missing, 3L))
            ),
            coverage = evidence
        )
    }
    common <- Reduce(intersect, lapply(by_transform, `[[`, "identity"))
    if (climate@common) {
        if (!length(common)) {
            cli::cli_abort(c(
                "No common CMIP6 model/member/grid identity satisfies every selected weather method.",
                "i" = "Inspect method requirements or explicitly choose `common = FALSE`."
            ))
        }
        identities <- data.table::copy(by_transform[[1L]][identity %in% common])
        costs <- data.table::rbindlist(
            by_transform,
            use.names = TRUE,
            fill = TRUE
        )[
            identity %in% common,
            {
                counts <- .SD[["source_file_count"]]
                list(
                    source_file_count = if (all(is.finite(counts))) {
                        sum(counts)
                    } else {
                        Inf
                    }
                )
            },
            by = "identity",
            .SDcols = "source_file_count"
        ]
        data.table::set(
            identities,
            j = "source_file_count",
            value = costs$source_file_count[match(
                identities$identity,
                costs$identity
            )]
        )
        selected <- shift_batch__select_models(
            identities,
            climate,
            "the common pool"
        )
        pools <- rep(list(selected), length(transforms))
        shift_batch_ui__discovery_update(
            list(common_models = nrow(selected)),
            reset = TRUE
        )
    } else {
        pools <- lapply(names(by_transform), function(key) {
            shift_batch__select_models(
                data.table::copy(by_transform[[key]]),
                climate,
                key
            )
        })
    }
    names(pools) <- names(transforms)
    # One explicit row per child avoids filling unavailable method/model cells.
    selection <- data.table::rbindlist(
        lapply(pools, function(rows) {
            rows[, .(identity, source_id, variant_label, grid_label)]
        }),
        idcol = "transform_key"
    )
    identities <- unique(
        data.table::rbindlist(pools, use.names = TRUE, fill = TRUE),
        by = "identity"
    )
    missing <- setdiff(climate@model, identities$source_id)
    if (length(missing)) {
        cli::cli_abort(
            "Explicit CMIP6 model(s) lack complete coverage for any method: {.val {missing}}."
        )
    }
    list(
        identities = identities[],
        candidates = by_transform,
        selection = selection[],
        query_ids = as.character(
            coverage_cache[[".__query_ids"]] %||% character(0)
        )
    )
}
# }}}

# Run multi-method CMIP6 model discovery under a single live ShiftReporter.
# shift_batch__discover_models {{{
shift_batch__discover_models <- function(
    climate,
    transforms,
    periods,
    references,
    store,
    ui,
    site = NULL
) {
    target <- if (length(climate@model)) {
        length(climate@model)
    } else {
        climate@n_models
    }
    ui@batch_context <- list(
        kind = "discovery",
        total = length(transforms),
        target_models = target,
        common = climate@common,
        site = site,
        scenarios = climate@scenarios,
        periods = shift_ui_view__ui_periods(periods)
    )
    shift_reporter__with_operation(
        ui = ui,
        task = "discovery",
        label = "Discover CMIP6 models",
        context = list(
            items = c(
                site,
                if (is.null(target)) {
                    "all compatible GCMs"
                } else {
                    paste(target, "GCMs requested")
                },
                paste(climate@scenarios, collapse = " + "),
                shift_ui_view__ui_periods(periods)
            )
        ),
        interrupt_message = "Model discovery interrupted.",
        code = function(reporter) {
            res <- shift_run__with_reporter(
                reporter,
                shift_batch__discover_candidates(
                    climate,
                    transforms,
                    periods,
                    references,
                    store,
                    ui
                )
            )
            reporter$discovery_updated(list(
                selected_models = res$identities$source_id
            ))
            reporter$operation_completed(
                if (climate@common) {
                    sprintf(
                        "%d GCM(s) selected with complete coverage across all %d method(s)",
                        nrow(res$identities),
                        length(transforms)
                    )
                } else {
                    sprintf(
                        "%d method/model selections with complete coverage in separate pools",
                        nrow(res$selection)
                    )
                }
            )
            res
        }
    )
}
# }}}

# Apply the existing deterministic file-cost ranking within one candidate pool.
# Named models are an allowlist for per-method pools, and mandatory in common mode.
# shift_batch__select_models {{{
shift_batch__select_models <- function(identities, climate, label) {
    data.table::set(
        identities,
        i = which(!is.finite(identities$source_file_count)),
        j = "source_file_count",
        value = Inf
    )
    # Rank complete identities before retaining one representative per model.
    # Otherwise lexical grid order can discard the least fragmented source.
    data.table::setorderv(
        identities,
        c("source_file_count", "source_id", "variant_label", "grid_label")
    )
    identities <- identities[!duplicated(source_id)]
    if (is.null(climate@n_models)) {
        data.table::setorderv(
            identities,
            c("source_id", "variant_label", "grid_label")
        )
    }
    if (is.null(climate@model)) {
        # A NULL internal count is the explicit public `model = NULL` request
        # for every compatible identity; a numeric count keeps batch expansion
        # bounded and fails instead of silently returning fewer models.
        if (!is.null(climate@n_models)) {
            if (nrow(identities) < climate@n_models) {
                cli::cli_abort(
                    "Only {nrow(identities)} complete CMIP6 model(s) for {label} are available; {climate@n_models} were requested."
                )
            }
            identities <- utils::head(identities, climate@n_models)
        }
    } else {
        missing <- setdiff(climate@model, identities$source_id)
        if (length(missing) && climate@common) {
            cli::cli_abort(
                "Explicit CMIP6 model(s) lack a common complete identity: {.val {missing}}."
            )
        }
        identities <- identities[match(
            intersect(climate@model, identities$source_id),
            source_id
        )]
    }
    if (!nrow(identities)) {
        cli::cli_abort(
            "CMIP6 discovery did not select a complete model for {label}."
        )
    }
    identities[]
}
# }}}

# Resolve the filesystem root without retaining an open EsgStore connection in
# a batch object whose children may run in separate background processes.
# shift_batch__store_root {{{
shift_batch__store_root <- function(store) {
    path <- if (inherits(store, "EsgStore")) {
        store$path
    } else {
        shift_stage__coalesce(store, esg_store_dir(init = FALSE))
    }
    path <- path.expand(path)
    # Resolve an existing parent before the new store is created so macOS
    # aliases such as /var and /private/var cannot change persisted identities
    # between the first and second invocation.
    parent <- normalizePath(
        dirname(path),
        winslash = "/",
        mustWork = FALSE
    )
    file.path(parent, basename(path))
}
# }}}

# Construct one method/model-specific climate spec pinned to the identity
# selected for that method. Table mappings remain method-specific.
# shift_batch__child_climate {{{
shift_batch__child_climate <- function(
    climate,
    transform,
    identity,
    candidate
) {
    frequency <- climate@frequency
    selected <- candidate$frequency_spec[[1L]]
    if (is.null(frequency) && !is.null(selected)) {
        # Preserve default task identities. Only an alternative source frequency
        # needs an explicit mapping, including the recipe's optional variables.
        variables <- morpher__input_variables(transform__recipe(transform))
        defaults <- shift_spec__transform_cmip6_frequencies(
            transform,
            variables
        )
        if (!identical(unname(defaults[names(selected)]), unname(selected))) {
            defaults[names(selected)] <- selected
            frequency <- defaults
        }
    }
    shift_cmip6(
        model = identity$source_id[[1L]],
        scenarios = climate@scenarios,
        member = identity$variant_label[[1L]],
        grid = identity$grid_label[[1L]],
        frequency = frequency,
        table = candidate$table[[1L]],
        activity = climate@activity,
        index_nodes = climate@index_nodes,
        data_node = climate@data_node,
        filters = climate@filters
    )
}
# }}}

# Route references only to methods that declare the corresponding semantic
# role, creating a conventional historical model period when one is required.
# shift_batch__references {{{
shift_batch__references <- function(
    transform,
    reference,
    calibration
) {
    model_reference <- if (
        transform__accepts_input(
            transform,
            "model_historical"
        )
    ) {
        reference
    } else {
        NULL
    }
    if (
        is.null(model_reference) &&
            transform__requires_input(
                transform,
                "model_historical"
            )
    ) {
        years <- if (S7::S7_inherits(calibration, ShiftReanalysisSpec)) {
            calibration@years
        } else {
            1995:2014
        }
        model_reference <- shift_reference(years)
    }
    observed_reference <- if (
        transform__accepts_input(
            transform,
            "observed_reference"
        )
    ) {
        calibration
    } else {
        NULL
    }
    transform__validate_execution_inputs(
        transform,
        model_reference,
        observed_reference
    )
    # Extracted references are bound to a site/store. This high-level entry
    # accepts only declarations that each child can resolve for its own site.
    for (value in list(model_reference, observed_reference)) {
        if (
            S7::S7_inherits(value, ShiftClimate) ||
                (S7::S7_inherits(value, ShiftReferenceSpec) &&
                    identical(value@mode, "plan"))
        ) {
            cli::cli_abort(c(
                "Batches cannot share an extracted reference plan.",
                "i" = "Use historical/reanalysis references, or {.fn shift_reference} with `plan_id` and {.fn shift_morph} for a site-specific extracted reference."
            ))
        }
    }
    list(
        reference = model_reference,
        observed_reference = observed_reference
    )
}
# }}}

# Validate the site collection and hash each unique baseline once per call.
# Defaults belong to shift_site(); this layer owns ordering and durable identity.
# shift_batch__sites {{{
shift_batch__sites <- function(sites) {
    sites <- shift_spec__normalize_sites(sites, require_epw = TRUE)
    ids <- vapply(sites, function(site) site@id, character(1L))
    paths <- vapply(
        sites,
        function(site) {
            path <- if (shift_spec__is_epw_object(site@epw)) {
                epw_file_coerce(site@epw)$path()
            } else {
                site@epw
            }
            normalizePath(path.expand(path), winslash = "/", mustWork = TRUE)
        },
        character(1L)
    )
    unique_paths <- unique(paths)
    # This is bounded file I/O, not a per-model or per-method operation.
    checksums <- vapply(
        unique_paths,
        function(path) {
            location <- epw_file_location(readLines(path, n = 1L, warn = FALSE))
            checkmate::assert_number(
                location$time_zone,
                lower = -12,
                upper = 14,
                finite = TRUE,
                .var.name = paste0("EPW time zone for ", path)
            )
            checkmate::assert_number(
                location$elevation,
                finite = TRUE,
                .var.name = paste0("EPW elevation for ", path)
            )
            store_hash_file(path, "sha256")
        },
        character(1L)
    )
    result <- data.table::data.table(
        site_id = ids,
        epw = paths,
        checksum = unname(checksums[match(paths, unique_paths)]),
        site = unname(sites),
        component = paste0(
            shift_batch__path_component(ids),
            "-",
            substr(vapply(ids, state__hash, character(1L)), 1L, 12L)
        )
    )
    # Digest suffixes prevent collisions when site IDs are sanitized for paths.
    data.table::setorderv(result, "site_id")
    result
}
# }}}

# Create the high-level method-by-model matrix and keep all child plans/runs
# addressable without adding package-owned method comparison calculations.
# shift_batch__future_epw {{{
shift_batch__future_epw <- function(
    sites,
    climate,
    periods,
    transforms,
    dir,
    reference,
    calibration,
    control,
    ui,
    store,
    dry_run,
    background,
    catalog_reader = NULL,
    aggregate = NULL
) {
    call_started <- Sys.time()
    if (!S7::S7_inherits(climate, ShiftCmip6Spec)) {
        cli::cli_abort("`climate` must be created by {.fn shift_cmip6}.")
    }
    periods <- shift_spec__periods_from_input(periods)
    output_root <- shift_path__canonical_workflow_path(dir)
    store_root <- shift_batch__store_root(store)
    shift_path__validate_delivery_store_paths(output_root, store_root)
    references <- lapply(transforms, function(transform) {
        shift_spec__validate_transform_periods(transform, periods)
        if (!is.null(climate@frequency)) {
            shift_spec__validate_transform_frequency(
                transform,
                climate@frequency
            )
        }
        resolved_ref <- shift_batch__references(
            transform,
            reference,
            calibration
        )
        shift_spec__validate_transform_periods(
            transform,
            periods,
            reference = resolved_ref$reference
        )
        resolved_ref
    })
    if (!is.null(aggregate)) {
        p_counts <- data.table::as.data.table(periods)[,
            list(n = collapse::fnunique(as.integer(.SD[["year"]]))),
            by = "period",
            .SDcols = "year"
        ]
        p_labels <- trimws(as.character(p_counts[["period"]]))
        n_annual_periods <- sum(
            grepl("^[0-9]{4}$", p_labels) & p_counts[["n"]] == 1L
        )
        has_multi_year_output <- any(vapply(
            transforms,
            function(tr) {
                spec <- morpher__recipe_spec(transform__recipe(tr))
                !is.null(spec) && identical(spec@output_type, "multi_year")
            },
            logical(1L)
        ))
        if (n_annual_periods < 2L && !isTRUE(has_multi_year_output)) {
            cli::cli_abort(c(
                "`aggregate` requires at least 2 annual EPW outputs per site/scenario group.",
                "i" = "Either pass annual periods (for example `periods = 2041:2060`) or use a multi-year transform (such as `daily_transform(..., output = \"multi_year\")` or `hourly_transform(\"kernel_qdm\")`)."
            ))
        }
    }
    reference_intent <- lapply(references, function(value) {
        list(
            model_historical = shift_persist__reference_spec_value(
                value$reference,
                "model_historical"
            ),
            observed_reference = shift_persist__reference_spec_value(
                value$observed_reference,
                "observed_reference"
            )
        )
    })
    site_identity <- lapply(seq_len(nrow(sites)), function(index) {
        value <- shift_persist__site_ref(sites$site[[index]])
        value$epw <- sites$checksum[[index]]
        value
    })
    # Result-affecting controls and acceptance/delivery policies must not reuse
    # an older, differently configured batch. Runtime/UI switches stay outside.
    batch_id <- state__hash(
        "shift-batch-sites-v2",
        site_identity,
        shift_persist__climate_spec_value(climate),
        lapply(transforms, transform__spec_value),
        split(periods$year, periods$period),
        reference_intent,
        list(
            strict = control@strict,
            allow_partial = control@allow_partial,
            extraction_method = control@extraction_method,
            output_layout = control@output_layout,
            download = control@download,
            keep_internal_outputs = isTRUE(control@keep_internal_outputs)
        )
    )
    batch_root <- file.path(store_root, "batches", batch_id)
    reuse_persisted <- isTRUE(control@resume) &&
        !isTRUE(control@overwrite) &&
        !isTRUE(control@refresh)
    receipt <- if (isTRUE(reuse_persisted)) {
        shift_batch__receipt_read(batch_root, batch_id)
    } else {
        NULL
    }
    if (!is.null(receipt) && !isTRUE(dry_run)) {
        restored <- shift_batch__restore(
            receipt,
            batch_root = batch_root,
            climate = climate,
            periods = periods,
            output_dir = output_root
        )
        if (!is.null(restored)) {
            statuses <- shift_batch__child_statuses(restored@meta$children)
            if (all(statuses %in% SHIFT_BATCH_LIVE_STATUSES)) {
                restored@meta$execution <- data.table::data.table(
                    child_key = names(restored@meta$children),
                    action = "reused",
                    elapsed_seconds = NA_real_
                )
                restored@meta$call_elapsed_seconds <- as.numeric(difftime(
                    Sys.time(),
                    call_started,
                    units = "secs"
                ))
                if (
                    !is.null(aggregate) &&
                        !isTRUE(background) &&
                        identical(
                            shift_status(restored, refresh = FALSE),
                            "completed"
                        )
                ) {
                    restored@meta$aggregate_spec <- aggregate
                    restored@meta$aggregated <- shift_epw_aggregate(
                        restored,
                        method = aggregate,
                        dir = file.path(output_root, "aggregated"),
                        overwrite = isTRUE(control@refresh),
                        resume = !isTRUE(control@refresh),
                        ui = ui
                    )
                    shift_batch__receipt_write(restored)
                }
                if (isTRUE(control@write_lock)) {
                    restored@meta$write_lock <- TRUE
                }
                repro_future__maybe_auto_write_lock(
                    restored,
                    write_lock = isTRUE(control@write_lock),
                    dir = output_root,
                    background = background
                )
                shift_batch_ui__report(restored, ui)
                return(restored)
            }
            restored@meta$write_lock <- isTRUE(control@write_lock)
            return(shift_batch_execution__resume(
                restored,
                background = background,
                ui = ui
            ))
        }
    }
    subset_discovery <- if (
        is.null(receipt) &&
            is.null(catalog_reader) &&
            is.null(shift_run__scope_get("cmip6_pin"))
    ) {
        subset_adapter__batch_discovery(
            store_root = store_root,
            climate = climate,
            transforms = transforms,
            periods = periods,
            references = references,
            sites = sites
        )
    } else {
        NULL
    }
    discovery <- if (!is.null(receipt)) {
        receipt$discovery
    } else if (!is.null(subset_discovery)) {
        subset_discovery
    } else if (!is.null(catalog_reader)) {
        shift_batch__discover_candidates(
            climate,
            transforms,
            periods = periods,
            references = references,
            store = store_root,
            ui = ui,
            catalog_reader = catalog_reader
        )
    } else {
        shift_batch__discover_models(
            climate,
            transforms,
            periods = periods,
            references = references,
            store = store_root,
            ui = ui,
            site = paste(sites$site_id, collapse = ", ")
        )
    }
    selection <- data.table::copy(discovery$selection)
    data.table::set(
        selection,
        j = "model_index",
        value = match(selection$identity, discovery$identities$identity)
    )
    data.table::set(
        selection,
        j = "method_index",
        value = match(selection$transform_key, names(transforms))
    )
    data.table::setorderv(selection, c("model_index", "method_index"))
    identities <- discovery$identities[selection$model_index]
    selected_transforms <- transforms[selection$method_index]
    selected_references <- references[selection$method_index]
    # A request and climate specification depend on model/method, not site.
    # Construct their S7 objects once, then expand ordinary columns in one step.
    climates <- requests <- vector("list", nrow(selection))
    for (index in seq_len(nrow(selection))) {
        candidates <- discovery$candidates[[selection$transform_key[[index]]]]
        candidate <- candidates[match(
            selection$identity[[index]],
            candidates$identity
        )]
        climates[[index]] <- shift_batch__child_climate(
            climate,
            selected_transforms[[index]],
            identities[index],
            candidate
        )
        requests[[index]] <- shift_spec__request_from_cmip6(
            climates[[index]],
            periods,
            selected_transforms[[index]]
        )
    }
    manifest <- data.table::data.table(
        method = vapply(
            selected_transforms,
            function(x) x@method,
            character(1L)
        ),
        scale = vapply(selected_transforms, function(x) x@scale, character(1L)),
        reconstruction = vapply(
            selected_transforms,
            function(x) x@reconstruction,
            character(1L)
        ),
        model = identities$source_id,
        member = identities$variant_label,
        grid = identities$grid_label,
        calibration_used = vapply(
            selected_references,
            function(x) !is.null(x$observed_reference),
            logical(1L)
        )
    )
    spec_index <- rep(seq_len(nrow(selection)), times = nrow(sites))
    site_index <- rep(seq_len(nrow(sites)), each = nrow(selection))
    keys <- paste(selection$transform_key, identities$source_id, sep = "--")
    components <- file.path(
        sites$component[site_index],
        shift_batch__path_component(keys)[spec_index]
    )
    manifest <- manifest[spec_index]
    data.table::set(manifest, j = "site_id", value = sites$site_id[site_index])
    data.table::set(
        manifest,
        j = "child_key",
        value = paste(sites$component[site_index], keys[spec_index], sep = "--")
    )
    data.table::set(
        manifest,
        j = "store",
        value = rep(store_root, nrow(manifest))
    )
    data.table::set(
        manifest,
        j = "output_dir",
        value = file.path(output_root, components)
    )
    data.table::setcolorder(
        manifest,
        c(SHIFT_BATCH_IDENTITY_COLS, "calibration_used", "store", "output_dir")
    )
    children <- vector("list", nrow(manifest))
    child_control <- control
    child_control@write_lock <- FALSE
    # Each child owns a durable plan and output directory; only site-specific
    # planning remains in this loop. The baseline SHA is shared within the call.
    for (index in seq_len(nrow(manifest))) {
        si <- site_index[[index]]
        mi <- spec_index[[index]]
        output_dir <- manifest$output_dir[[index]]
        child_store <- manifest$store[[index]]
        child <- shift_spec__plan(
            requests[[mi]],
            sites$site[[si]],
            periods,
            store = child_store,
            transform = selected_transforms[[mi]],
            reference = selected_references[[mi]]$reference,
            observed_reference = selected_references[[mi]]$observed_reference,
            control = child_control,
            epw = list(
                dir = file.path(
                    "outputs/future-epw",
                    batch_id,
                    components[[index]]
                ),
                separate = identical(control@output_layout, "nested"),
                export_dir = output_dir
            )
        )
        child@meta$climate <- climates[[mi]]
        child@meta$reanalysis_store <- store_root
        if (isTRUE(discovery$from_subset_store)) {
            child@meta$subset_store <- store_root
        }
        child@meta$epw_identity <- list(
            path = if (shift_spec__is_epw_object(child@meta$site@epw)) {
                child@meta$site@epw$path()
            } else {
                sites$epw[[si]]
            },
            checksum = sites$checksum[[si]],
            checksum_type = "sha256"
        )
        children[[index]] <- child
    }
    names(children) <- manifest$child_key
    shared_plan <- if (isTRUE(discovery$from_subset_store)) {
        shift_batch_plan__shared_plan(
            data.table::data.table(),
            shift_batch_plan__consumers(children, manifest)
        )
    } else {
        discovery_query_ids <- discovery$query_ids
        shift_batch_plan__plan_from_discovery(
            children,
            manifest,
            store_root,
            query_ids = if (length(discovery_query_ids)) {
                discovery_query_ids
            } else {
                NULL
            }
        )
    }
    batch <- shift_batch__new(
        batch_id = batch_id,
        batch_root = batch_root,
        children = children,
        manifest = manifest,
        periods = periods,
        climate = climate,
        discovery = discovery,
        shared_plan = shared_plan,
        output_dir = output_root,
        dry_run = dry_run
    )
    batch@meta$aggregate_spec <- aggregate
    batch@meta$write_lock <- isTRUE(control@write_lock)
    shift_batch__receipt_write(batch)
    if (isTRUE(dry_run)) {
        return(batch)
    }
    batch <- shift_batch__run(batch, background = background, ui = ui)
    if (
        !is.null(aggregate) &&
            !isTRUE(background) &&
            identical(shift_status(batch, refresh = FALSE), "completed")
    ) {
        batch@meta$aggregated <- shift_epw_aggregate(
            batch,
            method = aggregate,
            dir = file.path(output_root, "aggregated"),
            overwrite = isTRUE(control@refresh),
            resume = !isTRUE(control@refresh),
            ui = ui
        )
        shift_batch__receipt_write(batch)
        repro_future__maybe_auto_write_lock(
            batch,
            write_lock = isTRUE(control@write_lock),
            dir = output_root,
            background = background
        )
    }
    batch
}
# }}}

# Add stable child identity columns to an inspector result without altering the
# child's native columns or ordering.
# shift_batch__attach_identity_cols {{{
shift_batch__attach_identity_cols <- function(data, row) {
    data <- data.table::as.data.table(data.table::copy(data))
    if (!nrow(data)) {
        return(data)
    }
    for (col in SHIFT_BATCH_IDENTITY_COLS) {
        data.table::set(
            data,
            j = col,
            value = rep(row[[col]][[1L]], nrow(data))
        )
    }
    data.table::setcolorder(
        data,
        c(
            SHIFT_BATCH_IDENTITY_COLS,
            setdiff(names(data), SHIFT_BATCH_IDENTITY_COLS)
        )
    )
    data[]
}
# }}}

# Run one inspector for every child and combine only non-empty tabular results.
# shift_batch__inspect {{{
shift_batch__inspect <- function(children, manifest, fun) {
    rows <- lapply(seq_along(children), function(index) {
        value <- fun(children[[index]])
        shift_batch__attach_identity_cols(value, manifest[index])
    })
    data.table::rbindlist(rows, use.names = TRUE, fill = TRUE)
}
# }}}

# Collect child diagnostics while preserving their canonical diagnostic fields.
# shift_batch__diagnostics {{{
shift_batch__diagnostics <- function(
    children,
    manifest,
    severity = NULL,
    refresh = TRUE,
    shared_failure = NULL
) {
    rows <- lapply(seq_along(children), function(index) {
        diagnostics <- tryCatch(
            shift_diagnostics(
                children[[index]],
                severity = severity,
                refresh = refresh
            ),
            error = function(error) {
                shift_stage__diagnostic(
                    "batch",
                    "error",
                    "batch_child_inspection_failed",
                    conditionMessage(error),
                    action = "Inspect or resume the affected child run."
                )
            }
        )
        shift_batch__attach_identity_cols(diagnostics, manifest[index])
    })
    diagnostics <- data.table::rbindlist(rows, use.names = TRUE, fill = TRUE)
    if (nrow(manifest)) {
        pools <- unique(manifest[,
            c("method", "scale", "reconstruction", "model", "member", "grid"),
            with = FALSE
        ])
        method_count <- data.table::uniqueN(
            pools,
            by = c("method", "scale", "reconstruction")
        )
        if (
            any(
                pools[, .N, by = c("model", "member", "grid")]$N != method_count
            )
        ) {
            warning <- shift_stage__diagnostic(
                "batch",
                "warning",
                "batch_method_pools_differ",
                "Methods use different CMIP6 model/member/grid pools.",
                action = "Inspect shift_inspect(..., \"cases\") before comparing methods, or use common = TRUE."
            )
            data.table::set(warning, j = "method", value = "")
            data.table::set(warning, j = "model", value = "")
            # Preserve child identity columns when appending a batch-level warning.
            diagnostics <- data.table::rbindlist(
                list(diagnostics, warning),
                fill = TRUE
            )
        }
    }
    if (!is.null(shared_failure)) {
        failure <- shift_stage__diagnostic(
            "batch",
            "error",
            "batch_shared_read_failed",
            sprintf(
                "Shared read of %s failed: %s",
                shared_failure$file,
                shared_failure$message
            ),
            action = "Resume the batch after the source or transport is available."
        )
        diagnostics <- data.table::rbindlist(
            list(diagnostics, failure),
            use.names = TRUE,
            fill = TRUE
        )
    }
    if (!is.null(severity) && nrow(diagnostics)) {
        keep <- diagnostics$severity %in% severity
        diagnostics <- diagnostics[keep]
    }
    diagnostics[]
}
# }}}

# Refresh each persisted child independently; dry-run plans remain unchanged.
# shift_batch__refresh {{{
shift_batch__refresh <- function(x) {
    remote_active <- shift_batch__remote_job_active(x@store_path)
    # A coordinator updates child references as each foreground child finishes.
    # Reopen that receipt before refreshing an older caller's batch handle.
    if (!is.null(shift_batch_execution__job_read(x@store_path))) {
        x <- shift_batch_get(x@ids$batch_id, store = x@store_path)
    }
    if (isTRUE(remote_active)) {
        x@diagnostics <- shift_batch__diagnostics(
            x@meta$children,
            x@meta$manifest,
            refresh = FALSE,
            shared_failure = x@meta[["shared_failure"]]
        )
        return(x)
    }
    children <- lapply(seq_along(x@meta$children), function(index) {
        child <- x@meta$children[[index]]
        tryCatch(
            {
                refreshed <- shift_inspect__refresh(child)
                refreshed@meta$shared_inputs <- child@meta$shared_inputs
                refreshed
            },
            error = function(error) {
                row <- x@meta$manifest[index]
                child@diagnostics <- shift_stage__bind_diagnostics(
                    child@diagnostics,
                    shift_stage__diagnostic(
                        "batch",
                        "error",
                        "batch_child_refresh_failed",
                        sprintf(
                            "Could not refresh child %s: %s",
                            row$child_key[[1L]],
                            conditionMessage(error)
                        ),
                        action = "Inspect or resume the affected child run."
                    )
                )
                child
            }
        )
    })
    names(children) <- names(x@meta$children)
    x@meta$children <- children
    x@diagnostics <- shift_batch__diagnostics(
        children,
        x@meta$manifest,
        refresh = FALSE,
        shared_failure = x@meta[["shared_failure"]]
    )
    x@ids$child_ids <- lapply(children, function(child) child@ids)
    x
}
# }}}

# Aggregate child statuses without hiding a failed, blocked, or active run.
# shift_batch__status {{{
shift_batch__status <- function(x, refresh = TRUE) {
    if (isTRUE(refresh)) {
        x <- shift_batch__refresh(x)
    }
    job <- shift_batch_execution__job_read(x@store_path)
    if (
        !is.null(job) &&
            job$status %in% c(STATE_ACTIVE_STATUSES, "cancelled")
    ) {
        return(job$status)
    }
    if (!is.null(x@meta[["shared_failure"]])) {
        return("blocked")
    }
    if (identical(job$status, "failed")) {
        return("failed")
    }
    state__fold_status(shift_batch__child_statuses(x@meta$children))
}
# }}}

# Start every child of a dry-run batch through the ordinary ShiftPlan runner.
# Mixed plan/run batches remain the responsibility of shift_resume().
# shift_batch__run {{{
shift_batch__run <- function(x, background = FALSE, ui = shift_ui()) {
    checkmate::assert_flag(background)
    if (!S7::S7_inherits(ui, ShiftUiOptions)) {
        cli::cli_abort("`ui` must be created by {.fn shift_ui}.")
    }
    plans <- vapply(
        x@meta$children,
        function(child) {
            S7::S7_inherits(child, ShiftPlan)
        },
        logical(1L)
    )
    if (!all(plans)) {
        cli::cli_abort(c(
            "{.fn shift_run} can start only a dry-run {.cls ShiftBatch} whose children are all planned.",
            "i" = "Use {.fn shift_resume} for a batch containing existing runs."
        ))
    }
    x@meta$dry_run <- FALSE
    shift_batch_execution__resume(x, background = background, ui = ui)
}
# }}}

# Recover the durable failed-run handle emitted by an ordinary child workflow.
# Expected operational failures remain isolated; programming and validation
# errors without a registered run continue to abort the batch immediately.
# shift_batch__run_child {{{
shift_batch__run_child <- function(expr) {
    tryCatch(
        force(expr),
        epwshiftr_shift_error = function(error) {
            if (is.null(error$run_id) || is.null(error$store)) {
                stop(error)
            }
            shift_run_get(error$run_id, store = error$store)
        }
    )
}
# }}}

# Resume plans and interrupted runs independently, leaving active and completed
# child runs untouched.
# shift_batch__execute {{{
shift_batch__execute <- function(
    x,
    ui = shift_ui(),
    reporter = NULL,
    execution = NULL
) {
    shift_execution__check_cancel(execution)
    call_started <- Sys.time()
    records <- vector("list", length(x@meta$children))
    # Resolve actual inputs once per model/method before any child starts.
    # The coordinator also warms the shared extraction cache;
    # failures remain durable and do not trigger per-city source retries.
    failure <- tryCatch(
        {
            # Validate completed output artifacts before deciding which source
            # consumers need recovery. Completed runs with intact extracts keep
            # their ShiftRun so offline rebuild skips shared-source prefetch.
            repair_children <- logical(length(x@meta$children))
            for (index in seq_along(x@meta$children)) {
                child <- x@meta$children[[index]]
                if (
                    identical(
                        shift_status(child, refresh = FALSE),
                        "completed"
                    ) &&
                        is.null(shift_batch__restore_child(list(
                            run_id = child@ids$run_id,
                            store_path = child@store_path,
                            status = "completed"
                        )))
                ) {
                    has_extracts <- shift_run_store__with_store(
                        child,
                        function(s) {
                            shift_run__extracts_complete(s, child@ids$run_id)
                        },
                        allow_error = TRUE,
                        default = FALSE
                    )
                    if (isTRUE(has_extracts)) {
                        repair_children[[index]] <- TRUE
                    } else {
                        child <- shift_batch__attach_child_stores(
                            child,
                            store_root = shift_batch__root_from_batch_dir(
                                x@store_path,
                                fallback = NULL
                            ),
                            from_subset_store = isTRUE(
                                x@meta$discovery$from_subset_store
                            )
                        )
                        child_plan <- shift_batch_plan__child_plan(
                            child,
                            verify_baseline = TRUE
                        )
                        owned_repair <- shift_run_store__with_store(
                            child,
                            function(s) {
                                shift_run__owned_outputs(
                                    s,
                                    child@ids$run_id
                                )
                            },
                            allow_error = TRUE,
                            default = list(
                                paths = character(),
                                output_ids = character()
                            )
                        )
                        child_plan@meta$repair_owned_paths <- owned_repair$paths
                        child_plan@meta$repair_owned_output_ids <-
                            owned_repair$output_ids
                        child_plan@meta$repair_run_id <- child@ids$run_id
                        x@meta$children[[index]] <- child_plan
                    }
                }
            }
            x <- shift_batch_plan__resolve_inputs(x, reporter)
            prefetched <- shift_batch_window__prefetch(x, reporter)
            failures <- attr(prefetched, "failures")
            blocked <- unique(unlist(lapply(failures, `[[`, "child_keys")))
            x@meta[["shared_failure"]] <- if (length(failures)) {
                list(
                    file = paste(
                        vapply(failures, `[[`, character(1L), "file"),
                        collapse = ", "
                    ),
                    message = paste(
                        vapply(failures, `[[`, character(1L), "message"),
                        collapse = "; "
                    ),
                    child_keys = blocked,
                    occurred_at = Sys.time()
                )
            } else {
                NULL
            }
            x@meta$shared_failure_history <- c(
                x@meta$shared_failure_history,
                failures
            )
            shift_batch__receipt_write(x)
            NULL
        },
        error = base::identity
    )
    if (inherits(failure, "error")) {
        if (inherits(failure, "epwshiftr_baseline_changed")) {
            stop(failure)
        }
        record <- list(
            file = shift_stage__coalesce(
                attr(failure, "shared_file"),
                "unknown source"
            ),
            message = conditionMessage(failure),
            occurred_at = Sys.time()
        )
        x@meta[["shared_failure"]] <- record
        x@meta$shared_failure_history <- c(
            x@meta$shared_failure_history,
            list(record)
        )
        shift_batch__receipt_write(x)
        stop(failure)
    }
    if (!is.null(reporter)) {
        reporter$operation_completed("Shared source reads finished.")
        reporter$close()
    }
    # Update the shared matrix after each child so subsequent foreground frames
    # show batch progress while the ordinary child reporter owns the terminal.
    for (index in seq_along(x@meta$children)) {
        shift_execution__check_cancel(execution)
        child <- x@meta$children[[index]]
        if (names(x@meta$children)[[index]] %in% blocked) {
            records[[index]] <- data.table::data.table(
                child_key = names(x@meta$children)[[index]],
                action = "blocked",
                elapsed_seconds = 0
            )
            next
        }
        inputs <- child@meta$shared_inputs
        context <- execution
        if (!is.null(context)) {
            context$owner <- x
            context$child_key <- names(x@meta$children)[[index]]
        }
        started <- Sys.time()
        statuses <- shift_batch__child_statuses(x@meta$children)
        child_ui <- ui
        child_ui@batch_context <- list(
            id = x@ids$batch_id,
            current = index,
            total = length(x@meta$children),
            completed = sum(statuses == "completed"),
            failed = sum(statuses %in% c("failed", "blocked"))
        )
        status <- shift_status(child, refresh = TRUE)
        action <- "reused"
        if (S7::S7_inherits(child, ShiftPlan)) {
            action <- "started"
            child <- shift_batch__run_child(
                shift_run__run_one(
                    child,
                    background = FALSE,
                    ui = child_ui,
                    execution = execution
                )
            )
        } else if (
            isTRUE(repair_children[[index]]) ||
                !status %in% SHIFT_BATCH_LIVE_STATUSES
        ) {
            action <- "resumed"
            child <- shift_batch__run_child(
                shift_job__resume_one(
                    child,
                    background = FALSE,
                    ui = child_ui,
                    execution = execution
                )
            )
        }
        child@meta$shared_inputs <- inputs
        x@meta$children[[index]] <- child
        records[[index]] <- data.table::data.table(
            child_key = names(x@meta$children)[[index]],
            action = action,
            elapsed_seconds = as.numeric(difftime(
                Sys.time(),
                started,
                units = "secs"
            ))
        )
        # Persist every completed launch so an interruption retains the latest
        # child run IDs rather than only the original dry-run plans.
        shift_batch__receipt_write(x)
        if (
            identical(
                shift_batch__child_statuses(list(child))[[1L]],
                "completed"
            )
        ) {
            shift_batch_window__reclaim_completed(x)
        }
    }
    x@meta$execution <- data.table::rbindlist(records)
    x@meta$call_elapsed_seconds <- as.numeric(difftime(
        Sys.time(),
        call_started,
        units = "secs"
    ))
    shift_batch__receipt_write(x)
    x <- shift_batch__refresh(x)
    shift_batch_window__reclaim_completed(x)
    # Compute terminal child status directly because the enclosing
    # shift_execution__run() coordinator job is still marked "running" until
    # shift_batch__execute() returns.
    effective_status <- if (!is.null(x@meta[["shared_failure"]])) {
        "blocked"
    } else {
        state__fold_status(shift_batch__child_statuses(x@meta$children))
    }
    repro_future__maybe_auto_write_lock(
        x,
        dir = x@meta$output_dir,
        status = effective_status
    )
    x
}
# }}}

# Request cancellation only for children that are not already terminal.
# shift_batch__cancel {{{
shift_batch__cancel <- function(x, force = FALSE) {
    checkmate::assert_flag(force)
    job <- shift_batch__active_job(x@store_path)
    if (!is.null(job)) {
        state__write_json_atomic(
            list(force = force),
            file.path(
                x@store_path,
                paste0(job$id, ".cancel.json")
            )
        )
        if (
            force &&
                !is.null(job$pid) &&
                !is.na(job$pid) &&
                job$pid != Sys.getpid()
        ) {
            # Interrupt the owner so its on-exit handlers close the source pool;
            # a bare termination could leave its readers alive.
            try(tools::pskill(job$pid, signal = 2L), silent = TRUE)
        }
        return(shift_batch__refresh(x))
    }
    children <- lapply(x@meta$children, function(child) {
        if (!S7::S7_inherits(child, ShiftRun)) {
            return(child)
        }
        status <- shift_status(child, refresh = TRUE)
        if (status %in% STATE_TERMINAL_STATUSES) {
            return(child)
        }
        shift_cancel(child, force = force)
    })
    x@meta$children <- children
    shift_batch__refresh(x)
}
# }}}

# Render a compact receipt for the selected method-by-model matrix.
# S7::method(print, ShiftBatch) {{{
S7::method(print, ShiftBatch) <- function(x, ...) {
    opts <- shift_print__print_options(list(...))
    term__use_width(opts$width)
    manifest <- data.table::copy(x@meta$manifest)
    data.table::set(
        manifest,
        j = "status",
        value = shift_batch__child_statuses(x@meta$children)
    )
    shift_print__print_stage_intro(
        x,
        "Future EPW Batch",
        list(
            "Batch" = x@ids$batch_id,
            "Methods" = data.table::uniqueN(manifest$method),
            "Models" = data.table::uniqueN(manifest$model),
            "Children" = nrow(manifest),
            "Output directory" = shift_print__display_path(x@meta$output_dir)
        )
    )
    shift_print__print_table(
        manifest,
        "Method and model runs",
        c("method", "scale", "model", "member", "grid", "status"),
        n = opts$n,
        more_hint = "use `shift_inspect(..., \"cases\")` for all child cases."
    )
    invisible(x)
}
# }}}

# Validate every child (including output availability, readback status, and QA
# summary warnings) and combine diagnostics under the batch identity.
# S7::method(shift_check, ShiftBatch) {{{
S7::method(shift_check, ShiftBatch) <- function(
    x,
    strict = FALSE,
    network = FALSE,
    ...
) {
    checkmate::assert_flag(strict)
    checkmate::assert_flag(network)
    base_diagnostics <- shift_batch__diagnostics(
        x@meta$children,
        x@meta$manifest,
        refresh = FALSE,
        shared_failure = x@meta[["shared_failure"]]
    )
    child_rows <- lapply(seq_along(x@meta$children), function(index) {
        child <- x@meta$children[[index]]
        if (
            !S7::S7_inherits(child, ShiftRun) &&
                !S7::S7_inherits(child, ShiftOutputs)
        ) {
            return(data.table::data.table())
        }
        diags <- tryCatch(
            shift_check(child, strict = FALSE, network = network),
            error = function(error) {
                shift_stage__diagnostic(
                    "batch",
                    "error",
                    "batch_child_inspection_failed",
                    conditionMessage(error),
                    action = "Inspect or resume the affected child run."
                )
            }
        )
        shift_batch__attach_identity_cols(diags, x@meta$manifest[index])
    })
    parts <- c(list(base_diagnostics), child_rows)

    agg_diags <- shift_stage__check_aggregated_outputs(x@meta$aggregated)
    if (nrow(agg_diags)) {
        parts <- c(parts, list(agg_diags))
    }

    diagnostics <- data.table::rbindlist(parts, use.names = TRUE, fill = TRUE)
    if (nrow(diagnostics)) {
        diagnostics <- unique(diagnostics)
    }
    if (isTRUE(strict) && any(diagnostics$severity %in% "error")) {
        shift_stage__abort_diagnostics(diagnostics)
    }
    diagnostics[]
}
# }}}

# vim: fdm=marker :
