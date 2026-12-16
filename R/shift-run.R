#' @include shift-stage.R shift-run-store.R
NULL

# Execute workflow stages and coordinate their source, transformation and output work.

# Workflow collection uses an explicit ESGF field contract so provider-extra
# metadata cannot change store writes or CMIP6 resolution decisions.
SHIFT_WORKFLOW_FILE_FIELDS <- c(
    "id",
    "dataset_id",
    "master_id",
    "instance_id",
    "tracking_id",
    "version",
    "title",
    "filename",
    "checksum",
    "checksum_type",
    "size",
    "latest",
    "replica",
    "retracted",
    "deprecated",
    "data_node",
    "activity_id",
    "institution_id",
    "source_id",
    "experiment_id",
    "variant_label",
    "frequency",
    "table_id",
    "variable_id",
    "grid_label",
    "datetime_start",
    "datetime_end",
    "url"
)

# Map public standalone functions onto stable task IDs and concise dashboard
# titles. These IDs also form the persisted object-carried step sequence.
# shift_run__task_label {{{
shift_run__task_label <- function(task) {
    labels <- c(
        datasets = "Collect Datasets",
        collect = "Collect CMIP6",
        download = "Download CMIP6",
        extract = "Extract Climate",
        morph = "Morph EPW",
        write_epw = "Write EPW",
        export_epw = "Export EPW"
    )
    key <- as.character(task)[[1L]]
    # Keep package extensions safe even before they add a dedicated title.
    if (key %in% names(labels)) {
        return(unname(labels[[key]]))
    }
    shift_ui_view__ui_stage_label(key)
}
# }}}

# A single scoped execution context transports transient call-scoped runtime
# state through S7 dispatch and nested stage calls without exposing internal
# parameters publicly:
# - reporter: the active progress reporter for the current synchronous call
# - catalog_unit_total: the catalog-unit scale owned by a composite collect call
# - run_override: a short-lived resume target run_id while rebuilding a step
# None of these fields identify scientific state; every scoped call restores the
# exact previous snapshot on exit (normal return, error, or interrupt).
SHIFT_RUN_SCOPE <- new.env(parent = emptyenv())
SHIFT_RUN_SCOPE$current <- list(
    reporter = NULL,
    catalog_unit_total = NULL,
    run_override = NULL,
    cmip6_pin = NULL
)

# Read the active scoped execution context or one named field from it.
# shift_run__scope_get {{{
shift_run__scope_get <- function(field = NULL, default = NULL) {
    current <- SHIFT_RUN_SCOPE$current
    if (is.null(field)) {
        return(current)
    }
    value <- current[[field]]
    if (is.null(value)) default else value
}
# }}}

# Evaluate an expression with one or more scoped execution context fields
# overridden, restoring the exact previous scope on every exit path.
# shift_run__with_scope {{{
shift_run__with_scope <- function(updates, code) {
    checkmate::assert_list(updates, names = "unique")
    allowed <- c("reporter", "catalog_unit_total", "run_override", "cmip6_pin")
    unknown <- setdiff(names(updates), allowed)
    if (length(unknown)) {
        cli::cli_abort(
            "Unknown shift execution scope field(s): {.field {unknown}}."
        )
    }
    previous <- SHIFT_RUN_SCOPE$current
    next_scope <- previous
    for (name in names(updates)) {
        next_scope[name] <- list(updates[[name]])
    }
    SHIFT_RUN_SCOPE$current <- next_scope
    on.exit(SHIFT_RUN_SCOPE$current <- previous, add = TRUE)
    force(code)
}
# }}}

# Return the reporter owned by the current operation, if one exists.
# shift_run__current_reporter {{{
shift_run__current_reporter <- function() {
    shift_run__scope_get("reporter")
}
# }}}

# Evaluate one expression with a reporter installed for internal stage methods.
# Nested calls restore the preceding reporter deterministically on every exit.
# shift_run__with_reporter {{{
shift_run__with_reporter <- function(reporter, code) {
    shift_run__with_scope(list(reporter = reporter), code)
}
# }}}

# Return the catalog-unit scale selected by the nearest composite operation.
# shift_run__catalog_unit_total {{{
shift_run__catalog_unit_total <- function(default = 1L) {
    as.integer(shift_run__scope_get("catalog_unit_total", default = default))
}
# }}}

# Evaluate one nested Dataset query on its parent's catalog-unit scale.
# shift_run__with_catalog_unit_total {{{
shift_run__with_catalog_unit_total <- function(total, code) {
    checkmate::assert_int(total, lower = 1L)
    shift_run__with_scope(list(catalog_unit_total = as.integer(total)), code)
}
# }}}

# Apply an internal stage call under the reporter scope without adding a public
# reporter formal to the shift API.
# shift_run__do_call_with_reporter {{{
shift_run__do_call_with_reporter <- function(reporter, what, args) {
    shift_run__with_reporter(reporter, do.call(what, args))
}
# }}}

# Return the run selected by the active resume operation, if any.
# shift_run__current_run_override {{{
shift_run__current_run_override <- function() {
    shift_run__scope_get("run_override")
}
# }}}

# Evaluate one reconstructed stage call under a durable run identity.
# shift_run__with_run_override {{{
shift_run__with_run_override <- function(run_id, code) {
    checkmate::assert_string(run_id, min.chars = 1L)
    shift_run__with_scope(list(run_override = run_id), code)
}
# }}}

# Resolve presentation once per operation. UI state is deliberately not
# inherited from persisted scientific objects and never enters a spec hash.
# shift_run__task_ui {{{
shift_run__task_ui <- function(ui = NULL) {
    value <- shift_stage__coalesce(ui, shift_ui())
    if (!S7::S7_inherits(value, ShiftUiOptions)) {
        cli::cli_abort("`ui` must be created by {.fn shift_ui}.")
    }
    value
}
# }}}

# Find the one authoritative store for a task and reject accidental cross-store
# input before any artifact or run row is written.
# shift_run__task_store_value {{{
shift_run__task_store_value <- function(x, store = NULL) {
    input_path <- if (S7::S7_inherits(x, ShiftStage)) x@store_path else NULL
    supplied_path <- if (inherits(store, "EsgStore")) store$path else store
    candidates <- c(input_path, supplied_path)
    candidates <- candidates[!is.na(candidates) & nzchar(candidates)]
    normalized <- unique(vapply(
        candidates,
        function(path) {
            normalizePath(path.expand(path), winslash = "/", mustWork = FALSE)
        },
        character(1L)
    ))
    if (length(normalized) > 1L) {
        cli::cli_abort(c(
            "A shift task cannot span multiple stores.",
            "x" = "Session, input stage, and `store` must resolve to the same directory."
        ))
    }
    if (inherits(store, "EsgStore")) {
        return(store)
    }
    if (length(normalized)) normalized[[1L]] else esg_store_dir()
}
# }}}

# Read the completed task lineage recursively. Child runs inherit display
# history without mutating a terminal parent or copying its durable steps.
# shift_run__run_task_history {{{
shift_run__run_task_history <- function(store, run_id, seen = character()) {
    if (
        is.null(run_id) || is.na(run_id) || !nzchar(run_id) || run_id %in% seen
    ) {
        return(character())
    }
    row <- shift_run_store__read_run(store, run_id)
    if (!nrow(row)) {
        return(character())
    }
    spec <- shift_run_store__decode_json(row$spec_json, default = list())
    parent <- state__chr1(spec$parent_run_id)
    inherited <- shift_run__run_task_history(store, parent, c(seen, run_id))
    steps <- shift_run_store__run_steps(store, run_id)
    completed <- as.character(
        steps[
            steps[["status"]] %in%
                c("completed", "partial")
        ]$task
    )
    unique(c(inherited, completed))
}
# }}}

# Build the cumulative stage rail from the input run lineage plus the current
# task. A branched child therefore remains visually connected to its source.
# shift_run__task_sequence {{{
shift_run__task_sequence <- function(store, run_id, task) {
    completed <- shift_run__run_task_history(store, run_id)
    list(
        sequence = unique(c(completed, task)),
        completed = unique(completed)
    )
}
# }}}

# Decide whether an input stage can append to its run. Only the latest completed
# step of a waiting run is a valid continuation point; terminal or stale inputs
# fork a child run so persisted history remains append-only.
# shift_run__task_run_context {{{
shift_run__task_run_context <- function(x, store) {
    ids <- if (S7::S7_inherits(x, ShiftStage)) x@ids else list()
    input_run_id <- state__chr1(ids$run_id)
    input_step_id <- state__chr1(ids$step_id)
    if (is.na(input_run_id) || !nzchar(input_run_id)) {
        return(list(
            run_id = NULL,
            parent_run_id = NULL,
            lineage_id = NULL,
            continued = FALSE
        ))
    }

    row <- shift_run_store__read_run(store, input_run_id)
    if (!nrow(row)) {
        cli::cli_abort(c(
            "Input stage refers to an unknown shift run {.val {input_run_id}}.",
            "i" = "Use the store that created the stage or recreate the upstream stage."
        ))
    }
    latest <- shift_run_store__latest_step(store, input_run_id)
    can_continue <- identical(row$status[[1L]], "waiting") &&
        nrow(latest) &&
        !is.na(input_step_id) &&
        nzchar(input_step_id) &&
        identical(latest$step_id[[1L]], input_step_id) &&
        latest$status[[1L]] %in% c("completed", "partial")
    spec <- shift_run_store__decode_json(row$spec_json, default = list())
    lineage_id <- as.character(shift_stage__coalesce(
        spec$lineage_id,
        input_run_id
    ))[[
        1L
    ]]
    if (isTRUE(can_continue)) {
        return(list(
            run_id = input_run_id,
            parent_run_id = NULL,
            lineage_id = lineage_id,
            continued = TRUE
        ))
    }
    list(
        run_id = NULL,
        parent_run_id = input_run_id,
        lineage_id = lineage_id,
        continued = FALSE
    )
}
# }}}

# Describe a stage operation without embedding low-level objects in reporter
# state. Detailed IDs remain available through shift_explain() and the store.
# shift_run__task_context {{{
shift_run__task_context <- function(task, x, store) {
    input <- if (S7::S7_inherits(x, ShiftStage)) {
        sprintf("input %s", x@stage)
    } else {
        "new request"
    }
    list(
        title = shift_run__task_label(task),
        items = c(shift_run__task_label(task), input),
        store = store$path,
        message = paste("Preparing", tolower(shift_run__task_label(task)))
    )
}
# }}}

# Summarize the persisted artifact rather than repeating implementation-level
# callbacks in the terminal completion receipt.
# shift_run__task_summary {{{
shift_run__task_summary <- function(task, result) {
    switch(
        task,
        datasets = sprintf(
            "%d Dataset catalog records indexed",
            as.integer(shift_stage__coalesce(result@meta$dataset_count, 0L))
        ),
        collect = sprintf(
            "%d Dataset and %d File catalog records indexed",
            as.integer(shift_stage__coalesce(result@meta$dataset_count, 0L)),
            as.integer(shift_stage__coalesce(result@meta$file_count, 0L))
        ),
        download = {
            session_id <- shift_stage__coalesce(
                result@ids$session_id,
                "download session"
            )
            sprintf("download session %s registered", session_id)
        },
        extract = sprintf(
            "%d extraction plan(s) processed",
            length(shift_stage__coalesce(result@ids$plan_id, character()))
        ),
        morph = sprintf(
            "morph result %s ready",
            shift_stage__coalesce(result@ids$morph_id, "registered")
        ),
        write_epw = sprintf(
            "%d EPW output(s) written",
            nrow(shift_outputs(result))
        ),
        export_epw = sprintf(
            "%d EPW output(s) exported",
            nrow(shift_outputs(result))
        ),
        sprintf("%s completed", shift_run__task_label(task))
    )
}
# }}}

# Return delivery paths for the generic result receipt while leaving other
# stages path-free.
# shift_run__task_output_paths {{{
shift_run__task_output_paths <- function(result) {
    if (!S7::S7_inherits(result, ShiftOutputs)) {
        return(character())
    }
    shift_stage__effective_output_paths(shift_outputs(result))
}
# }}}

# Attach durable recovery coordinates to the original stage condition without
# replacing its message or call. Callers can inspect run_id/step_id/store while
# interactive users continue to see the reporter's single failure receipt.
# shift_run__task_condition {{{
shift_run__task_condition <- function(condition, run_id, step_id, store_path) {
    condition$run_id <- run_id
    condition$step_id <- step_id
    condition$store <- store_path
    class(condition) <- unique(c("epwshiftr_shift_error", class(condition)))
    condition
}
# }}}

# Execute one public standalone stage through the shared reporter and durable
# run/step state machine. The stage-specific closure remains responsible only
# for scientific work and business-unit progress.
# shift_run__task_execute {{{
shift_run__task_execute <- function(
    task,
    x,
    code,
    store = NULL,
    ui = NULL,
    spec = list(),
    resumable = TRUE,
    nonresumable_reason = NULL,
    auto_complete = FALSE
) {
    checkmate::assert_string(task, min.chars = 1L)
    checkmate::assert_function(code)
    checkmate::assert_list(spec)
    checkmate::assert_flag(resumable)
    checkmate::assert_flag(auto_complete)
    ui <- shift_run__task_ui(ui)
    store_value <- shift_run__task_store_value(x, store)
    opened <- shift_run_store__open_with_retry(store_value, create = TRUE)
    own_store <- !inherits(store_value, "EsgStore")
    if (isTRUE(own_store)) {
        on.exit(try(opened$close(), silent = TRUE), add = TRUE)
    }

    override_run_id <- shift_run__current_run_override()
    context <- if (is.null(override_run_id)) {
        shift_run__task_run_context(x, opened)
    } else {
        list(
            run_id = override_run_id,
            parent_run_id = NULL,
            lineage_id = NULL,
            continued = TRUE
        )
    }
    run_id <- context$run_id
    if (!is.null(override_run_id)) {
        override_run <- shift_run_store__run_handle(opened, override_run_id)
        override_status <- shift_run_store__run_status(override_run)
        if (!identical(override_status, "waiting")) {
            cli::cli_abort(
                "Resume target {.val {override_run_id}} is not waiting."
            )
        }
    }
    if (is.null(run_id)) {
        run_spec <- c(
            spec,
            list(
                store = opened$path,
                parent_run_id = context$parent_run_id,
                lineage_id = shift_stage__coalesce(context$lineage_id, NULL)
            )
        )
        run_id <- shift_run_store__task_run_register(
            opened,
            task,
            spec = run_spec,
            status = "queued"
        )
    }
    step <- shift_run_store__step_create(
        opened,
        run_id,
        task,
        spec,
        input_stage = if (S7::S7_inherits(x, ShiftStage)) x else NULL,
        resumable = resumable,
        nonresumable_reason = nonresumable_reason
    )
    step_id <- step$step_id[[1L]]
    job <- shift_run_store__job_create(
        opened,
        run_id,
        mode = "foreground",
        ui = ui,
        step_id = step_id
    )
    job_id <- job$job_id[[1L]]
    execution <- shift_execution__context(opened$path, job, opened)
    reporter <- shift_reporter__reporter(
        ui,
        store = opened,
        run_id = run_id,
        job_id = job_id,
        step_id = step_id,
        execution = execution
    )
    on.exit(reporter$close(), add = TRUE)
    sequence <- shift_run__task_sequence(opened, run_id, task)
    reporter$operation_started(
        task,
        shift_run__task_label(task),
        context = shift_run__task_context(task, x, opened),
        stage_sequence = sequence$sequence,
        completed_stages = sequence$completed
    )
    shift_run_store__run_update(
        opened,
        run_id,
        status = "running",
        current_stage = task,
        completed_at = as.POSIXct(NA, tz = "UTC"),
        last_error = NA_character_
    )

    # Preserve the original condition if recording its result also fails.
    # Interrupts and ordinary failures share one coherent step/run/event commit.
    failed <- function(error) {
        interrupted <- inherits(error, "interrupt")
        cancelled <- interrupted || inherits(error, "epwshiftr_shift_cancelled")
        outcome <- if (cancelled) "cancelled" else "failed"
        message <- if (interrupted) {
            sprintf("%s was cancelled.", shift_run__task_label(task))
        } else {
            conditionMessage(error)
        }
        details <- list(
            phase = "operation",
            stage = task,
            step_id = step_id,
            outcome = outcome
        )
        if (!interrupted) {
            details$cause <- message
        }
        try(
            shift_run_store__publish_result(
                opened,
                run_id,
                run = list(
                    status = outcome,
                    current_stage = task,
                    last_error = message
                ),
                event = list(
                    stage = task,
                    status = outcome,
                    message = message,
                    details = details,
                    step_id = step_id
                ),
                step = list(
                    step_id = step_id,
                    status = outcome,
                    last_error = message
                )
            ),
            silent = TRUE
        )
        reporter$operation_failed(
            message,
            cancelled = cancelled,
            details = if (!interrupted) list(cause = message)
        )
        stop(shift_run__task_condition(error, run_id, step_id, opened$path))
    }

    shift_execution__run(
        execution,
        tryCatch(
            {
                reporter$check_cancel(task)
                result <- code(reporter, opened)
                shift_stage__assert_stage(result)
                result@ids <- utils::modifyList(
                    result@ids,
                    list(run_id = run_id, step_id = step_id)
                )
                artifact_status <- shift_status(result)
                step_status <- if (
                    artifact_status %in% c("partial", "blocked", "failed")
                ) {
                    "partial"
                } else {
                    "completed"
                }
                session_id <- state__chr1(result@ids$session_id)
                detached <- identical(task, "download") &&
                    isTRUE(spec$background) &&
                    !is.na(session_id) &&
                    nzchar(session_id)
                ids <- result@ids
                run_updates <- list()
                # Each step owns only part of the artifact graph. Preserve identifiers
                # written by upstream steps instead of replacing them with missing
                # fields from the current result object.
                if (!is.null(ids$query_id)) {
                    run_updates$query_id <- state__chr1(ids$query_id)
                }
                if (!is.null(ids$plan_id)) {
                    run_updates$plan_ids_json <-
                        shift_persist__spec_json(as.character(ids$plan_id))
                }
                if (!is.null(ids$morph_id)) {
                    run_updates$morph_id <- state__chr1(ids$morph_id)
                }
                if (!is.null(result@meta$export_dir)) {
                    run_updates$output_dir <- state__chr1(
                        result@meta$export_dir
                    )
                }
                # An empty catalog is not a hand-off point: extraction cannot do useful
                # work without a File record. Other partial stages may still contain a
                # complete subset and therefore retain the established continuation
                # semantics.
                empty_collection <- identical(task, "collect") &&
                    as.integer(shift_stage__coalesce(
                        result@meta$file_count,
                        0L
                    )) <
                        1L
                terminal <- isTRUE(auto_complete) || isTRUE(empty_collection)
                run_status <- if (isTRUE(detached)) {
                    "running"
                } else if (isTRUE(terminal)) {
                    # Include this result before its step is committed, while
                    # retaining partial outcomes from earlier completed stages.
                    if (identical(step_status, "partial")) {
                        "partial"
                    } else {
                        shift_run_store__run_completion_status(opened, run_id)
                    }
                } else {
                    "waiting"
                }
                summary <- shift_run__task_summary(task, result)
                paths <- shift_run__task_output_paths(result)
                event_status <- if (isTRUE(detached)) {
                    "running"
                } else if (isTRUE(terminal)) {
                    step_status
                } else {
                    "waiting"
                }
                shift_run_store__publish_result(
                    opened,
                    run_id,
                    run = c(
                        list(
                            status = run_status,
                            current_stage = task,
                            last_error = NA_character_
                        ),
                        run_updates
                    ),
                    event = list(
                        stage = task,
                        status = event_status,
                        message = summary,
                        details = list(
                            phase = "operation",
                            stage = task,
                            stage_sequence = sequence$sequence,
                            step_id = step_id,
                            outcome = if (isTRUE(detached)) {
                                "running"
                            } else {
                                step_status
                            }
                        ),
                        step_id = step_id
                    ),
                    # Downloader owns the ongoing transfer after registration;
                    # its step remains open until reconciliation publishes it.
                    step = list(
                        step_id = step_id,
                        status = if (isTRUE(detached)) {
                            "running"
                        } else {
                            step_status
                        },
                        output_stage = result,
                        last_error = NA_character_
                    )
                )
                # Persist stage diagnostics on standalone staged runs just as
                # `shift_epw_future()` does, so `shift_get()` -> `shift_inspect()`
                # exposes scientific warnings and info records across sessions.
                if (
                    is.data.frame(result@diagnostics) &&
                        nrow(result@diagnostics)
                ) {
                    shift_run_store__diagnostics_record(
                        opened,
                        run_id,
                        result@diagnostics
                    )
                }
                report_method <- if (isTRUE(detached)) {
                    "operation_detached"
                } else if (isTRUE(empty_collection)) {
                    "operation_partial"
                } else if (isTRUE(terminal)) {
                    "operation_completed"
                } else {
                    "operation_waiting"
                }
                reporter[[report_method]](
                    summary,
                    output_paths = paths,
                    output_dir = result@meta$export_dir
                )
                result
            },
            interrupt = failed,
            error = failed
        )
    )
}
# }}}

# Decode a persisted JSON array of plan or reference identifiers.
# shift_run__decode_id_json {{{
shift_run__decode_id_json <- function(raw) {
    vals <- shift_run_store__decode_json(
        raw,
        default = character(),
        strict = FALSE
    )
    state__chr_nonempty(unlist(vals, use.names = FALSE))
}
# }}}

# Check whether all persisted extraction plans and Parquet files for a completed
# future_epw run still exist on disk and pass store integrity validation so
# offline batch repair skips source prefetch only when extracts are intact.
# shift_run__extracts_complete {{{
shift_run__extracts_complete <- function(store, run_id) {
    run <- shift_run_store__read_run(store, run_id)
    if (nrow(run) != 1L) {
        return(FALSE)
    }
    cases <- shift_run_store__cases_read(store, run_id)
    if (!nrow(cases) || any(!cases[["status"]] %in% c("ready", "completed"))) {
        return(FALSE)
    }
    future_ids <- shift_run__decode_id_json(run[["plan_ids_json"]][[1L]])
    if (!length(future_ids)) {
        return(FALSE)
    }
    ref_ids <- shift_run__decode_id_json(run[["reference_plan_ids_json"]][[1L]])
    all_ids <- collapse::funique(c(future_ids, ref_ids), sort = FALSE)
    cov <- store$coverage(plan_id = all_ids)
    if (
        !nrow(cov) ||
            !all(all_ids %in% cov[["plan_id"]]) ||
            !all(cov[["complete"]] %in% TRUE)
    ) {
        return(FALSE)
    }
    res <- store_catalog__read_in(
        store__conn(store),
        "extraction_result",
        "plan_id",
        all_ids
    )
    res <- store_catalog__normalize_storage_state(
        res,
        default_state = "internal",
        include_export = FALSE
    )
    if (!nrow(res) || any(res[["storage_state"]] == "pruned")) {
        return(FALSE)
    }
    rel_paths <- res[["output_path"]]
    if (anyNA(rel_paths) || any(!nzchar(rel_paths))) {
        return(FALSE)
    }
    abs_paths <- vapply(
        collapse::funique(rel_paths, sort = FALSE),
        store_abs_path,
        character(1L),
        root = store$path,
        USE.NAMES = FALSE
    )
    if (!all(file.exists(abs_paths))) {
        return(FALSE)
    }
    art_ids <- state__chr_nonempty(res[["artifact_id"]])
    if (length(art_ids) != nrow(res)) {
        return(FALSE)
    }
    val <- tryCatch(
        store$validate(artifact_id = collapse::funique(art_ids, sort = FALSE)),
        error = function(e) NULL
    )
    !is.null(val) &&
        nrow(val) > 0L &&
        all(art_ids %in% val[["artifact_id"]]) &&
        !any(val[["status"]] == "pruned") &&
        all(val[["exists"]] %in% TRUE) &&
        all(val[["checksum_ok"]] %in% TRUE) &&
        all(val[["size_ok"]] %in% TRUE)
}
# }}}

# Collect all disk EPW paths and persisted output IDs already owned by
# completed cases of a persisted run so recovery may safely replace its own
# damaged or re-morphable deliveries without overwriting unrelated runs.
# shift_run__owned_outputs {{{
shift_run__owned_outputs <- function(store, run_id) {
    empty <- list(paths = character(), output_ids = character())
    run <- shift_run_store__read_run(store, run_id)
    if (nrow(run) != 1L) {
        return(empty)
    }
    cases <- shift_run_store__cases_read(store, run_id)
    completed <- cases[cases[["status"]] == "completed"]
    if (!nrow(completed)) {
        return(empty)
    }
    owned <- state__chr_nonempty(completed[["export_path"]])
    owned_ids <- if ("output_id" %in% names(completed)) {
        state__chr_nonempty(completed[["output_id"]])
    } else {
        character()
    }
    morph_id <- state__chr1(run[["morph_id"]][[1L]])
    if (!is.na(morph_id) && nzchar(morph_id)) {
        outputs <- shift_inspect__filter_run_outputs(
            store_catalog__read_in(
                store__conn(store),
                "epw_output",
                "morph_id",
                morph_id
            ),
            run = run[1L],
            cases = completed
        )
        outputs <- shift_outputs_enrich__attach_run_export_paths(
            outputs,
            run = run[1L],
            cases = completed
        )
        if (nrow(outputs)) {
            if ("output_id" %in% names(outputs)) {
                owned_ids <- c(
                    owned_ids,
                    state__chr_nonempty(outputs[["output_id"]])
                )
            }
            if ("export_path" %in% names(outputs)) {
                owned <- c(
                    owned,
                    state__chr_nonempty(outputs[["export_path"]])
                )
            }
            if ("path" %in% names(outputs)) {
                int_rel <- state__chr_nonempty(outputs[["path"]])
                if (length(int_rel)) {
                    owned <- c(
                        owned,
                        vapply(
                            int_rel,
                            store_abs_path,
                            character(1L),
                            root = store$path,
                            USE.NAMES = FALSE
                        )
                    )
                }
            }
        }
    }
    owned <- state__chr_nonempty(owned)
    owned_ids <- collapse::funique(state__chr_nonempty(owned_ids), sort = FALSE)
    paths <- if (length(owned)) {
        collapse::funique(
            normalizePath(path.expand(owned), winslash = "/", mustWork = FALSE),
            sort = FALSE
        )
    } else {
        character()
    }
    list(paths = paths, output_ids = owned_ids)
}
# }}}

# Return all normalized disk EPW paths owned by completed cases of a run.
# shift_run__owned_output_paths {{{
shift_run__owned_output_paths <- function(store, run_id) {
    shift_run__owned_outputs(store, run_id)$paths
}
# }}}

# Return all persisted output_id values owned by completed cases of a run.
# shift_run__owned_output_ids {{{
shift_run__owned_output_ids <- function(store, run_id) {
    shift_run__owned_outputs(store, run_id)$output_ids
}
# }}}

# Reset only saved extraction plans whose Parquet artifacts are missing, pruned,
# or fail integrity validation so recovery re-extracts damaged partitions
# while reusing intact historical and future plans offline.
# shift_run__reset_invalid_extract_plans {{{
shift_run__reset_invalid_extract_plans <- function(store, run_ids) {
    run_ids <- collapse::funique(state__chr_nonempty(run_ids), sort = FALSE)
    if (!length(run_ids)) {
        return(invisible(character()))
    }
    conn <- store__conn(store)
    runs <- store_catalog__read_in(conn, "shift_run", "run_id", run_ids)
    if (!nrow(runs)) {
        return(invisible(character()))
    }
    all_ids <- collapse::funique(
        unlist(
            lapply(seq_len(nrow(runs)), function(i) {
                c(
                    shift_run__decode_id_json(runs[["plan_ids_json"]][[i]]),
                    shift_run__decode_id_json(
                        runs[["reference_plan_ids_json"]][[i]]
                    )
                )
            }),
            use.names = FALSE
        ),
        sort = FALSE
    )
    if (!length(all_ids)) {
        return(invisible(character()))
    }
    plans <- store_catalog__read_in(conn, "extraction_plan", "plan_id", all_ids)
    done_ids <- if (nrow(plans) && "status" %in% names(plans)) {
        state__chr_nonempty(plans[["plan_id"]][plans[["status"]] == "done"])
    } else {
        character()
    }
    if (!length(done_ids)) {
        return(invisible(character()))
    }
    res <- store_catalog__read_in(
        conn,
        "extraction_result",
        "plan_id",
        done_ids
    )
    res <- store_catalog__normalize_storage_state(
        res,
        default_state = "internal",
        include_export = FALSE
    )
    bad_plan_ids <- setdiff(done_ids, state__chr_nonempty(res[["plan_id"]]))
    abs_p <- character(nrow(res))
    if (nrow(res)) {
        rel_p <- as.character(res[["output_path"]])
        has_rel <- !is.na(rel_p) & nzchar(rel_p)
        if (any(has_rel)) {
            abs_p[has_rel] <- vapply(
                rel_p[has_rel],
                store_abs_path,
                character(1L),
                root = store$path,
                USE.NAMES = FALSE
            )
        }
        file_ok <- has_rel &
            nzchar(abs_p) &
            file.exists(abs_p) &
            !dir.exists(abs_p)
        art_col <- as.character(res[["artifact_id"]])
        art_ids <- collapse::funique(state__chr_nonempty(art_col), sort = FALSE)
        existing_arts <- if (length(art_ids)) {
            store_catalog__read_in(conn, "artifact", "artifact_id", art_ids)
        } else {
            data.table::data.table()
        }
        val <- if (nrow(existing_arts)) {
            store$validate(
                artifact_id = state__chr_nonempty(
                    existing_arts[["artifact_id"]]
                )
            )
        } else {
            NULL
        }
        art_ok <- rep.int(FALSE, nrow(res))
        if (!is.null(val) && nrow(val)) {
            idx_v <- match(art_col, val[["artifact_id"]])
            has_v <- !is.na(idx_v)
            art_ok[has_v] <- (val[["exists"]][idx_v[has_v]] %in% TRUE) &
                (val[["checksum_ok"]][idx_v[has_v]] %in% TRUE) &
                (val[["size_ok"]][idx_v[has_v]] %in% TRUE) &
                (val[["status"]][idx_v[has_v]] != "pruned")
        }
        row_bad <- (res[["storage_state"]] == "pruned") |
            !has_rel |
            !file_ok |
            is.na(art_col) |
            !nzchar(art_col) |
            !art_ok
        if (any(row_bad)) {
            bad_plan_ids <- collapse::funique(
                c(bad_plan_ids, state__chr_nonempty(res[["plan_id"]][row_bad])),
                sort = FALSE
            )
        }
    }
    if (!length(bad_plan_ids)) {
        return(invisible(character()))
    }
    if (nrow(res)) {
        imported_art_ids <- store_exchange__imported_artifact_ids(
            existing_arts
        )
        bad_mask <- res[["plan_id"]] %in% bad_plan_ids
        own_bad <- bad_mask &
            !(as.character(res[["artifact_id"]]) %in% imported_art_ids)
        bad_paths <- state__chr_nonempty(abs_p[own_bad])
        if (length(bad_paths)) {
            bad_paths <- collapse::funique(bad_paths, sort = FALSE)
            extracts_root <- file.path(store$path, "extracts")
            owned_in_store <- shift_prune__path_in_subtree(
                bad_paths,
                extracts_root,
                store_path = store$path,
                expected_rel = "extracts"
            )
            bad_paths <- bad_paths[owned_in_store]
            if (length(bad_paths)) {
                all_ext <- data.table::as.data.table(ddb_read_table(
                    conn,
                    "extraction_result"
                ))
                all_ext <- store_catalog__normalize_storage_state(
                    all_ext,
                    default_state = "internal",
                    include_export = FALSE
                )
                other_ext <- all_ext[
                    all_ext[["storage_state"]] != "pruned" &
                        !(all_ext[["plan_id"]] %in% bad_plan_ids)
                ]
                other_norm <- character()
                if (nrow(other_ext)) {
                    other_rel <- state__chr_nonempty(other_ext[["output_path"]])
                    if (length(other_rel)) {
                        other_abs <- vapply(
                            collapse::funique(other_rel, sort = FALSE),
                            store_abs_path,
                            character(1L),
                            root = store$path,
                            USE.NAMES = FALSE
                        )
                        other_norm <- normalizePath(
                            other_abs,
                            winslash = "/",
                            mustWork = FALSE
                        )
                    }
                }
                bad_norm <- normalizePath(
                    bad_paths,
                    winslash = "/",
                    mustWork = FALSE
                )
                bad_paths <- bad_paths[!(bad_norm %in% other_norm)]
            }
            for (bp in bad_paths) {
                if (file.exists(bp) && !dir.exists(bp)) {
                    unlink(bp, force = TRUE, expand = FALSE)
                }
            }
        }
    }
    store__with_store_lock(store, {
        store__delete_by_key(
            store,
            "extraction_result",
            "plan_id",
            bad_plan_ids
        )
        sql <- sprintf(
            "UPDATE extraction_plan SET status = 'pending', updated_at = %s WHERE plan_id IN (%s)",
            ddb_literal(conn, state__now_utc()),
            paste(ddb_literal(conn, bad_plan_ids), collapse = ",")
        )
        ddb_exec(conn, sql)
    })
    invisible(bad_plan_ids)
}
# }}}

# Verify that a completed run still owns every required EPW and exported file.
# A terminal database status alone is insufficient after files have been moved
# or manually removed from either the store or the delivery directory.
# shift_run__run_artifacts_complete {{{
shift_run__run_artifacts_complete <- function(store, run_id) {
    run <- shift_run_store__read_run(store, run_id)
    run <- run[run[["status"]] == "completed"]
    if (nrow(run) != 1L) {
        return(FALSE)
    }

    cases <- shift_run_store__cases_read(store, run_id)
    required <- cases[cases[["required"]] %in% TRUE]
    if (
        !nrow(required) ||
            any(
                is.na(required[["status"]]) |
                    required[["status"]] != "completed"
            )
    ) {
        return(FALSE)
    }

    has_json <- if ("exports_json" %in% names(required)) {
        ej <- as.character(required[["exports_json"]])
        !is.na(ej) & nzchar(ej)
    } else {
        rep.int(FALSE, nrow(required))
    }
    if (
        any(!has_json) &&
            (anyNA(required[["output_id"]][!has_json]) ||
                any(!nzchar(required[["output_id"]][!has_json])))
    ) {
        return(FALSE)
    }

    morph_id <- state__chr1(run[["morph_id"]][[1L]])
    if (is.na(morph_id) || !nzchar(morph_id)) {
        return(FALSE)
    }
    all_outputs <- morph_store__normalize_result_manifest(
        store_catalog__read_in(
            store__conn(store),
            "epw_output",
            "morph_id",
            morph_id
        )
    )
    decoded_by_case <- stats::setNames(
        vector("list", nrow(required)),
        seq_len(nrow(required))
    )
    req_json_ids <- character()
    if (any(has_json)) {
        json_idx <- collapse::whichv(has_json, TRUE)
        decoded <- lapply(
            as.character(required[["exports_json"]][json_idx]),
            shift_run_store__decode_case_exports
        )
        if (any(vapply(decoded, nrow, integer(1L)) == 0L)) {
            return(FALSE)
        }
        req_dt <- data.table::rbindlist(decoded, use.names = TRUE)
        if (
            !nrow(req_dt) ||
                anyNA(req_dt[["output_id"]]) ||
                any(!nzchar(req_dt[["output_id"]]))
        ) {
            return(FALSE)
        }
        req_json_paths <- state__chr_nonempty(req_dt[["export_path"]])
        if (
            length(req_json_paths) &&
                any(!file.exists(path.expand(req_json_paths)))
        ) {
            return(FALSE)
        }
        req_json_ids <- collapse::funique(
            as.character(req_dt[["output_id"]]),
            sort = FALSE
        )
        for (idx_k in seq_along(json_idx)) {
            decoded_by_case[[json_idx[[idx_k]]]] <- decoded[[idx_k]]
        }
    }

    outputs <- shift_inspect__filter_run_outputs(
        all_outputs,
        run = run,
        cases = required,
        output_ids = if (all(has_json) && length(req_json_ids)) {
            req_json_ids
        } else {
            NULL
        }
    )
    outputs <- store_catalog__normalize_storage_state(
        outputs,
        default_state = "internal",
        include_export = TRUE
    )
    if (
        !nrow(outputs) ||
            (length(req_json_ids) &&
                !all(req_json_ids %in% outputs[["output_id"]]))
    ) {
        return(FALSE)
    }

    exp_req <- required[["export_path"]]
    exp_req <- exp_req[!is.na(exp_req) & nzchar(exp_req)]
    if (length(exp_req) && any(!file.exists(path.expand(exp_req)))) {
        return(FALSE)
    }

    outputs <- morph_store__normalize_result_manifest(outputs)
    run_dir_raw <- state__nonempty_chr1(
        run[["output_dir"]][[1L]],
        default = NULL
    )
    run_spec <- shift_run_store__decode_json(
        state__nonempty_chr1(run[["spec_json"]][[1L]], default = ""),
        default = list(),
        strict = FALSE
    )
    run_layout <- if (is.list(run_spec$control)) {
        state__nonempty_chr1(
            run_spec$control$output_layout,
            default = "nested"
        )
    } else {
        "nested"
    }
    for (j in seq_len(nrow(required))) {
        req_oid <- required[["output_id"]][[j]]
        hit <- outputs[
            outputs[["source_id"]] == required[["source_id"]][[j]] &
                outputs[["experiment_id"]] ==
                    required[["experiment_id"]][[
                        j
                    ]] &
                outputs[["variant_label"]] ==
                    required[["variant_label"]][[
                        j
                    ]] &
                outputs[["period"]] == required[["period"]][[j]]
        ]
        dec_j <- decoded_by_case[[j]]
        if (!nrow(hit)) {
            return(FALSE)
        }
        if (isTRUE(has_json[[j]])) {
            if (!all(dec_j[["output_id"]] %in% hit[["output_id"]])) {
                return(FALSE)
            }
        } else if (!req_oid %in% hit[["output_id"]]) {
            return(FALSE)
        }
        expected <- collapse::na_rm(collapse::funique(
            as.integer(hit[["member_count"]]),
            sort = FALSE
        ))
        member_keys <- paste(
            hit[["output_type"]],
            hit[["sequence_id"]],
            hit[["weather_year"]],
            sep = "\r"
        )
        if (
            length(expected) != 1L ||
                nrow(hit) != expected ||
                anyDuplicated(member_keys)
        ) {
            return(FALSE)
        }
        dec_exp_map <- if (isTRUE(has_json[[j]]) && nrow(dec_j)) {
            stats::setNames(
                as.character(dec_j[["export_path"]]),
                as.character(dec_j[["output_id"]])
            )
        } else {
            character()
        }
        req_exp <- state__chr1(required[["export_path"]][[j]])
        sep_j <- if (
            nrow(hit) > 1L &&
                !is.null(run_dir_raw) &&
                !is.na(req_exp) &&
                nzchar(req_exp)
        ) {
            !identical(
                store_normalize_path(dirname(req_exp)),
                store_normalize_path(run_dir_raw)
            )
        } else {
            identical(run_layout, "nested")
        }
        for (m in seq_len(nrow(hit))) {
            row_m <- data.table::copy(hit[m])
            st_m <- state__chr1(row_m[["storage_state"]][[1L]])
            row_exp <- state__chr1(row_m[["export_path"]][[1L]])
            oid_m <- state__chr1(row_m[["output_id"]][[1L]])
            check_exp <- TRUE
            if (oid_m %in% names(dec_exp_map)) {
                dec_exp_m <- state__chr1(dec_exp_map[[oid_m]])
                if (!is.na(dec_exp_m) && nzchar(dec_exp_m)) {
                    data.table::set(
                        row_m,
                        j = "export_path",
                        value = dec_exp_m
                    )
                } else if (identical(st_m, "internal")) {
                    check_exp <- FALSE
                }
            } else if (st_m %in% c("internal", "pruned")) {
                if (nrow(hit) == 1L && !is.na(req_exp) && nzchar(req_exp)) {
                    req_norm <- store_normalize_path(req_exp)
                    row_norm <- if (!is.na(row_exp) && nzchar(row_exp)) {
                        store_normalize_path(row_exp)
                    } else {
                        NA_character_
                    }
                    if (!identical(row_norm, req_norm)) {
                        data.table::set(
                            row_m,
                            j = "export_path",
                            value = req_exp
                        )
                    }
                } else if (nrow(hit) > 1L && !is.null(run_dir_raw)) {
                    member_exp <- shift_export__export_target_path(
                        row_m,
                        dir = run_dir_raw,
                        separate = sep_j
                    )
                    data.table::set(
                        row_m,
                        j = "export_path",
                        value = member_exp
                    )
                } else if (identical(st_m, "internal")) {
                    check_exp <- FALSE
                }
            }
            if (
                !morph_store__epw_output_file_valid(
                    row_m,
                    store,
                    verify_hash = TRUE,
                    check_export = check_exp
                )
            ) {
                return(FALSE)
            }
        }
    }
    TRUE
}
# }}}

# Resolve an identical persisted task before registering another run. Complete
# runs are reusable only while their durable outputs exist; interrupted runs
# remain resumable under their original run ID and resolved input selection.
# shift_run__run_existing {{{
shift_run__run_existing <- function(plan) {
    store <- shift_run_store__open(plan, create = TRUE)
    on.exit(try(store$close(), silent = TRUE), add = TRUE)
    spec <- shift_persist__plan_spec(plan)
    spec_hashes <- state__hash(shift_persist__spec_json(spec))
    if (identical(spec$control$refresh, FALSE)) {
        # Runs written before explicit catalog refresh was introduced encode
        # the same default behavior by omitting the field altogether.
        legacy_spec <- spec
        legacy_spec$control$refresh <- NULL
        spec_hashes <- unique(c(
            spec_hashes,
            state__hash(shift_persist__spec_json(legacy_spec))
        ))
    }
    runs <- shift_run_store__find_runs_by_spec(store, "future_epw", spec_hashes)
    if (!nrow(runs)) {
        return(NULL)
    }

    complete <- runs[runs[["status"]] == "completed"]
    for (run_id in complete[["run_id"]]) {
        if (shift_run__run_artifacts_complete(store, run_id)) {
            return(shift_run_store__run_handle(store, run_id, plan = plan))
        }
    }
    resumable <- runs[!runs[["status"]] %in% "completed"]
    if (!nrow(resumable)) {
        return(NULL)
    }
    shift_run_store__run_handle(store, resumable[["run_id"]][[1L]], plan = plan)
}
# }}}

#' @rdname shift_api
#' @export
# shift_run {{{
shift_run <- function(x, background = FALSE, ui = shift_ui(), ...) {
    shift_stage__assert_stage(x)
    if (S7::S7_inherits(x, ShiftBatch)) {
        return(shift_batch__run(
            x,
            background = background,
            ui = ui
        ))
    }
    shift_run__run_one(x, background = background, ui = ui, ...)
}
# }}}

# Execute one plan, optionally owned by a shared batch coordinator.
# shift_run__run_one {{{
shift_run__run_one <- function(
    x,
    background = FALSE,
    ui = shift_ui(),
    execution = NULL,
    ...
) {
    if (!S7::S7_inherits(x, ShiftPlan)) {
        cli::cli_abort(
            "{.fn shift_run} expects a {.cls ShiftPlan} or {.cls ShiftBatch}."
        )
    }
    checkmate::assert_flag(background)
    if (!S7::S7_inherits(ui, ShiftUiOptions)) {
        cli::cli_abort("`ui` must be created by {.fn shift_ui}.")
    }
    if (isTRUE(background)) {
        shift_job__validate_background_plan(x)
    }
    control <- x@meta$control
    if (
        isTRUE(control@resume) &&
            !isTRUE(control@overwrite) &&
            !isTRUE(control@refresh)
    ) {
        existing <- shift_run__run_existing(x)
        if (!is.null(existing)) {
            status <- shift_status(existing, refresh = FALSE)
            if (status %in% c("completed", STATE_ACTIVE_STATUSES)) {
                repro_future__maybe_auto_write_lock(
                    existing,
                    write_lock = isTRUE(control@write_lock) &&
                        is.null(x@meta$shared_inputs),
                    dir = state__coalesce(
                        state__nonempty_chr1(
                            x@meta$epw$export_dir,
                            default = NULL
                        ),
                        existing@store_path
                    ),
                    background = background,
                    execution = execution
                )
                return(existing)
            }
            if (
                isTRUE(control@write_lock) &&
                    is.null(x@meta$shared_inputs) &&
                    (is.null(execution) || is.null(execution$owner)) &&
                    !isTRUE(existing@meta$run$write_lock[[1L]])
            ) {
                shift_run_store__with_store(
                    existing,
                    function(run_store) {
                        shift_run_store__run_update(
                            run_store,
                            existing@ids$run_id,
                            write_lock = TRUE
                        )
                    }
                )
            }
            return(shift_job__resume_one(
                existing,
                background = background,
                ui = ui,
                execution = execution
            ))
        }
    }
    run_id <- shift_run_store__run_register(x)
    local({
        store <- shift_run_store__open(x, create = TRUE)
        on.exit(try(store$close(), silent = TRUE), add = TRUE)
        shift_run__start_plan(x, store, run_id, background, ui, execution, ...)
    })
}
# }}}

# Register and execute one plan attempt for both initial runs and recovery.
# Public dispatchers retain their return types; a batch supplies only its owner.
# shift_run__start_plan {{{
shift_run__start_plan <- function(
    plan,
    store,
    run_id,
    background,
    ui,
    execution = NULL,
    ...
) {
    job <- shift_run_store__job_create(
        store,
        run_id,
        mode = if (background) "process" else "foreground",
        ui = ui
    )
    context <- shift_execution__context(store$path, job, store, execution)
    reporter <- shift_reporter__reporter(
        ui,
        store = store,
        run_id = run_id,
        job_id = context$id,
        background = background,
        execution = context
    )
    on.exit(reporter$close(), add = TRUE)
    reporter$run_started(plan, run_id, background = background)
    shift_batch_execution__register_child(store, run_id, execution)
    if (background) {
        # Capture the handle before releasing DuckDB; reopening it after launch
        # would race the detached worker's exclusive process lock.
        handle <- shift_run_store__run_handle(store, run_id)
        store_path <- store$path
        store$close()
        shift_job__launch_job(
            store_path,
            run_id,
            context$id,
            job$log_path[[1L]]
        )
        return(handle)
    }
    shift_execution__run(
        context,
        shift_run__plan_run(
            plan,
            run_id = run_id,
            job_id = context$id,
            reporter = reporter,
            ...
        )
    )
}
# }}}

# Persist a Dataset result outside the relational File catalog. The JSON keeps
# the original EsgResultDataset contract intact while the lightweight stage
# provides stable run/step recovery coordinates.
# shift_run__datasets_stage {{{
shift_run__datasets_stage <- function(result, request, store) {
    if (!inherits(result, "EsgResultDataset")) {
        cli::cli_abort(
            "A Dataset task must return an {.cls EsgResultDataset} object."
        )
    }
    if (!S7::S7_inherits(request, ShiftRequest)) {
        cli::cli_abort(
            "A Dataset task must retain its originating {.cls ShiftRequest}."
        )
    }
    result_state <- query_result__state(result)
    payload <- list(
        index_node = result_state$index_node,
        parameter = result_state$parameter$serialize(null = TRUE),
        records = result$to_data_table()
    )
    result_id <- state__hash(payload)
    path <- file.path(
        store$path,
        "queries",
        sprintf("datasets-%s.json", result_id)
    )
    result$save(path)
    artifact_id <- store$register_artifact(
        kind = "query",
        path = path,
        role = "input",
        project = "CMIP6",
        metadata = list(result_type = "Dataset")
    )
    shift_stage__new(
        ShiftDatasets,
        "datasets",
        store_path = store$path,
        ids = list(result_id = result_id, artifact_id = artifact_id),
        meta = list(
            request = request,
            dataset_count = result$count(),
            result_path = store_rel_path(path, root = store$path),
            datasets = result
        )
    )
}
# }}}

# Load the persisted Dataset result when the live R6 object is no longer
# available, for example after shift_inspect__result() reconstructs a previous run.
# shift_run__datasets_result {{{
shift_run__datasets_result <- function(x) {
    if (!S7::S7_inherits(x, ShiftDatasets)) {
        cli::cli_abort("`x` must be an internal Dataset catalog stage.")
    }
    live <- x@meta$datasets
    if (inherits(live, "EsgResultDataset")) {
        return(live)
    }
    path <- store_abs_path(x@meta$result_path, root = x@store_path)
    if (!file.exists(path)) {
        cli::cli_abort(c(
            "The persisted Dataset result is unavailable.",
            "x" = "Missing file: {.path {path}}"
        ))
    }
    esg_result("dataset")$load(path)
}
# }}}

# Carry run coordinates on the returned R6 result without changing its class or
# method surface. shift_run_get() uses these attributes as a convenience only;
# the store remains authoritative.
# shift_run__datasets_attach_run {{{
shift_run__datasets_attach_run <- function(result, stage) {
    attr(result, "epwshiftr.run_id") <- state__chr1(stage@ids$run_id)
    attr(result, "epwshiftr.step_id") <- state__chr1(stage@ids$step_id)
    attr(result, "epwshiftr.store") <- stage@store_path
    result
}
# }}}

# Return the public EsgResultDataset with run coordinates attached when a stage
# wraps an internal ShiftDatasets envelope; pass other stages through unchanged.
# shift_run__datasets_unwrap {{{
shift_run__datasets_unwrap <- function(stage) {
    if (S7::S7_inherits(stage, ShiftDatasets)) {
        return(shift_run__datasets_attach_run(
            shift_run__datasets_result(stage),
            stage
        ))
    }
    stage
}
# }}}

#' @keywords internal
#' @noRd
# shift_datasets {{{
shift_datasets <- function(
    x,
    all = TRUE,
    limit = FALSE,
    store = NULL,
    ui = shift_ui()
) {
    shift_stage__assert_stage(x)
    checkmate::assert_flag(all)

    if (S7::S7_inherits(x, ShiftRequest)) {
        reporter <- shift_run__current_reporter()
        if (is.null(reporter)) {
            stage <- shift_run__task_execute(
                "datasets",
                x,
                store = store,
                ui = ui,
                spec = list(all = all, limit = limit),
                auto_complete = TRUE,
                code = function(reporter, task_store) {
                    result <- shift_run__with_reporter(
                        reporter,
                        shift_datasets(
                            x,
                            all = all,
                            limit = limit,
                            store = task_store
                        )
                    )
                    shift_run__datasets_stage(result, x, task_store)
                }
            )
            return(shift_run__datasets_unwrap(stage))
        }

        query <- shift_resolve__as_query(x)
        node <- query$index_node()
        unit_total <- shift_run__catalog_unit_total()
        reporter$unit_started(
            "Querying Dataset catalog",
            current = 1L,
            total = unit_total,
            details = list(
                unit_type = "catalog",
                catalog_role = "Dataset",
                node = node
            )
        )
        result <- shift_resolve__with_query_reporter(
            reporter,
            query,
            "Dataset",
            query$collect(
                type = "Dataset",
                all = all,
                limit = limit,
                progress = FALSE
            )
        )
        reporter$unit_completed(
            sprintf("Indexed %d Dataset catalog records", result$count()),
            current = 1L,
            total = unit_total,
            details = list(
                unit_type = "catalog",
                catalog_role = "Dataset",
                node = node,
                records = result$count()
            )
        )
        return(result)
    }

    if (S7::S7_inherits(x, ShiftDatasets)) {
        return(shift_run__datasets_result(x))
    }

    files <- shift_stage__nested(x, list(ShiftFiles))
    if (!is.null(files) && !is.null(files@meta$datasets)) {
        return(files@meta$datasets)
    }

    request <- shift_stage__root(x)
    if (!is.null(request)) {
        return(shift_datasets(
            request,
            all = all,
            limit = limit,
            store = store,
            ui = ui
        ))
    }

    cli::cli_abort("No Dataset result is available for this shift stage.")
}
# }}}

# workflow methods
# S7::method(shift_collect, ShiftRequest) {{{
S7::method(shift_collect, ShiftRequest) <- function(
    x,
    store = NULL,
    fields = "*",
    all = TRUE,
    limit = FALSE,
    label = NULL,
    ui = shift_ui(),
    ...
) {
    reporter <- shift_run__current_reporter()
    dots <- list(...)
    if ("progress" %in% names(dots)) {
        cli::cli_abort(c(
            "{.fn shift_collect} no longer accepts a logical `progress` argument.",
            "i" = "Use `ui = shift_ui(progress = ...)`; low-level {.cls EsgQuery} collection still accepts native progress controls."
        ))
    }
    checkmate::assert_character(
        fields,
        any.missing = FALSE,
        min.len = 1L,
        null.ok = TRUE
    )
    checkmate::assert_flag(all)
    checkmate::assert_string(label, null.ok = TRUE)
    if (is.null(store)) {
        cli::cli_abort("`store` is required for {.fn shift_collect}.")
    }
    store <- shift_inspect__store(store, create = TRUE)
    datasets <- shift_run__with_catalog_unit_total(
        2L,
        shift_datasets(x, all = all, limit = limit, store = store)
    )
    node <- query_result__state(datasets)$index_node
    if (!is.null(reporter)) {
        reporter$unit_started(
            "Querying File catalog",
            current = 2L,
            total = 2L,
            details = list(
                unit_type = "catalog",
                catalog_role = "File",
                node = node
            )
        )
    }
    files <- shift_resolve__with_query_reporter(
        reporter,
        datasets,
        "File",
        do.call(
            datasets$collect,
            c(
                list(
                    type = "File",
                    fields = fields,
                    all = TRUE,
                    limit = NULL,
                    progress = FALSE
                ),
                dots
            )
        )
    )

    file_time <- shift_stage__coalesce(x@meta$options$file_time, x@meta$time)
    if (
        !is.null(file_time) &&
            !identical(x@meta$options$time_filter_method, "metadata")
    ) {
        time <- as.character(file_time)
        method <- shift_stage__coalesce(
            x@meta$options$time_filter_method,
            "drs"
        )
        if (length(time) == 1L) {
            files <- files$filter_time(time[[1L]], time[[1L]], method = method)
        } else {
            files <- files$filter_time(time[[1L]], time[[2L]], method = method)
        }
    }
    cmip6_pin <- shift_run__scope_get("cmip6_pin")
    if (!is.null(cmip6_pin)) {
        pin_scope <- compact_list(list(
            experiment_id = x@meta$experiment,
            variable_id = x@meta$variables,
            source_id = x@meta$source,
            variant_label = x@meta$variant,
            table_id = x@meta$filters$table_id,
            grid_label = x@meta$filters$grid_label,
            frequency = if (!is.null(x@meta$frequency)) {
                unique(unname(as.character(x@meta$frequency)))
            } else {
                NULL
            }
        ))
        files <- repro_replay__pin_esg_result(
            files,
            cmip6_pin,
            scope_filters = pin_scope
        )
    }
    query_id <- store$add_files(files, label = label)
    file_dt <- files$to_data_table()
    variables <- if ("variable_id" %in% names(file_dt)) {
        unique(file_dt$variable_id)
    } else {
        character()
    }
    variables <- variables[!is.na(variables) & nzchar(variables)]

    if (!is.null(reporter)) {
        size <- if ("size" %in% names(file_dt)) {
            sum(suppressWarnings(as.numeric(file_dt$size)), na.rm = TRUE)
        } else {
            NA_real_
        }
        reporter$unit_completed(
            sprintf("Indexed %d File catalog records", files$count()),
            current = 2L,
            total = 2L,
            details = list(
                unit_type = "catalog",
                catalog_role = "File",
                node = node,
                records = files$count(),
                bytes_total = size
            )
        )
    }

    shift_stage__new(
        ShiftFiles,
        "files",
        store_path = store$path,
        ids = list(query_id = query_id),
        meta = list(
            request = x,
            dataset_count = datasets$count(),
            datasets = datasets,
            file_count = files$count(),
            variables = variables,
            fields = fields,
            # Keep the provider response field set with the stage so its
            # persisted receipt can reproduce EsgResultFile's established
            # summary without loading the complete saved result.
            result_fields = files$fields
        )
    )
}
# }}}

# Summarize downloader task state into workflow-specific byte and file metrics.
# shift_run__download_metrics {{{
shift_run__download_metrics <- function(
    downloader,
    session_id,
    variables = 0L
) {
    tasks <- tryCatch(
        downloader$tasks(session_id = session_id),
        error = function(e) data.frame()
    )
    total <- nrow(tasks)
    completed <- if (total) sum(tasks$status %in% c("done", "skipped")) else 0L
    failed <- if (total) {
        sum(tasks$status %in% STATE_DOWNLOAD_RETRYABLE_STATUSES)
    } else {
        0L
    }
    bytes_done <- if (total && "bytes_done" %in% names(tasks)) {
        sum(suppressWarnings(as.numeric(tasks$bytes_done)), na.rm = TRUE)
    } else {
        0
    }
    sizes <- if (total && "size" %in% names(tasks)) {
        suppressWarnings(as.numeric(tasks$size))
    } else {
        numeric()
    }
    bytes_total <- if (length(sizes) && all(is.finite(sizes) & sizes >= 0)) {
        sum(sizes)
    } else {
        NA_real_
    }
    active <- if (total) tasks$status %in% "downloading" else logical()
    speeds <- if (any(active) && "speed_bps" %in% names(tasks)) {
        suppressWarnings(as.numeric(tasks$speed_bps[active]))
    } else {
        numeric()
    }
    speed_bps <- if (length(speeds) && any(is.finite(speeds) & speeds > 0)) {
        sum(speeds[is.finite(speeds) & speeds > 0])
    } else {
        NA_real_
    }
    eta_seconds <- if (
        is.finite(bytes_total) && is.finite(speed_bps) && speed_bps > 0
    ) {
        max(0, bytes_total - bytes_done) / speed_bps
    } else {
        NA_real_
    }
    active_files <- if (any(active)) {
        column <- if ("filename" %in% names(tasks)) {
            tasks$filename
        } else if ("target_path" %in% names(tasks)) {
            basename(tasks$target_path)
        } else {
            rep(NA_character_, total)
        }
        values <- basename(as.character(column[active]))
        unique(values[!is.na(values) & nzchar(values)])
    } else {
        character()
    }
    list(
        current = completed,
        total = total,
        failed = failed,
        bytes_done = bytes_done,
        bytes_total = bytes_total,
        speed_bps = speed_bps,
        eta_seconds = eta_seconds,
        active_task_count = sum(active),
        active_files = active_files,
        variables = as.integer(variables)
    )
}
# }}}

# Format one task-specific download status shared by progress, completion, and
# persisted workflow events.
# shift_run__download_label {{{
shift_run__download_label <- function(role, metrics, active = NULL) {
    label <- sprintf(
        "%s download \u00b7 %d/%d files \u00b7 %s/%s \u00b7 %d variables",
        role,
        metrics$current,
        metrics$total,
        shift_ui_view__ui_bytes(metrics$bytes_done),
        shift_ui_view__ui_bytes(metrics$bytes_total),
        metrics$variables
    )
    if (is.finite(metrics$speed_bps) && metrics$speed_bps > 0) {
        label <- paste0(
            label,
            " \u00b7 ",
            shift_ui_view__ui_bytes(metrics$speed_bps),
            "/s"
        )
    }
    if (is.finite(metrics$eta_seconds)) {
        label <- paste0(
            label,
            " \u00b7 ETA ",
            shift_ui_view__format_elapsed(metrics$eta_seconds)
        )
    }
    if (
        !is.null(active) && length(active) && !is.na(active) && nzchar(active)
    ) {
        paste0(label, " \u00b7 ", basename(active))
    } else {
        label
    }
}
# }}}

# Bridge downloader callbacks into the workflow reporter. Progress callbacks
# are throttled by ShiftReporter while task/fallback milestones remain durable.
# shift_run__download_reporter_bind {{{
shift_run__download_reporter_bind <- function(
    downloader,
    reporter,
    role,
    variables = 0L,
    nested = FALSE
) {
    checkmate::assert_flag(nested)
    tokens <- character()
    callback <- function(event, dl) {
        metrics <- shift_run__download_metrics(
            dl,
            event$session_id,
            variables = variables
        )
        active <- if (length(metrics$active_files)) {
            paste(utils::head(metrics$active_files, 2L), collapse = " + ")
        } else {
            shift_stage__coalesce(event$filename, event$target_path)
        }
        label <- shift_run__download_label(
            role,
            metrics,
            active = if (shift_ui__ui_at_least(reporter$ui(), "detail")) {
                active
            } else {
                NULL
            }
        )
        details <- list(
            unit_type = "download_session",
            catalog_role = role,
            current = metrics$current,
            total = metrics$total,
            bytes_done = metrics$bytes_done,
            bytes_total = metrics$bytes_total,
            speed_bps = metrics$speed_bps,
            eta_seconds = metrics$eta_seconds,
            active_task_count = metrics$active_task_count,
            active_files = utils::head(metrics$active_files, 2L),
            variables = metrics$variables,
            data_node = event$data_node,
            access_method = "HTTPServer"
        )
        switch(
            event$event,
            session_start = if (isTRUE(nested)) {
                reporter$unit_updated(
                    label,
                    current = metrics$current,
                    total = metrics$total,
                    details = details
                )
            } else {
                reporter$unit_started(
                    label,
                    current = metrics$current,
                    total = metrics$total,
                    details = details
                )
            },
            task_start = reporter$unit_updated(
                label,
                current = metrics$current,
                total = metrics$total,
                details = details
            ),
            task_progress = reporter$heartbeat(label, details = details),
            candidate_error = reporter$notice(
                sprintf(
                    "%s download \u00b7 %s unavailable \u00b7 %s",
                    role,
                    shift_stage__coalesce(event$data_node, "candidate"),
                    term__error_summary(event$error)
                ),
                outcome = "fallback",
                details = details
            ),
            task_done = reporter$unit_updated(
                label,
                current = metrics$current,
                total = metrics$total,
                details = details
            ),
            task_error = reporter$unit_updated(
                label,
                current = metrics$current,
                total = metrics$total,
                details = utils::modifyList(
                    details,
                    list(outcome = "failed", error = event$error)
                )
            ),
            task_cancelled = reporter$unit_updated(
                label,
                current = metrics$current,
                total = metrics$total,
                details = utils::modifyList(
                    details,
                    list(outcome = "cancelled", error = event$error)
                )
            ),
            session_done = if (isTRUE(nested)) {
                reporter$unit_updated(
                    label,
                    current = metrics$current,
                    total = metrics$total,
                    details = utils::modifyList(
                        details,
                        list(
                            outcome = if (metrics$failed) {
                                "failed"
                            } else {
                                "completed"
                            }
                        )
                    )
                )
            } else {
                reporter$unit_completed(
                    label,
                    current = metrics$current,
                    total = metrics$total,
                    outcome = if (metrics$failed) "failed" else "completed",
                    details = details
                )
            }
        )
        invisible(TRUE)
    }
    for (event in DOWNLOADER_CALLBACK_EVENTS) {
        tokens <- c(tokens, downloader$on(event, callback))
    }
    function() {
        for (token in tokens) {
            try(downloader$off(token), silent = TRUE)
        }
        invisible(NULL)
    }
}
# }}}

# S7::method(shift_download, ShiftFiles) {{{
S7::method(shift_download, ShiftFiles) <- function(
    x,
    downloader = NULL,
    run = TRUE,
    background = FALSE,
    resume = TRUE,
    overwrite = FALSE,
    session_label = NULL,
    ui = shift_ui(),
    ...
) {
    reporter <- shift_run__current_reporter()
    checkmate::assert_flag(run)
    checkmate::assert_flag(background)
    checkmate::assert_flag(resume)
    checkmate::assert_flag(overwrite)

    store <- shift_inspect__store(x)
    on.exit(try(store$close(), silent = TRUE), add = TRUE)
    if (is.null(downloader)) {
        downloader <- if (isTRUE(run)) {
            store$downloader()
        } else {
            store$downloader(workers = 0L)
        }
    }
    cleanup <- NULL
    if (!is.null(reporter)) {
        role <- shift_stage__coalesce(session_label, "CMIP6")
        cleanup <- shift_run__download_reporter_bind(
            downloader,
            reporter,
            role = role,
            variables = length(x@meta$variables)
        )
        on.exit(cleanup(), add = TRUE)
    }
    dots <- list(...)
    if (!is.null(reporter)) {
        # The workflow renderer owns progress; native downloader bars would
        # create a second, competing live region.
        dots$progress <- FALSE
    }
    session_id <- state__chr1(x@ids$session_id)
    continuing <- !is.na(session_id) && nzchar(session_id)
    if (continuing) {
        sessions <- downloader$sessions()
        if (!session_id %in% sessions$session_id) {
            cli::cli_abort(
                "Saved download session {.val {session_id}} is missing."
            )
        }
        session <- session_id
    } else {
        # Persist the queue identity before any network transfer can be killed.
        # The same public store planner still owns candidate selection.
        session <- do.call(
            store$download_files,
            c(
                list(
                    query_id = x@ids$query_id,
                    downloader = downloader,
                    run = FALSE,
                    background = background,
                    resume = resume,
                    overwrite = overwrite,
                    session_label = session_label
                ),
                dots
            )
        )
    }
    session_id <- if (is.character(session) && length(session) == 1L) {
        session
    } else if (is.data.frame(session) && "session_id" %in% names(session)) {
        session$session_id[[1L]]
    } else {
        NA_character_
    }
    if (!is.na(session_id) && nzchar(session_id)) {
        checkpoint <- shift_stage__new(
            ShiftDownload,
            "download",
            store_path = x@store_path,
            ids = utils::modifyList(x@ids, list(session_id = session_id)),
            meta = list(files = x, session = session_id)
        )
        # Composite workflows can own a reporter without a standalone step.
        # Only the actual download step receives this restart checkpoint.
        step_id <- if (is.null(reporter)) NULL else reporter$step_id()
        if (!is.null(step_id) && !is.na(step_id) && nzchar(step_id)) {
            step <- shift_run_store__step_read(store, step_id)
            if (nrow(step) && identical(step$task[[1L]], "download")) {
                # A hard interruption can leave this as the final stage record;
                # attribute it to this download, not the upstream collection.
                checkpoint@ids <- utils::modifyList(
                    checkpoint@ids,
                    list(run_id = step$run_id[[1L]], step_id = step_id)
                )
                shift_run_store__step_update(
                    store,
                    step_id,
                    output_stage_json = shift_persist__spec_json(
                        shift_persist__stage_ref(checkpoint)
                    )
                )
            }
        }
        if (isTRUE(run)) {
            if (isTRUE(background)) {
                session <- downloader$start(
                    session_id = session_id,
                    overwrite = overwrite,
                    resume = resume,
                    mode = shift_stage__coalesce(dots$mode, "process"),
                    store_path = store$path
                )
            } else {
                transfer <- if (continuing) {
                    downloader$resume
                } else {
                    downloader$run
                }
                transfer(
                    session_id = session_id,
                    progress = shift_stage__coalesce(dots$progress, TRUE),
                    overwrite = overwrite,
                    resume = resume
                )
                store$sync_downloads(downloader)
            }
        }
    }
    diagnostics <- shift_check(
        shift_stage__new(
            ShiftDownload,
            "download",
            store_path = x@store_path,
            ids = utils::modifyList(x@ids, list(session_id = session_id)),
            meta = list(files = x, session = session)
        )
    )

    shift_stage__new(
        ShiftDownload,
        "download",
        store_path = x@store_path,
        ids = utils::modifyList(x@ids, list(session_id = session_id)),
        meta = list(files = x, session = session),
        diagnostics = diagnostics
    )
}
# }}}

# shift_run__extract_stage {{{
shift_run__extract_stage <- function(
    x,
    upstream_name,
    sites = NULL,
    periods = NULL,
    variables = NULL,
    time = NULL,
    filters = list(),
    extraction_method = "nearest",
    fallback = c("auto", "error"),
    overwrite = FALSE,
    resume = TRUE,
    store = NULL,
    reporter = NULL
) {
    checkmate::assert_choice(upstream_name, c("files", "download"))
    site <- if (S7::S7_inherits(sites, ShiftSite)) {
        sites
    } else if (S7::S7_inherits(sites, ShiftSites) && length(sites) == 1L) {
        sites[[1L]]
    } else if (
        is.list(sites) &&
            length(sites) == 1L &&
            S7::S7_inherits(sites[[1L]], ShiftSite)
    ) {
        sites[[1L]]
    } else {
        cli::cli_abort(
            "`sites` must be a {.cls ShiftSite} created by {.fn shift_site}."
        )
    }
    periods <- shift_spec__periods_from_input(periods)
    checkmate::assert_list(filters, names = "unique")
    extraction_method <- match.arg(extraction_method, ESG_GRID_METHOD_CHOICES)
    checkmate::assert_flag(overwrite)
    checkmate::assert_flag(resume)
    fallback <- match.arg(fallback)

    # Reuse an already-open store passed by the top-level task boundary, or
    # open the stage's own store_path when store = NULL.
    if (is.null(store)) {
        store <- shift_inspect__store(x)
        on.exit(try(store$close(), silent = TRUE), add = TRUE)
    } else {
        own_store <- !inherits(store, "EsgStore")
        store <- shift_inspect__store(store, create = FALSE)
        if (isTRUE(own_store)) {
            on.exit(try(store$close(), silent = TRUE), add = TRUE)
        }
    }
    ids <- shift_inspect__ids(x)
    variables <- shift_stage__coalesce(variables, shift_stage__variables(x))
    time <- shift_spec__time_window(shift_stage__coalesce(
        time,
        shift_spec__periods_time(periods)
    ))

    plan <- store$plan_region(
        query_id = ids$query_id,
        lon = site@lon,
        lat = site@lat,
        time = time,
        site_id = site@id,
        variable_id = variables,
        filters = filters,
        method = extraction_method
    )
    plan_id <- unique(plan$plan_id)
    processed <- store$extract(
        plan_id = plan_id,
        fallback = fallback,
        overwrite = overwrite,
        resume = resume,
        reporter = reporter
    )
    coverage <- store$coverage(plan_id = plan_id)
    diagnostics <- shift_stage__diagnostics_from_coverage(coverage)
    upstream <- stats::setNames(list(x), upstream_name)

    shift_stage__new(
        ShiftClimate,
        "climate",
        store_path = x@store_path,
        ids = utils::modifyList(ids, list(plan_id = plan_id)),
        meta = c(
            upstream,
            list(
                site = site,
                periods = data.table::as.data.table(periods),
                variables = variables,
                plan = plan,
                processed = processed,
                coverage = coverage
            )
        ),
        diagnostics = diagnostics
    )
}
# }}}

# Run pre-existing extraction plan IDs through the same durable task boundary
# used by shift_extract(). This adapter lets the CLI retain its plan/run split
# without creating a second progress or persistence implementation.
# shift_run__extract_plans_task {{{
shift_run__extract_plans_task <- function(
    store,
    plan_id,
    fallback = c("auto", "error"),
    overwrite = FALSE,
    resume = TRUE,
    ui = NULL
) {
    own_store <- !inherits(store, "EsgStore")
    store <- shift_inspect__store(store, create = FALSE)
    if (isTRUE(own_store)) {
        on.exit(try(store$close(), silent = TRUE), add = TRUE)
    }
    plan_id <- as.character(plan_id)
    checkmate::assert_character(
        plan_id,
        any.missing = FALSE,
        min.len = 1L,
        unique = TRUE
    )
    fallback <- match.arg(fallback)
    checkmate::assert_flag(overwrite)
    checkmate::assert_flag(resume)
    plans <- shift_inspect__extraction_plan(store, plan_id)
    if (!nrow(plans)) {
        cli::cli_abort("No extraction plan rows were found.")
    }
    identity <- unique(plans[, .(site_id, lon, lat, method)])
    if (nrow(identity) != 1L) {
        cli::cli_abort(
            "One extraction task cannot mix sites or extraction methods."
        )
    }
    query_id <- unique(plans$query_id)
    query_id <- query_id[!is.na(query_id) & nzchar(query_id)]
    if (!length(query_id)) {
        cli::cli_abort("Extraction plans do not contain a source query ID.")
    }
    time_start <- min(plans$time_start, na.rm = TRUE)
    time_stop <- max(plans$time_stop, na.rm = TRUE)
    years <- seq.int(
        as.integer(format(time_start, "%Y", tz = "UTC")),
        as.integer(format(time_stop, "%Y", tz = "UTC"))
    )
    periods <- epw_morph_periods(extract = years)
    site <- shift_site(
        identity$site_id[[1L]],
        identity$lon[[1L]],
        identity$lat[[1L]]
    )
    files <- shift_stage__new(
        ShiftFiles,
        "files",
        store_path = store$path,
        ids = list(query_id = query_id),
        meta = list(
            request = NULL,
            dataset_count = NA_integer_,
            file_count = nrow(shift_inspect__file_catalog(store, query_id)),
            variables = unique(plans$variable_id),
            fields = "*"
        )
    )
    spec <- shift_persist__extract_spec(list(
        sites = site,
        periods = periods,
        variables = unique(plans$variable_id),
        time = c(time_start, time_stop),
        filters = list(),
        extraction_method = identity$method[[1L]],
        fallback = fallback,
        overwrite = overwrite,
        resume = resume
    ))
    shift_run__task_execute(
        "extract",
        files,
        store = store,
        ui = ui,
        spec = spec,
        code = function(reporter, task_store) {
            processed <- task_store$extract(
                plan_id = plan_id,
                fallback = fallback,
                overwrite = overwrite,
                resume = resume,
                reporter = reporter
            )
            coverage <- task_store$coverage(plan_id = plan_id)
            shift_stage__new(
                ShiftClimate,
                "climate",
                store_path = task_store$path,
                ids = list(query_id = query_id, plan_id = plan_id),
                meta = list(
                    files = files,
                    site = site,
                    periods = periods,
                    variables = unique(plans$variable_id),
                    plan = plans,
                    processed = processed,
                    coverage = coverage
                ),
                diagnostics = shift_stage__diagnostics_from_coverage(coverage)
            )
        }
    )
}
# }}}

# S7::method(shift_extract, ShiftFiles) {{{
S7::method(shift_extract, ShiftFiles) <- function(
    x,
    sites = NULL,
    periods = NULL,
    variables = NULL,
    time = NULL,
    filters = list(),
    extraction_method = "nearest",
    fallback = c("auto", "error"),
    overwrite = FALSE,
    resume = TRUE,
    store = NULL,
    ui = shift_ui(),
    years = NULL,
    transform = NULL,
    acquisition = c("opendap", "auto", "http")
) {
    shift_run__extract_stage(
        x,
        upstream_name = "files",
        sites = sites,
        periods = periods,
        variables = variables,
        time = time,
        filters = filters,
        extraction_method = extraction_method,
        fallback = fallback,
        overwrite = overwrite,
        resume = resume,
        store = store,
        reporter = shift_run__current_reporter()
    )
}
# }}}

# S7::method(shift_extract, ShiftDownload) {{{
S7::method(shift_extract, ShiftDownload) <- function(
    x,
    sites = NULL,
    periods = NULL,
    variables = NULL,
    time = NULL,
    filters = list(),
    extraction_method = "nearest",
    fallback = c("auto", "error"),
    overwrite = FALSE,
    resume = TRUE,
    store = NULL,
    ui = shift_ui(),
    years = NULL,
    transform = NULL,
    acquisition = c("opendap", "auto", "http")
) {
    shift_run__extract_stage(
        x,
        upstream_name = "download",
        sites = sites,
        periods = periods,
        variables = variables,
        time = time,
        filters = filters,
        extraction_method = extraction_method,
        fallback = fallback,
        overwrite = overwrite,
        resume = resume,
        store = store,
        reporter = shift_run__current_reporter()
    )
}
# }}}

# Acquire and expose ERA5 reanalysis data through the unified incremental store
# as a standard ShiftClimate stage compatible with shift_data()/shift_status().
# shift_run__extract_reanalysis {{{
shift_run__extract_reanalysis <- function(
    x,
    sites = NULL,
    periods = NULL,
    variables = NULL,
    time = NULL,
    filters = list(),
    extraction_method = "nearest",
    fallback = c("auto", "error"),
    overwrite = FALSE,
    resume = TRUE,
    store = NULL,
    reporter = NULL
) {
    if (!S7::S7_inherits(x, ShiftReanalysisSpec)) {
        cli::cli_abort("`x` must be a {.cls ShiftReanalysisSpec}.")
    }
    if (!identical(x@dataset, "era5")) {
        cli::cli_abort(
            "Reanalysis dataset {.val {x@dataset}} is not available."
        )
    }
    checkmate::assert_list(filters, names = "unique")
    extraction_method <- match.arg(
        extraction_method,
        c("nearest", "idw", "bilinear", "mean")
    )
    fallback <- match.arg(fallback)
    checkmate::assert_flag(overwrite)
    checkmate::assert_flag(resume)

    sites_list <- reanalysis_store__normalize_sites(sites)
    variables <- shift_stage__coalesce(
        shift_stage__coalesce(variables, x@variables),
        REANALYSIS_STORE_DEFAULT_VARIABLES
    )
    checkmate::assert_character(
        variables,
        any.missing = FALSE,
        min.len = 1L,
        min.chars = 1L
    )
    variables <- unique(variables)
    raw_variables <- era5__source_variables(variables, x@product)

    if (!is.null(periods)) {
        periods <- shift_spec__periods_from_input(periods)
        years <- sort(unique(as.integer(periods$year)))
    } else {
        years <- sort(unique(as.integer(x@years)))
        periods <- shift_spec__periods_from_years(
            years,
            period = "observed",
            arg = "x@years"
        )
    }

    effective_source <- do.call(
        shift_era5,
        c(
            list(
                years = years,
                product = x@product,
                variables = variables,
                frequency = x@frequency,
                access = x@access
            ),
            x@options
        )
    )

    frequencies <- if (!is.null(x@frequency)) {
        supplied <- unlist(x@frequency, use.names = TRUE)
        if (is.null(names(supplied))) {
            stats::setNames(
                rep(as.character(supplied[[1L]]), length(variables)),
                variables
            )
        } else {
            missing_freq <- setdiff(variables, names(supplied))
            if (length(missing_freq)) {
                cli::cli_abort(
                    "Variable-specific ERA5 frequencies are missing {.val {missing_freq}}."
                )
            }
            as.character(supplied[variables]) |> stats::setNames(variables)
        }
    } else {
        stats::setNames(rep("hour", length(variables)), variables)
    }

    store_target <- shift_stage__coalesce(store, esg_store_dir())
    own_store <- !inherits(store_target, "EsgStore")
    store <- shift_inspect__store(store_target, create = TRUE)
    if (isTRUE(own_store)) {
        on.exit(try(store$close(), silent = TRUE), add = TRUE)
    }

    n_sites <- length(sites_list)
    site_timezones <- numeric(n_sites)
    for (s_idx in seq_len(n_sites)) {
        site <- sites_list[[s_idx]]
        tz_val <- if (!is.null(site@metadata$timezone)) {
            site@metadata$timezone
        } else if (!is.null(site@epw)) {
            era__site_timezone(site)
        } else {
            0
        }
        checkmate::assert_number(
            tz_val,
            lower = -12,
            upper = 14,
            finite = TRUE,
            .var.name = sprintf("timezone for '%s'", site@id)
        )
        site_timezones[[s_idx]] <- as.numeric(tz_val)
    }

    acquired <- reanalysis_store__acquire(
        source = effective_source,
        sites = sites_list,
        store = store,
        variables = variables,
        extraction_method = extraction_method,
        overwrite = overwrite,
        resume = resume,
        reporter = reporter,
        allow_partial = TRUE
    )

    failed_sites <- if (
        is.data.frame(acquired$failures) && nrow(acquired$failures)
    ) {
        unique(as.character(acquired$failures$site_id))
    } else {
        character()
    }
    plan_id_list <- vector("list", n_sites)
    query_ids <- character(n_sites)
    diagnostics_list <- vector("list", n_sites)

    for (s_idx in seq_len(n_sites)) {
        site <- sites_list[[s_idx]]
        if (site@id %in% failed_sites) {
            next
        }
        timezone <- site_timezones[[s_idx]]
        identities <- reanalysis__identities(
            effective_source,
            site,
            variables,
            frequencies,
            acquired$access,
            timezone = timezone,
            extraction_method = extraction_method
        )
        query_ids[[s_idx]] <- identities$query_id
        if (isTRUE(resume) && !isTRUE(overwrite)) {
            existing <- reanalysis__existing_climate(
                store = store,
                spec = effective_source,
                site = site,
                periods = periods,
                variables = variables,
                frequencies = frequencies,
                access = acquired$access,
                identities = identities
            )
            if (!is.null(existing)) {
                plan_id_list[[s_idx]] <- as.character(existing@ids$plan_id)
                diagnostics_list[[s_idx]] <- existing@diagnostics
                next
            }
        }
        raw <- stats::setNames(
            vector("list", length(raw_variables)),
            raw_variables
        )
        for (rv in raw_variables) {
            raw[[rv]] <- reanalysis_store__read_cf_raw(
                store = store,
                site = site,
                source_variable = rv,
                years = years,
                product = effective_source@product,
                extraction_method = extraction_method
            )
        }
        hourly <- era__canonical_hourly(raw, variables)
        rows <- lapply(variables, function(variable) {
            era__aggregate_variable(
                hourly$data,
                variable = variable,
                frequency = frequencies[[variable]],
                timezone = timezone,
                years = years,
                lon = site@lon,
                lat = site@lat
            )
        })
        normalized <- list(
            data = data.table::rbindlist(rows, use.names = TRUE, fill = TRUE),
            grid = hourly$grid,
            timezone = timezone,
            adjustments = hourly$adjustments
        )
        persisted <- reanalysis__persist(
            store = store,
            spec = effective_source,
            site = site,
            periods = periods,
            normalized = normalized,
            variables = variables,
            frequencies = frequencies,
            access = acquired$access,
            dataset_id = acquired$dataset_id,
            raw = raw,
            identities = identities,
            overwrite = overwrite,
            extraction_method = extraction_method,
            resume = resume
        )
        plan_id_list[[s_idx]] <- as.character(persisted@ids$plan_id)
        diagnostics_list[[s_idx]] <- persisted@diagnostics
    }

    all_plan_ids <- unique(unlist(plan_id_list, use.names = FALSE))
    valid_qids <- query_ids[nzchar(query_ids)]
    coverage <- if (length(all_plan_ids)) {
        store$coverage(plan_id = all_plan_ids)
    } else {
        data.table::data.table()
    }
    failure_diags <- if (
        !isTRUE(acquired$complete) &&
            is.data.frame(acquired$failures) &&
            nrow(acquired$failures)
    ) {
        n_fail <- nrow(acquired$failures)
        diag_rows <- vector("list", n_fail)
        for (f_idx in seq_len(n_fail)) {
            row <- acquired$failures[f_idx]
            yr_label <- if (
                identical(row$year_start[[1L]], row$year_end[[1L]])
            ) {
                as.character(row$year_start[[1L]])
            } else {
                sprintf("%d-%d", row$year_start[[1L]], row$year_end[[1L]])
            }
            diag_rows[[f_idx]] <- shift_stage__diagnostic(
                "extract",
                "warning",
                "reanalysis_incomplete_acquisition",
                sprintf(
                    "ERA5 acquisition failed for %s (%s, %s): %s",
                    row$site_id[[1L]],
                    row$variable_id[[1L]],
                    yr_label,
                    row$error[[1L]]
                ),
                action = "Re-run `shift_extract()` on the same store with `resume = TRUE` to retry failed ERA5 slices."
            )
        }
        diag_rows
    } else {
        list()
    }
    diagnostics <- do.call(
        shift_stage__bind_diagnostics,
        c(
            list(shift_stage__diagnostics_from_coverage(coverage)),
            diagnostics_list,
            failure_diags
        )
    )
    shift_stage__new(
        ShiftClimate,
        "climate",
        store_path = store$path,
        ids = list(
            query_id = if (length(valid_qids)) {
                valid_qids[[1L]]
            } else {
                NA_character_
            },
            plan_id = all_plan_ids
        ),
        meta = list(
            site = if (n_sites == 1L) {
                sites_list[[1L]]
            } else {
                ShiftSites(sites = sites_list)
            },
            sites = sites_list,
            periods = data.table::as.data.table(periods),
            variables = variables,
            frequencies = frequencies,
            coverage = coverage,
            source = effective_source,
            access = acquired$access,
            dataset_id = acquired$dataset_id,
            extraction_method = extraction_method,
            reanalysis_store = acquired,
            complete = isTRUE(acquired$complete),
            failures = acquired$failures,
            acquired_series = as.integer(acquired$acquired_series),
            reused_series = as.integer(acquired$reused_series),
            failed_series = as.integer(acquired$failed_series),
            workers = acquired$workers,
            reused = isTRUE(acquired$complete) &&
                identical(acquired$acquired_series, 0L)
        ),
        diagnostics = diagnostics
    )
}
# }}}

# Dispatch reanalysis extraction for a ShiftReanalysisSpec into the unified
# reanalysis store and return a ShiftClimate stage.
# S7::method(shift_extract, ShiftReanalysisSpec) {{{
S7::method(shift_extract, ShiftReanalysisSpec) <- function(
    x,
    sites = NULL,
    periods = NULL,
    variables = NULL,
    time = NULL,
    filters = list(),
    extraction_method = "nearest",
    fallback = c("auto", "error"),
    overwrite = FALSE,
    resume = TRUE,
    store = NULL,
    ui = shift_ui(),
    years = NULL,
    transform = NULL,
    acquisition = c("opendap", "auto", "http")
) {
    shift_run__extract_reanalysis(
        x = x,
        sites = sites,
        periods = periods,
        variables = variables,
        time = time,
        filters = filters,
        extraction_method = extraction_method,
        fallback = fallback,
        overwrite = overwrite,
        resume = resume,
        store = store,
        reporter = shift_run__current_reporter()
    )
}
# }}}

# Resolve per-experiment year vectors for independent multi-city CMIP6
# acquisition. Supports an integer vector (applied to x@scenarios), a named
# list separating "historical" and "future" or per-scenario experiment IDs, or
# a period table/list passed via `periods`.
# shift_run__cmip6_years_by_experiment {{{
shift_run__cmip6_years_by_experiment <- function(
    climate,
    years = NULL,
    periods = NULL,
    time = NULL
) {
    scenarios <- as.character(climate@scenarios)
    out <- list()
    add_exp_years <- function(exp_id, yrs) {
        yrs <- sort(unique(shift_spec__years_value(yrs, arg = "years")))
        if (!length(yrs)) {
            cli::cli_abort("Year range for {.val {exp_id}} cannot be empty.")
        }
        out[[exp_id]] <<- sort(unique(c(out[[exp_id]], yrs)))
    }

    spec <- if (!is.null(years)) years else periods
    if (is.null(spec)) {
        if (!is.null(time)) {
            tr <- store__time_range(shift_spec__time_window(time))
            yrs <- seq.int(
                as.integer(format(tr$start, "%Y", tz = "UTC")),
                as.integer(format(tr$stop, "%Y", tz = "UTC"))
            )
            for (sc in scenarios) {
                add_exp_years(sc, yrs)
            }
            return(out)
        }
        cli::cli_abort(
            "Provide `years` (or `periods`) when extracting a {.cls ShiftCmip6Spec}."
        )
    }

    if (is.data.frame(spec)) {
        ptbl <- shift_spec__periods_from_input(spec)
        yrs <- sort(unique(as.integer(ptbl$year)))
        for (sc in scenarios) {
            add_exp_years(sc, yrs)
        }
        return(out)
    }

    if (is.numeric(spec) || is.character(spec)) {
        yrs <- shift_spec__years_value(spec, arg = "years")
        for (sc in scenarios) {
            add_exp_years(sc, yrs)
        }
        return(out)
    }

    if (!is.list(spec) || !length(spec)) {
        cli::cli_abort(
            "`years` must be an integer vector or a named list of year vectors."
        )
    }
    nms <- names(spec)
    if (is.null(nms) || any(!nzchar(nms))) {
        cli::cli_abort(
            "When `years` is a list, every element must be named (e.g. `historical`, `future`, or scenario IDs)."
        )
    }
    for (i in seq_along(spec)) {
        nm <- nms[[i]]
        val <- spec[[i]]
        if (identical(nm, "historical")) {
            add_exp_years("historical", val)
        } else if (identical(nm, "future")) {
            for (sc in scenarios) {
                add_exp_years(sc, val)
            }
        } else if (nm %in% scenarios) {
            add_exp_years(nm, val)
        } else {
            # Named period label (e.g. list(mid = 2041:2060, late = 2081:2100))
            for (sc in scenarios) {
                add_exp_years(sc, val)
            }
        }
    }
    if (!length(out)) {
        cli::cli_abort("No target experiments or years resolved from `years`.")
    }
    out
}
# }}}

# Resolve variables and strict frequency mapping for independent CMIP6
# acquisition from `transform` and/or explicit `variables` + `climate@frequency`.
# shift_run__cmip6_extract_contract {{{
shift_run__cmip6_extract_contract <- function(
    climate,
    variables = NULL,
    transform = NULL
) {
    if (is.null(transform) && is.null(variables)) {
        cli::cli_abort(
            "Provide `transform` and/or `variables` when calling `shift_extract(shift_cmip6(...), ...)`."
        )
    }
    if (!is.null(variables)) {
        checkmate::assert_character(
            variables,
            any.missing = FALSE,
            min.len = 1L,
            unique = TRUE
        )
    }

    transform_freqs <- NULL
    transform_vars <- character()
    if (!is.null(transform)) {
        transforms <- shift_batch__transforms(transform = transform)
        freq_list <- lapply(transforms, function(tr) {
            recipe <- transform__recipe(tr)
            vars <- morpher__input_variables(recipe)
            shift_spec__transform_cmip6_frequencies(tr, vars)
        })
        all_var_names <- unique(unlist(
            lapply(freq_list, names),
            use.names = FALSE
        ))
        transform_freqs <- stats::setNames(
            character(length(all_var_names)),
            all_var_names
        )
        for (v in all_var_names) {
            vals <- unique(unlist(
                lapply(freq_list, function(fl) {
                    if (v %in% names(fl)) unname(fl[[v]]) else character()
                }),
                use.names = FALSE
            ))
            if (length(vals) > 1L) {
                cli::cli_abort(
                    c(
                        "Multiple transforms require incompatible CMIP6 frequencies for variable {.val {v}} ({.val {vals}}).",
                        "i" = "Extract monthly and daily CMIP6 frequencies in separate `shift_extract()` calls."
                    ),
                    class = "epwshiftr_frequency_mismatch"
                )
            }
            transform_freqs[[v]] <- vals[[1L]]
        }
        transform_vars <- all_var_names
    }

    resolved_vars <- if (!is.null(variables)) {
        as.character(variables)
    } else {
        transform_vars
    }

    # Resolve explicit climate@frequency (or table-implied frequency when
    # climate@frequency is NULL) and enforce strict agreement with transform.
    clim_freq <- climate@frequency
    if (is.null(clim_freq) && !is.null(climate@table)) {
        tbl_val <- climate@table
        if (length(tbl_val) == 1L && is.null(names(tbl_val))) {
            inferred_tbl_freq <- data.table::fcase(
                grepl("mon", tbl_val, ignore.case = TRUE) , "mon" ,
                grepl("day", tbl_val, ignore.case = TRUE) , "day" ,
                grepl("3hr", tbl_val, ignore.case = TRUE) , "3hr" ,
                grepl("6hr", tbl_val, ignore.case = TRUE) , "6hr" ,
                grepl("hr", tbl_val, ignore.case = TRUE)  , "1hr" ,
                default = NA_character_
            )
            if (!is.na(inferred_tbl_freq)) {
                clim_freq <- inferred_tbl_freq
            }
        }
    }
    if (!is.null(clim_freq) && !is.null(transform_freqs)) {
        if (length(clim_freq) == 1L && is.null(names(clim_freq))) {
            bad <- names(transform_freqs)[
                names(transform_freqs) %in%
                    resolved_vars &
                    unname(transform_freqs) != unname(clim_freq)
            ]
            if (length(bad)) {
                cli::cli_abort(
                    c(
                        "Requested `shift_cmip6(frequency = {.val {clim_freq}})` conflicts with the selected transform frequency.",
                        "x" = sprintf(
                            "Mismatch for %s (requested: %s; required by transform: %s).",
                            paste(bad, collapse = ", "),
                            clim_freq,
                            paste(unique(transform_freqs[bad]), collapse = "/")
                        ),
                        "i" = "epwshiftr never silently resamples between frequencies. Match `frequency` to `transform` or omit `frequency` to use the transform default."
                    ),
                    class = "epwshiftr_frequency_mismatch"
                )
            }
        } else if (!is.null(names(clim_freq))) {
            overlap <- intersect(
                names(clim_freq),
                intersect(names(transform_freqs), resolved_vars)
            )
            bad <- overlap[
                unname(clim_freq[overlap]) != unname(transform_freqs[overlap])
            ]
            if (length(bad)) {
                cli::cli_abort(
                    c(
                        "Requested `shift_cmip6(frequency = ...)` conflicts with the selected transform frequency.",
                        "x" = sprintf(
                            "Mismatch for variable(s): %s.",
                            paste(bad, collapse = ", ")
                        ),
                        "i" = "epwshiftr never silently resamples between frequencies."
                    ),
                    class = "epwshiftr_frequency_mismatch"
                )
            }
        }
    }

    # Build named per-variable frequency vector.
    freqs <- stats::setNames(
        rep(NA_character_, length(resolved_vars)),
        resolved_vars
    )
    if (!is.null(transform_freqs)) {
        hit <- intersect(resolved_vars, names(transform_freqs))
        freqs[hit] <- unname(transform_freqs[hit])
    }
    if (!is.null(clim_freq)) {
        if (length(clim_freq) == 1L && is.null(names(clim_freq))) {
            miss <- is.na(freqs)
            freqs[miss] <- unname(clim_freq)
        } else if (!is.null(names(clim_freq))) {
            hit <- intersect(resolved_vars, names(clim_freq))
            freqs[hit] <- unname(clim_freq[hit])
        }
    }
    if (anyNA(freqs)) {
        if (!is.null(climate@table)) {
            tbl_val <- climate@table
            inferred <- if (length(tbl_val) == 1L && is.null(names(tbl_val))) {
                data.table::fcase(
                    grepl("mon", tbl_val, ignore.case = TRUE) , "mon" ,
                    grepl("day", tbl_val, ignore.case = TRUE) , "day" ,
                    grepl("3hr", tbl_val, ignore.case = TRUE) , "3hr" ,
                    grepl("6hr", tbl_val, ignore.case = TRUE) , "6hr" ,
                    grepl("hr", tbl_val, ignore.case = TRUE)  , "1hr" ,
                    default = NA_character_
                )
            } else {
                NA_character_
            }
            if (!is.na(inferred)) {
                freqs[is.na(freqs)] <- inferred
            }
        }
    }
    if (anyNA(freqs)) {
        cli::cli_abort(
            c(
                "CMIP6 frequency is unspecified for variable(s): {.val {names(freqs)[is.na(freqs)]}}.",
                "i" = "Specify `frequency` in `shift_cmip6(..., frequency = \"day\")` or pass `transform`."
            )
        )
    }

    list(variables = resolved_vars, frequencies = freqs)
}
# }}}

# Collect ESGF File catalog across historical (CMIP) and ScenarioMIP experiments
# for independent multi-city CMIP6 subset acquisition, combining all file rows
# into a single EsgResultFile so opendap__fetch() opens each NetCDF once.
# shift_run__cmip6_collect_files {{{
shift_run__cmip6_collect_files <- function(
    climate,
    exp_years,
    variables,
    frequencies,
    extra_filters = list()
) {
    # Group experiments by activity_id so historical queries CMIP while
    # ScenarioMIP scenarios query climate@activity.
    exp_names <- names(exp_years)
    hist_exps <- intersect("historical", exp_names)
    fut_exps <- setdiff(exp_names, "historical")
    groups <- list()
    if (length(fut_exps)) {
        groups$future <- list(
            activity = climate@activity,
            experiments = fut_exps,
            years = sort(unique(unlist(exp_years[fut_exps], use.names = FALSE)))
        )
    }
    if (length(hist_exps)) {
        groups$historical <- list(
            activity = "CMIP",
            experiments = hist_exps,
            years = sort(unique(unlist(
                exp_years[hist_exps],
                use.names = FALSE
            )))
        )
    }

    freq_groups <- split(variables, unname(frequencies[variables]))
    docs_list <- vector("list", length(groups) * length(freq_groups))
    first_result <- NULL
    first_nonempty_result <- NULL
    n_queries <- 0L
    n_collected <- 0L
    total_source_count <- 0L
    total_source_found <- 0L
    dir_known <- TRUE
    errors <- character(
        length(groups) * length(freq_groups) * length(climate@index_nodes)
    )
    n_errors <- 0L

    for (g_name in names(groups)) {
        grp <- groups[[g_name]]
        dt_start <- sprintf("%04d-01-01T00:00:00Z", min(grp$years))
        dt_stop <- sprintf("%04d-12-31T23:59:59Z", max(grp$years))
        for (freq_val in names(freq_groups)) {
            vars_f <- freq_groups[[freq_val]]
            tbl_val <- NULL
            if (!is.null(climate@table)) {
                if (
                    length(climate@table) == 1L && is.null(names(climate@table))
                ) {
                    tbl_val <- unname(climate@table)
                } else if (!is.null(names(climate@table))) {
                    hit <- intersect(vars_f, names(climate@table))
                    if (length(hit)) {
                        tbl_val <- unique(unname(climate@table[hit]))
                    }
                }
            }
            collected_one <- NULL
            cmip6_pin <- shift_run__scope_get("cmip6_pin")
            for (node in climate@index_nodes) {
                q <- esg_query(index_node = node)
                if (is.null(cmip6_pin)) {
                    shift_resolve__query_set(q, "latest", TRUE)
                }
                shift_resolve__query_set(q, "distrib", TRUE)
                shift_resolve__query_set(q, "project", "CMIP6")
                if (!is.null(grp$activity) && nzchar(grp$activity)) {
                    shift_resolve__query_set(q, "activity_id", grp$activity)
                }
                if (length(climate@model)) {
                    shift_resolve__query_set(q, "source_id", climate@model)
                }
                shift_resolve__query_set(q, "experiment_id", grp$experiments)
                if (length(climate@member)) {
                    shift_resolve__query_set(q, "variant_label", climate@member)
                }
                if (length(climate@grid)) {
                    shift_resolve__query_set(q, "grid_label", climate@grid)
                }
                shift_resolve__query_set(q, "variable_id", vars_f)
                shift_resolve__query_set(q, "frequency", freq_val)
                if (!is.null(tbl_val) && length(tbl_val)) {
                    shift_resolve__query_set(q, "table_id", tbl_val)
                }
                if (is.null(cmip6_pin) && length(climate@data_node)) {
                    shift_resolve__query_set(q, "data_node", climate@data_node)
                }
                # Omit remote datetime_range() on File queries: ESGF nodes
                # (including ORNL ESGF 1.5 Bridge) return 0 rows or drop
                # multi-file time-chunked outputs and mid-month monthly bounds.
                # Filter locally after collection via $filter_time() instead.
                all_filters <- utils::modifyList(climate@filters, extra_filters)
                if (!is.null(cmip6_pin)) {
                    all_filters[c("latest", "replica", "data_node")] <- NULL
                }
                if (length(all_filters)) {
                    for (fname in names(all_filters)) {
                        shift_resolve__query_set(
                            q,
                            fname,
                            all_filters[[fname]]
                        )
                    }
                }
                # Pass limit = FALSE so EsgQuery$collect() uses the maximum
                # Solr page size (this$data_max_limit) rather than the default
                # 10-record page limit, which stalls high-file-count models.
                res <- tryCatch(
                    q$collect(
                        type = "File",
                        all = TRUE,
                        limit = FALSE,
                        progress = FALSE
                    ),
                    error = identity
                )
                if (!inherits(res, "error")) {
                    collected_one <- res
                    break
                }
                n_errors <- n_errors + 1L
                errors[[n_errors]] <- paste0(
                    node,
                    ": ",
                    conditionMessage(res)
                )
            }
            if (is.null(collected_one)) {
                err_slice <- errors[seq_len(n_errors)]
                cli::cli_abort(c(
                    "Failed to collect CMIP6 File catalog from all configured index nodes.",
                    stats::setNames(err_slice, rep("x", length(err_slice)))
                ))
            }
            # Apply local DRS time filtering after collection so multi-file
            # chunked CMIP6 outputs and monthly end-of-year ranges (e.g.,
            # 210012) are matched by filename range rather than stale or
            # Gregorian-surrogate Solr metadata; records without DRS tokens are
            # kept with a warning.
            collected_one <- collected_one$filter_time(
                start = dt_start,
                stop = dt_stop,
                method = "drs"
            )
            n_queries <- n_queries + 1L
            dir_one <- opendap__directory(collected_one$selection())
            if (
                is.na(dir_one$source_count) || is.na(dir_one$source_num_found)
            ) {
                dir_known <- FALSE
            } else {
                total_source_count <- total_source_count + dir_one$source_count
                total_source_found <- total_source_found +
                    dir_one$source_num_found
            }
            if (is.null(first_result)) {
                first_result <- collected_one
            }
            st_docs <- query_result__state(collected_one)$docs()
            if (nrow(st_docs)) {
                n_collected <- n_collected + 1L
                docs_list[[n_collected]] <- data.table::as.data.table(st_docs)
                if (is.null(first_nonempty_result)) {
                    first_nonempty_result <- collected_one
                }
            }
        }
    }

    cmip6_pin <- shift_run__scope_get("cmip6_pin")
    combined <- if (n_queries <= 1L) {
        first_result
    } else {
        merged_docs <- if (!n_collected) {
            query_result__state(first_result)$docs()[0L, , drop = FALSE]
        } else if (n_collected == 1L) {
            docs_list[[1L]]
        } else {
            dt <- data.table::rbindlist(
                docs_list[seq_len(n_collected)],
                use.names = TRUE,
                fill = TRUE
            )
            if ("id" %in% names(dt)) {
                dt <- unique(dt, by = "id")
            }
            dt
        }
        base_res <- if (!is.null(first_nonempty_result)) {
            first_nonempty_result
        } else {
            first_result
        }
        st <- query_result__state(base_res)
        resp <- shift_run__solr_response_envelope(merged_docs)
        # Preserve aggregated directory completeness across all sub-queries so
        # an incomplete experiment/frequency group cannot be masked as complete.
        merged_context <- if (isTRUE(dir_known)) {
            list(
                selection = list(
                    source_count = as.integer(total_source_count),
                    source_num_found = as.integer(total_source_found),
                    source_indices = seq_len(nrow(merged_docs))
                )
            )
        } else {
            list()
        }
        query_result__new(
            EsgResultFile,
            index_node = st$index_node,
            params = st$parameter,
            result = resp,
            context = merged_context
        )
    }
    if (!is.null(cmip6_pin)) {
        combined <- repro_replay__pin_esg_result(combined, cmip6_pin)
    }
    combined
}
# }}}

# Minimal Solr response envelope builder for combining multi-experiment File
# catalog tables into one EsgResultFile without test-only helpers.
# shift_run__solr_response_envelope {{{
shift_run__solr_response_envelope <- function(docs) {
    list(
        responseHeader = list(
            status = 0L,
            QTime = 0L,
            params = stats::setNames(list(), character())
        ),
        response = list(
            numFound = as.integer(nrow(docs)),
            start = 0L,
            docs = as.data.frame(docs, stringsAsFactors = FALSE),
            maxScore = 1
        ),
        facet_counts = list(
            facet_queries = stats::setNames(list(), character()),
            facet_fields = stats::setNames(list(), character()),
            facet_ranges = stats::setNames(list(), character()),
            facet_intervals = stats::setNames(list(), character()),
            facet_heatmaps = stats::setNames(list(), character())
        ),
        timestamp = Sys.time()
    )
}
# }}}

# Acquire raw 2x2 native GCM grid neighborhoods across multiple cities,
# scenarios, and historical reference years directly into EsgStore subset_blocks
# without requiring baseline EPWs.
# shift_run__extract_cmip6 {{{
shift_run__extract_cmip6 <- function(
    x,
    sites = NULL,
    periods = NULL,
    variables = NULL,
    time = NULL,
    filters = list(),
    extraction_method = "nearest",
    fallback = c("auto", "error"),
    overwrite = FALSE,
    resume = TRUE,
    store = NULL,
    years = NULL,
    transform = NULL,
    acquisition = c("opendap", "auto", "http"),
    reporter = NULL
) {
    if (!S7::S7_inherits(x, ShiftCmip6Spec)) {
        cli::cli_abort("`x` must be a {.cls ShiftCmip6Spec}.")
    }
    if (is.null(sites)) {
        cli::cli_abort(
            "`sites` is required when extracting a {.cls ShiftCmip6Spec}."
        )
    }
    checkmate::assert_list(filters, names = "unique")
    extraction_method <- match.arg(
        extraction_method,
        c("nearest", "idw", "bilinear", "mean")
    )
    fallback <- match.arg(fallback)
    acquisition <- match.arg(acquisition)
    checkmate::assert_flag(overwrite)
    checkmate::assert_flag(resume)

    sites_list <- reanalysis_store__normalize_sites(sites)
    exp_years <- shift_run__cmip6_years_by_experiment(
        climate = x,
        years = years,
        periods = periods,
        time = time
    )
    contract <- shift_run__cmip6_extract_contract(
        climate = x,
        variables = variables,
        transform = transform
    )
    resolved_vars <- contract$variables
    resolved_freqs <- contract$frequencies

    store_path <- if (is.null(store)) {
        esg_store_dir(init = TRUE)
    } else if (inherits(store, "EsgStore")) {
        store$path
    } else {
        store_abs_path(path.expand(as.character(store[[1L]])), getwd())
    }
    dir.create(store_path, recursive = TRUE, showWarnings = FALSE)

    # Resolve automatic model selection when shift_cmip6(model = <integer>) was
    # used without naming explicit source_id values. Branch cleanly between
    # transform-driven and variable-driven shift_cmip6_avail() contracts.
    effective_climate <- x
    if (!length(effective_climate@model)) {
        if (!is.null(transform)) {
            avail <- shift_cmip6_avail(
                scenarios = effective_climate@scenarios,
                transform = transform,
                index_nodes = effective_climate@index_nodes,
                filters = effective_climate@filters
            )
            avail_dt <- data.table::as.data.table(avail)
            if ("selected" %in% names(avail_dt)) {
                avail_dt <- avail_dt[avail_dt$selected %in% TRUE]
            } else if ("complete" %in% names(avail_dt)) {
                avail_dt <- avail_dt[avail_dt$complete %in% TRUE]
            }
        } else {
            freq_arg <- unique(unname(resolved_freqs))
            avail <- shift_cmip6_avail(
                scenarios = effective_climate@scenarios,
                include_historical = "historical" %in% names(exp_years),
                variables = resolved_vars,
                frequency = if (length(freq_arg) == 1L) {
                    freq_arg[[1L]]
                } else {
                    resolved_freqs
                },
                index_nodes = effective_climate@index_nodes,
                filters = effective_climate@filters
            )
            avail_dt <- data.table::as.data.table(avail)
            if ("complete" %in% names(avail_dt)) {
                avail_dt <- avail_dt[avail_dt$complete %in% TRUE]
            }
        }
        if (!nrow(avail_dt)) {
            cli::cli_abort(
                "No CMIP6 models matched the requested scenarios, variables, and frequency."
            )
        }
        unique_models <- collapse::funique(
            as.character(avail_dt$source_id),
            sort = FALSE
        )
        n_pick <- min(
            length(unique_models),
            shift_stage__coalesce(effective_climate@n_models, 1L)
        )
        effective_climate@model <- unique_models[seq_len(n_pick)]
    }

    files <- shift_run__cmip6_collect_files(
        climate = effective_climate,
        exp_years = exp_years,
        variables = resolved_vars,
        frequencies = resolved_freqs,
        extra_filters = filters
    )

    # When `transform` drove variable selection (no explicit `variables`),
    # restrict requested variables to those present in the collected catalog
    # so alternative/optional variables (e.g., huss/ps when hurs is provided)
    # do not produce false unmatched requests.
    request_vars <- resolved_vars
    if (!is.null(transform) && is.null(variables) && !is.null(files)) {
        cat_docs <- query_result__state(files)$docs()
        if (nrow(cat_docs) && "variable_id" %in% names(cat_docs)) {
            present_vars <- intersect(
                resolved_vars,
                unique(as.character(cat_docs$variable_id))
            )
            if (length(present_vars)) {
                request_vars <- present_vars
            }
        }
    }

    # Split non-contiguous year vectors into contiguous runs so multi-period
    # requests (e.g., 2041:2050 and 2081:2090) never over-fetch gap years.
    split_year_runs <- function(yrs) {
        yrs <- sort(unique(as.integer(yrs)))
        if (length(yrs) <= 1L) {
            return(list(yrs))
        }
        breaks <- which(diff(yrs) > 1L)
        starts <- c(1L, breaks + 1L)
        ends <- c(breaks, length(yrs))
        lapply(seq_along(starts), function(idx) yrs[starts[[idx]]:ends[[idx]]])
    }
    exp_year_runs <- lapply(exp_years, split_year_runs)
    n_runs_total <- sum(lengths(exp_year_runs))
    model_list <- if (length(effective_climate@model) > 1L) {
        as.character(effective_climate@model)
    } else {
        NA_character_
    }

    # Build unified multi-city, multi-experiment, multi-variable demand table.
    req_parts <- vector(
        "list",
        length(sites_list) *
            n_runs_total *
            length(request_vars) *
            length(model_list)
    )
    k <- 0L
    for (s in sites_list) {
        for (ex in names(exp_year_runs)) {
            for (run_yrs in exp_year_runs[[ex]]) {
                t_start <- sprintf("%04d-01-01T00:00:00Z", min(run_yrs))
                t_stop <- sprintf("%04d-12-31T23:59:59Z", max(run_yrs))
                for (v in request_vars) {
                    for (mdl in model_list) {
                        k <- k + 1L
                        req_id <- state__hash(
                            "cmip6-subset-req-v1",
                            s@id,
                            as.numeric(s@lon),
                            as.numeric(s@lat),
                            ex,
                            v,
                            resolved_freqs[[v]],
                            if (is.na(mdl)) "" else mdl,
                            t_start,
                            t_stop
                        )
                        row_dt <- data.table::data.table(
                            request_id = req_id,
                            case_id = paste(s@id, ex, v, sep = "__"),
                            site_id = s@id,
                            lon = as.numeric(s@lon),
                            lat = as.numeric(s@lat),
                            time_start = t_start,
                            time_stop = t_stop,
                            experiment_id = ex,
                            variable_id = v
                        )
                        if (!is.na(mdl)) {
                            data.table::set(
                                row_dt,
                                j = "source_id",
                                value = mdl
                            )
                        }
                        req_parts[[k]] <- row_dt
                    }
                }
            }
        }
    }
    requests <- data.table::rbindlist(req_parts[seq_len(k)], use.names = TRUE)
    if (length(effective_climate@model) == 1L) {
        data.table::set(
            requests,
            j = "source_id",
            value = rep(effective_climate@model[[1L]], nrow(requests))
        )
    }
    if (length(effective_climate@member) == 1L) {
        data.table::set(
            requests,
            j = "member_id",
            value = rep(effective_climate@member[[1L]], nrow(requests))
        )
    }
    if (length(effective_climate@grid) == 1L) {
        data.table::set(
            requests,
            j = "grid_label",
            value = rep(effective_climate@grid[[1L]], nrow(requests))
        )
    }

    # Enable remote replica discovery automatically only when catalog URLs are
    # remote HTTP(S) endpoints; local NetCDF paths skip remote Solr expansion.
    all_urls <- unlist(
        lapply(files$url, function(u) {
            if (is.data.frame(u) && "url" %in% names(u)) u$url else character()
        }),
        use.names = FALSE
    )
    has_remote <- any(grepl("^https?://", all_urls, ignore.case = TRUE))
    transport <- shift_execution__cmip6_opendap_config(remote = has_remote)
    retries_val <- if (has_remote) 2L else 0L

    fetch_res <- opendap__fetch(
        files = files,
        requests = requests,
        dest = store_path,
        workers = transport$workers,
        resume = isTRUE(resume) && !isTRUE(overwrite),
        timeout = transport$timeout,
        retries = retries_val,
        discover = has_remote && is.null(shift_run__scope_get("cmip6_pin")),
        node_workers = transport$node_workers,
        replica_cooldown = transport$replica_cooldown,
        acquisition = acquisition
    )

    source_keys <- if (
        is.data.frame(fetch_res$jobs) && "source_key" %in% names(fetch_res$jobs)
    ) {
        unique(as.character(fetch_res$jobs$source_key))
    } else {
        character()
    }
    diagnostics <- shift_stage__diagnostics_empty()
    if (nrow(fetch_res$unmatched_requests)) {
        diagnostics <- shift_stage__bind_diagnostics(
            diagnostics,
            shift_stage__diagnostic(
                "extract",
                "warning",
                "subset_unmatched_requests",
                sprintf(
                    "%d CMIP6 request(s) had no matching catalog files.",
                    nrow(fetch_res$unmatched_requests)
                ),
                action = "Check model, scenarios, frequency, and year coverage with `shift_cmip6_avail()`."
            )
        )
    }
    if (!isTRUE(fetch_res$complete)) {
        jobs_tbl <- fetch_res$jobs
        job_errs <- if (
            is.data.frame(jobs_tbl) && "error" %in% names(jobs_tbl)
        ) {
            keep_jobs <- if ("status" %in% names(jobs_tbl)) {
                is.na(jobs_tbl$status) | jobs_tbl$status != "done"
            } else {
                rep.int(TRUE, nrow(jobs_tbl))
            }
            as.character(jobs_tbl$error[keep_jobs])
        } else {
            character()
        }
        job_errs <- job_errs[!is.na(job_errs) & nzchar(job_errs)]
        reasons <- vapply(
            job_errs,
            function(e) {
                k <- opendap__gap_reason(e)$kind
                if (is.na(k)) "" else k
            },
            character(1L)
        )
        has_cooling <- any(reasons == "deferred")
        only_empty <- length(reasons) > 0L && all(reasons == "empty_selection")
        only_unmatched <- !length(job_errs) &&
            is.data.frame(fetch_res$unmatched_requests) &&
            nrow(fetch_res$unmatched_requests) > 0L
        incomplete_action <- if (only_unmatched) {
            "Inspect unmatched requests with `shift_inspect(..., \"coverage\")` and check catalog coverage with `shift_cmip6_avail()`."
        } else if (only_empty) {
            "Check requested years and catalog source coverage with `shift_inspect(..., \"coverage\")`; empty native selections are not retryable."
        } else if (has_cooling && acquisition %in% c("auto", "opendap")) {
            "Inspect per-source status with `shift_inspect(..., \"coverage\")`, then re-run `shift_extract()` after the OPeNDAP cooldown expires, set `options(epwshiftr.cmip6.replica_cooldown = 0)`, or pass `acquisition = \"http\"` to bypass OPeNDAP."
        } else if (identical(acquisition, "opendap")) {
            "Inspect per-source status with `shift_inspect(..., \"coverage\")`, re-run `shift_extract()` on the same store to resume, or pass `acquisition = \"auto\"` for HTTP fallback."
        } else {
            "Inspect per-source status with `shift_inspect(..., \"coverage\")` and re-run `shift_extract()` on the same store to resume failed sources."
        }
        diagnostics <- shift_stage__bind_diagnostics(
            diagnostics,
            shift_stage__diagnostic(
                "extract",
                "warning",
                "subset_incomplete_acquisition",
                "Not all requested CMIP6 2x2 neighborhoods completed.",
                action = incomplete_action
            )
        )
    }

    # Build period table for non-historical scenarios so downstream shift_morph()
    # can infer default periods when called directly on this ShiftClimate.
    fut_exp_names <- setdiff(names(exp_years), "historical")
    default_periods <- if (length(fut_exp_names)) {
        yrs_fut <- sort(unique(unlist(
            exp_years[fut_exp_names],
            use.names = FALSE
        )))
        shift_spec__periods_from_input(stats::setNames(
            list(yrs_fut),
            sprintf("%d-%d", min(yrs_fut), max(yrs_fut))
        ))
    } else {
        NULL
    }

    shift_stage__new(
        ShiftClimate,
        "climate",
        store_path = store_path,
        ids = list(
            request_id = requests$request_id,
            source_keys = source_keys,
            plan_id = character()
        ),
        meta = list(
            storage = "subset_blocks",
            site = if (length(sites_list) == 1L) sites_list[[1L]] else NULL,
            sites = sites_list,
            climate = effective_climate,
            years = exp_years,
            periods = default_periods,
            variables = resolved_vars,
            frequencies = resolved_freqs,
            acquisition = acquisition,
            extraction_method = extraction_method,
            jobs = fetch_res$jobs,
            unmatched_requests = fetch_res$unmatched_requests,
            complete = isTRUE(fetch_res$complete),
            directory_complete = fetch_res$directory_complete
        ),
        diagnostics = diagnostics
    )
}
# }}}

# Dispatch independent multi-city CMIP6 OPeNDAP / HTTP subset acquisition for a
# ShiftCmip6Spec into EsgStore subset_blocks and return a ShiftClimate stage.
# S7::method(shift_extract, ShiftCmip6Spec) {{{
S7::method(shift_extract, ShiftCmip6Spec) <- function(
    x,
    sites = NULL,
    periods = NULL,
    variables = NULL,
    time = NULL,
    filters = list(),
    extraction_method = "nearest",
    fallback = c("auto", "error"),
    overwrite = FALSE,
    resume = TRUE,
    store = NULL,
    ui = shift_ui(),
    years = NULL,
    transform = NULL,
    acquisition = c("opendap", "auto", "http")
) {
    shift_run__extract_cmip6(
        x = x,
        sites = sites,
        periods = periods,
        variables = variables,
        time = time,
        filters = filters,
        extraction_method = extraction_method,
        fallback = fallback,
        overwrite = overwrite,
        resume = resume,
        store = store,
        years = years,
        transform = transform,
        acquisition = acquisition,
        reporter = shift_run__current_reporter()
    )
}
# }}}

# A variable spanning several source files is available only when every
# selected fragment completed. One successful fragment cannot stand in for a
# failed historical or future fragment and silently shorten the study period.
# shift_run__complete_variables {{{
shift_run__complete_variables <- function(coverage) {
    if (!nrow(coverage)) {
        return(character())
    }
    grouped <- coverage[,
        list(complete = all(.SD[[1L]] %in% TRUE)),
        by = "variable_id",
        .SDcols = "complete"
    ]
    grouped[["variable_id"]][grouped[["complete"]]]
}
# }}}

# Match required-variable alternatives using complete selected file unions,
# retaining incomplete cases for the existing allow_partial decision.
# shift_run__case_fulfilment {{{
shift_run__case_fulfilment <- function(
    cases,
    future_coverage,
    reference_coverage,
    required_variables,
    requires_reference,
    requirements = NULL
) {
    cases <- data.table::as.data.table(data.table::copy(cases))
    coverage_columns <- c(
        "source_id",
        "experiment_id",
        "variant_label",
        "grid_label",
        "variable_id",
        "plan_id",
        "complete"
    )
    normalize_coverage <- function(dt) {
        dt <- data.table::copy(data.table::as.data.table(dt))
        for (name in setdiff(coverage_columns, names(dt))) {
            value <- if (identical(name, "complete")) {
                logical(nrow(dt))
            } else {
                character(nrow(dt))
            }
            data.table::set(dt, j = name, value = value)
        }
        dt
    }
    future_coverage <- normalize_coverage(future_coverage)
    reference_coverage <- normalize_coverage(reference_coverage)
    role_status <- function(rows, case, prefix, include_experiment) {
        keep <- shift_resolve__catalog_match(
            rows$source_id,
            case$source_id[[1L]]
        ) &
            shift_resolve__catalog_match(
                rows$variant_label,
                case$variant_label[[1L]]
            )
        # Grid is a per-table selection in enhanced workflows. Exact
        # partitions already restrict the climate stage, so case fulfilment is
        # intentionally keyed only by model/member (and future experiment).
        if (isTRUE(include_experiment)) {
            keep <- keep &
                shift_resolve__catalog_match(
                    rows$experiment_id,
                    case$experiment_id[[1L]]
                )
        }
        complete_variables <- shift_run__complete_variables(rows[keep])
        missing <- vapply(
            required_variables,
            function(variable) {
                alternatives <- shift_stage__coalesce(
                    requirements[[variable]],
                    list(variable)
                )
                !length(morpher__requirement_match(
                    complete_variables,
                    alternatives
                ))
            },
            logical(1L)
        )
        list(
            complete_variables = complete_variables,
            missing = if (any(missing)) {
                sprintf("%s/%s", prefix, required_variables[missing])
            } else {
                character()
            }
        )
    }

    has_alternatives <- !is.null(requirements) &&
        any(lengths(requirements) > 1L)
    for (i in seq_len(nrow(cases))) {
        case <- cases[i]
        fut_res <- role_status(
            future_coverage,
            case,
            "future",
            include_experiment = TRUE
        )
        missing <- fut_res$missing
        if (isTRUE(requires_reference)) {
            ref_res <- role_status(
                reference_coverage,
                case,
                "reference",
                include_experiment = FALSE
            )
            missing <- c(missing, ref_res$missing)
            # When both roles satisfy OR-alternatives individually, also verify
            # they share one consistent alternative (e.g., never pair future
            # hurs+psl with historical huss+ps).
            if (!length(missing) && isTRUE(has_alternatives)) {
                shared_vars <- intersect(
                    fut_res$complete_variables,
                    ref_res$complete_variables
                )
                pair_missing <- vapply(
                    required_variables,
                    function(variable) {
                        alternatives <- shift_stage__coalesce(
                            requirements[[variable]],
                            list(variable)
                        )
                        !length(morpher__requirement_match(
                            shared_vars,
                            alternatives
                        ))
                    },
                    logical(1L)
                )
                if (any(pair_missing)) {
                    missing <- sprintf(
                        "paired/%s",
                        required_variables[pair_missing]
                    )
                }
            }
        }
        cases$status[[i]] <- if (length(missing)) "missing" else "ready"
        cases$missing_reason[[i]] <- if (length(missing)) {
            paste(missing, collapse = ", ")
        } else {
            NA_character_
        }
    }
    cases[]
}
# }}}

# Restrict a ShiftClimate stage to the complete plans that belong to ready user
# cases while retaining the original extraction evidence in metadata.
# shift_run__climate_for_cases {{{
shift_run__climate_for_cases <- function(climate, cases, reference = FALSE) {
    coverage <- shift_coverage(climate)
    ready <- cases[status == "ready"]
    keep <- logical(nrow(coverage))
    for (i in seq_len(nrow(ready))) {
        case <- ready[i]
        identity <- shift_resolve__catalog_match(
            coverage$source_id,
            case$source_id[[1L]]
        ) &
            shift_resolve__catalog_match(
                coverage$variant_label,
                case$variant_label[[1L]]
            )
        # Coverage may legitimately contain different grids for Amon and
        # LImon; the selected plan IDs, not one display grid, are authoritative.
        if (!isTRUE(reference)) {
            identity <- identity &
                shift_resolve__catalog_match(
                    coverage$experiment_id,
                    case$experiment_id[[1L]]
                )
        }
        keep <- keep | identity
    }
    keep <- keep & coverage$complete %in% TRUE
    selected_ids <- unique(coverage$plan_id[keep])
    if (!length(selected_ids)) {
        cli::cli_abort(
            "No complete extraction plans remain after applying the user case contract."
        )
    }
    climate@ids$plan_id <- selected_ids
    climate@meta$coverage <- coverage[plan_id %in% selected_ids]
    climate
}
# }}}

# Merge method-engine case failures into the user-facing run matrix by public
# CMIP identity. Successful morph cases remain ready until their EPW artifacts
# are written; failed siblings become terminal without hiding later successes.
# shift_run__apply_morph_case_status {{{
shift_run__apply_morph_case_status <- function(cases, morph_cases) {
    cases <- data.table::as.data.table(data.table::copy(cases))
    morph_cases <- data.table::as.data.table(morph_cases)
    if (!nrow(morph_cases)) {
        return(cases)
    }
    keys <- c(
        "source_id",
        "experiment_id",
        "variant_label",
        "period"
    )
    if (!all(keys %in% names(morph_cases))) {
        cli::cli_abort(
            "Morph case status is missing one or more public identity columns."
        )
    }
    for (i in seq_len(nrow(cases))) {
        if (!identical(cases$status[[i]], "ready")) {
            next
        }
        keep <- rep(TRUE, nrow(morph_cases))
        for (key in keys) {
            keep <- keep &
                shift_resolve__catalog_match(
                    morph_cases[[key]],
                    cases[[key]][[i]]
                )
        }
        hit <- morph_cases[keep]
        if (nrow(hit) != 1L) {
            next
        }
        if (identical(hit$status[[1L]], "failed")) {
            cases$status[[i]] <- "failed"
            cases$missing_reason[[i]] <- hit$last_error[[1L]]
        }
    }
    cases[]
}
# }}}

# Attach output IDs and exported paths to the expected case matrix using the
# public CMIP identity while allowing one case to own a complete year sequence.
# shift_run__complete_output_cases {{{
shift_run__complete_output_cases <- function(cases, outputs) {
    cases <- shift_run_store__normalize_case_rows(cases)
    outputs <- data.table::as.data.table(outputs)
    for (i in seq_len(nrow(cases))) {
        if (!cases$status[[i]] %in% "ready") {
            next
        }
        hit <- outputs[
            source_id == cases$source_id[[i]] &
                experiment_id == cases$experiment_id[[i]] &
                variant_label == cases$variant_label[[i]] &
                period == cases$period[[i]]
        ]
        expected <- if (!nrow(hit) || !"member_count" %in% names(hit)) {
            1L
        } else {
            count <- unique(as.integer(hit$member_count))
            count <- count[!is.na(count)]
            if (length(count) == 1L) count else NA_integer_
        }
        member_keys <- if (nrow(hit)) {
            paste(
                hit$output_type,
                hit$sequence_id,
                hit$weather_year,
                sep = "\r"
            )
        } else {
            character()
        }
        if (
            nrow(hit) &&
                !is.na(expected) &&
                nrow(hit) == expected &&
                !anyDuplicated(member_keys)
        ) {
            cases$status[[i]] <- "completed"
            # Retain the scalar compatibility fields for single-member callers
            # while persisting every annual member's export path in exports_json.
            cases$output_id[[i]] <- hit$output_id[[1L]]
            if ("export_path" %in% names(hit)) {
                cases$export_path[[i]] <- hit$export_path[[1L]]
                cases$exports_json[[i]] <- shift_run_store__encode_case_exports(
                    hit$output_id,
                    hit$export_path
                )
            }
        } else {
            cases$status[[i]] <- "missing"
            cases$missing_reason[[i]] <- if (!nrow(hit)) {
                "final EPW was not produced"
            } else {
                "the expected future-weather sequence is incomplete"
            }
        }
    }
    cases[]
}
# }}}

# Record a run stage transition before executing it so failures always point to
# the last durable workflow boundary.
# shift_run__run_transition {{{
shift_run__run_transition <- function(
    store,
    run_id,
    stage,
    message,
    reporter = NULL,
    current = NULL,
    total = NULL
) {
    shift_run_store__run_update(
        store,
        run_id,
        status = "running",
        current_stage = stage,
        last_error = NA_character_
    )
    if (!is.null(reporter)) {
        reporter$stage_started(stage, message, current = current, total = total)
    } else {
        shift_run_store__event_append(store, run_id, stage, "running", message)
    }
    invisible(stage)
}
# }}}

# Build a meaningful interrupt condition after a foreground Ctrl-C so callers
# retain interrupt semantics without rethrowing cli's message-less condition.
# shift_run__cancelled_interrupt {{{
shift_run__cancelled_interrupt <- function(message, run_id, store, stage) {
    structure(
        list(
            message = message,
            call = NULL,
            run_id = run_id,
            store = store,
            stage = stage
        ),
        class = c("epwshiftr_shift_cancelled", "interrupt", "condition")
    )
}
# }}}

# Persist terminal failure or cancellation state for shift_run__plan_run() and
# rethrow with interrupt or structured run-abort semantics intact.
# shift_run__plan_handle_failure {{{
shift_run__plan_handle_failure <- function(e, ctx) {
    interrupted <- inherits(e, "interrupt")
    requested <- interrupted &&
        !is.null(ctx$job_id) &&
        tryCatch(
            shift_run_store__job_cancel_requested(ctx$store, ctx$job_id),
            error = function(err) FALSE
        )
    message <- if (requested) {
        "Cancellation requested by user."
    } else {
        conditionMessage(e)
    }
    if (
        interrupted &&
            (is.null(message) ||
                !length(message) ||
                is.na(message) ||
                !nzchar(message))
    ) {
        message <- "Interrupted by user."
    }
    cancelled <- interrupted || inherits(e, "epwshiftr_shift_cancelled")
    final_status <- if (isTRUE(cancelled)) "cancelled" else "failed"
    resolution <- if (inherits(e, "epwshiftr_shift_resolution_error")) {
        e$resolution
    } else {
        NULL
    }
    failure_summary <- if (is.null(resolution)) {
        term__error_summary(message)
    } else {
        as.character(resolution$summary)[[1L]]
    }
    failure_details <- utils::modifyList(
        ctx$reporter$context(),
        c(
            list(outcome = final_status, error_summary = failure_summary),
            shift_stage__coalesce(resolution, list())
        )
    )
    try(
        shift_run_store__publish_result(
            ctx$store,
            ctx$run_id,
            run = list(
                status = final_status,
                current_stage = ctx$current_stage,
                last_error = message
            ),
            event = list(
                stage = ctx$current_stage,
                status = final_status,
                message = message,
                details = failure_details
            )
        ),
        silent = TRUE
    )
    debug <- shift_ui__ui_at_least(ctx$reporter$ui(), "debug")
    if (interrupted) {
        ctx$reporter$run_failed(
            paste(
                sprintf(
                    "Future EPW run %s cancelled during %s.",
                    ctx$run_id,
                    ctx$current_stage
                ),
                shift_print__failure_context(failure_details, debug = debug)
            ),
            cancelled = TRUE
        )
        stop(shift_run__cancelled_interrupt(
            message,
            ctx$run_id,
            ctx$store$path,
            ctx$current_stage
        ))
    }
    ctx$reporter$run_failed(
        message = failure_summary,
        cancelled = cancelled,
        details = failure_details
    )
    if (isTRUE(cancelled)) {
        stop(e)
    }
    shift_run__abort_run(
        e,
        ctx$run_id,
        ctx$store$path,
        ctx$current_stage,
        failure_details,
        debug = debug
    )
}
# }}}

# Raise a structured, actionable epwshiftr_shift_error condition with inspect,
# retry, and log commands for a failed run.
# shift_run__abort_run {{{
shift_run__abort_run <- function(
    error,
    run_id,
    store_path,
    stage,
    details,
    debug = FALSE
) {
    res <- if (inherits(error, "epwshiftr_shift_resolution_error")) {
        error$resolution
    }
    message <- conditionMessage(error)
    fctx <- if (is.null(res)) {
        shift_print__failure_context(details, debug = debug)
    } else {
        ""
    }
    ev <- shift_print__resolution_evidence(res)
    inspect_cmd <- shift_print__run_command(
        "shift_inspect",
        run_id,
        store_path,
        'what = "diagnostics"'
    )
    resume_cmd <- shift_print__run_command("shift_resume", run_id, store_path)
    logs_cmd <- shift_print__run_command(
        "shift_inspect",
        run_id,
        store_path,
        'what = "logs", tail = 20L'
    )
    cause <- if (is.null(res)) {
        term__error_summary(message)
    } else {
        shift_stage__coalesce(res$cause, res$summary)
    }
    cli::cli_abort(
        c(
            "Future EPW run {.val {run_id}} failed during {.val {stage}}.",
            "x" = paste0("Cause: ", cause),
            if (length(ev)) stats::setNames(ev, rep("i", length(ev))),
            if (nzchar(fctx)) c("i" = fctx),
            if (!is.null(res) && identical(res$recovery, "change_request")) {
                c(
                    "!" = paste(
                        "Resuming this request unchanged will repeat the",
                        "coverage failure. Adjust the climate selection or reference first."
                    )
                )
            },
            "i" = "Inspect: {.code {inspect_cmd}}",
            if (is.null(res) || isTRUE(res$retryable)) {
                c("i" = "Retry: {.code {resume_cmd}}")
            },
            "i" = "Logs: {.code {logs_cmd}}"
        ),
        class = "epwshiftr_shift_error",
        run_id = run_id,
        store = store_path,
        stage = stage,
        original_message = message,
        source_error = error,
        call = NULL
    )
}
# }}}

# Return the future/reference role metadata used by both download and extraction
# phases of shift_run__plan_run().
# shift_run__plan_role_specs {{{
shift_run__plan_role_specs <- function(meta, future_stage, reference_stage) {
    roles <- list(
        future = list(
            stage = future_stage,
            experiments = if (is.null(meta$climate)) {
                meta$request@meta$experiment
            } else {
                meta$climate@scenarios
            },
            periods = meta$periods,
            overrides = meta$extract,
            message = "Extracting future climate data."
        )
    )
    if (!is.null(reference_stage)) {
        roles$reference <- list(
            stage = reference_stage,
            experiments = meta$reference@experiment,
            periods = meta$reference@periods,
            overrides = meta$reference@extract,
            message = "Extracting historical reference climate data."
        )
    }
    roles
}
# }}}

# Phase 1: resolve complete CMIP6 inputs and persist the immutable selection.
# shift_run__plan_phase_resolve {{{
shift_run__plan_phase_resolve <- function(ctx) {
    resolved_inputs <- shift_resolve__collect_resolved_inputs(
        ctx$plan,
        ctx$run_id,
        reporter = ctx$reporter,
        job_id = ctx$job_id
    )
    selection <- data.table::as.data.table(resolved_inputs$selection)
    selected_partitions <- shift_print__format_cmip6_partitions(selection)
    cases <- shift_resolve__resolved_expected_cases(ctx$plan, selection)
    resolved <- list(
        index_node = resolved_inputs$index_node,
        selection = as.data.frame(selection),
        member = unique(selection$variant_label),
        grid = unique(selection$grid_label),
        partitions = selected_partitions
    )
    ctx$plan@meta$resolved <- resolved
    reference_files <- resolved_inputs$reference_files
    shift_run_store__run_update(
        ctx$store,
        ctx$run_id,
        resolved_spec_json = shift_persist__spec_json(resolved),
        query_id = resolved_inputs$files@ids$query_id,
        reference_query_id = if (is.null(reference_files)) {
            NA_character_
        } else {
            reference_files@ids$query_id
        }
    )
    shift_run_store__cases_write(ctx$store, ctx$run_id, cases)
    ctx$reporter$cases_updated(cases)
    resolved_node_label <- shift_ui_view__node_label(
        resolved_inputs$index_node
    )
    ctx$reporter$stage_completed(
        sprintf(
            "Resolved %s with member %s and partitions %s.",
            resolved_node_label,
            paste(unique(selection$variant_label), collapse = ", "),
            selected_partitions
        ),
        details = list(
            node = resolved_inputs$index_node,
            future_files = as.integer(resolved_inputs$files@meta$file_count),
            reference_files = if (is.null(reference_files)) {
                0L
            } else {
                as.integer(reference_files@meta$file_count)
            },
            member = unique(selection$variant_label),
            grid = unique(selection$grid_label),
            partitions = selected_partitions
        )
    )
    list(
        selection = selection,
        cases = cases,
        future_stage = resolved_inputs$files,
        reference_stage = reference_files
    )
}
# }}}

# Phase 2: download selected future and optional historical source files.
# shift_run__plan_phase_download {{{
shift_run__plan_phase_download <- function(ctx, resolved) {
    roles <- shift_run__plan_role_specs(
        ctx$meta,
        resolved$future_stage,
        resolved$reference_stage
    )
    download_args <- utils::modifyList(
        list(
            run = TRUE,
            background = FALSE,
            resume = ctx$resume,
            overwrite = ctx$overwrite,
            # The workflow reporter owns presentation. Native downloader
            # bars remain disabled while callbacks publish byte/file
            # metrics into the shared fixed status region.
            progress = FALSE
        ),
        ctx$meta$download
    )
    stages <- list(
        future = resolved$future_stage,
        reference = resolved$reference_stage
    )
    for (role in names(roles)) {
        input <- roles[[role]]
        filtered <- shift_resolve__files_for_partitions(
            input$stage,
            resolved$selection,
            experiments = input$experiments,
            years = unique(as.integer(input$periods$year)),
            role = role
        )
        stages[[role]] <- shift_run__do_call_with_reporter(
            ctx$reporter,
            shift_download,
            c(
                list(filtered),
                utils::modifyList(download_args, list(session_label = role))
            )
        )
    }
    ctx$reporter$stage_completed("Downloaded selected CMIP6 source files.")
    stages
}
# }}}

# Phase 3: extract future and optional historical climate series and derive hurs.
# shift_run__plan_phase_extract {{{
shift_run__plan_phase_extract <- function(
    ctx,
    selection,
    future_stage,
    reference_stage
) {
    fallback <- if (identical(ctx$control@download, "never")) {
        "error"
    } else {
        "auto"
    }
    roles <- shift_run__plan_role_specs(ctx$meta, future_stage, reference_stage)
    climates <- coverages <- stats::setNames(
        vector("list", length(roles)),
        names(roles)
    )
    # Re-acquiring after saved-extract validation failed must overwrite only
    # plans whose saved artifacts actually failed integrity validation.
    if (!isTRUE(ctx$overwrite) && isTRUE(ctx$repair_corrupted)) {
        shift_run__reset_invalid_extract_plans(ctx$store, ctx$exclude_run_ids)
    }
    extract_overwrite <- isTRUE(ctx$overwrite)
    # Future and reference are two ordered I/O stages. Share their
    # execution contract while preserving role-specific selection and overrides.
    for (role in names(roles)) {
        input <- roles[[role]]
        ctx$enter_stage(paste0("extract_", role), input$message)
        extracted <- shift_run__extract_selected_partitions(
            input$stage,
            selection = selection,
            experiments = input$experiments,
            site = ctx$meta$site,
            periods = input$periods,
            role = role,
            time = shift_spec__method_time_window(
                input$periods,
                ctx$meta$recipe
            ),
            method = ctx$control@extraction_method,
            fallback = fallback,
            overwrite = extract_overwrite,
            resume = ctx$resume,
            overrides = input$overrides,
            reporter = ctx$reporter
        )
        extracted <- shift_climate__derive_hurs_climate(
            extracted,
            ctx$meta$recipe,
            overwrite = extract_overwrite,
            resume = ctx$resume,
            reporter = ctx$reporter
        )
        coverage <- shift_coverage(extracted)
        climates[[role]] <- extracted
        coverages[[role]] <- coverage
        completed <- sum(coverage$complete %in% TRUE)
        ctx$reporter$stage_completed(
            sprintf(
                "Extracted %s climate: %d/%d plan(s) complete.",
                role,
                completed,
                nrow(coverage)
            ),
            details = list(
                plans_completed = completed,
                plans_total = nrow(coverage),
                variables = length(unique(coverage$variable_id))
            )
        )
    }
    list(
        climate = climates$future,
        reference_climate = climates$reference,
        coverages = coverages,
        method_reference = shift_stage__coalesce(
            climates$reference,
            ctx$meta$reference
        )
    )
}
# }}}

# Phase 4: validate case/reference coverage and restrict plans to ready cases.
# shift_run__plan_phase_coverage {{{
shift_run__plan_phase_coverage <- function(
    ctx,
    cases,
    extracted,
    reference_stage
) {
    method_reference <- extracted$method_reference
    reference_coverage <- if (!is.null(extracted$reference_climate)) {
        extracted$coverages$reference
    } else if (S7::S7_inherits(method_reference, ShiftClimate)) {
        shift_coverage(method_reference)
    } else if (
        S7::S7_inherits(method_reference, ShiftReferenceSpec) &&
            identical(method_reference@mode, "plan")
    ) {
        ctx$store$coverage(plan_id = method_reference@plan_id)
    } else {
        data.table::data.table()
    }
    if (
        S7::S7_inherits(method_reference, ShiftClimate) &&
            is.null(reference_stage)
    ) {
        # Manual ShiftClimate references receive the same canonical
        # derivation contract as automatically extracted historical data.
        method_reference <- shift_climate__derive_hurs_climate(
            method_reference,
            ctx$meta$recipe,
            overwrite = ctx$overwrite,
            resume = ctx$resume,
            reporter = ctx$reporter
        )
        reference_coverage <- shift_coverage(method_reference)
    }
    cases <- shift_run__case_fulfilment(
        cases,
        future_coverage = extracted$coverages$future,
        reference_coverage = reference_coverage,
        required_variables = epw_morph_variables(ctx$meta$recipe),
        requires_reference = !is.null(method_reference),
        requirements = morpher__variable_requirements(ctx$meta$recipe)
    )
    shift_run_store__cases_write(ctx$store, ctx$run_id, cases)
    ready <- cases[status == "ready"]
    missing <- cases[status == "missing"]
    if (nrow(missing)) {
        outcome <- if (isTRUE(ctx$control@allow_partial)) {
            "skipped"
        } else {
            "failed"
        }
        for (i in seq_len(nrow(missing))) {
            ctx$reporter$notice(
                sprintf(
                    "Missing %s/%s: %s",
                    missing$experiment_id[[i]],
                    missing$period[[i]],
                    missing$missing_reason[[i]]
                ),
                outcome = outcome,
                details = list(
                    unit_type = "future_epw_case",
                    scenario = missing$experiment_id[[i]],
                    period = missing$period[[i]],
                    outcome = outcome
                )
            )
        }
    }
    if (!nrow(ready)) {
        cli::cli_abort(
            "Zero requested future EPW cases have complete required climate inputs."
        )
    }
    if (nrow(missing) && !isTRUE(ctx$control@allow_partial)) {
        cli::cli_abort(c(
            "Not all requested future EPW cases are complete.",
            "x" = sprintf(
                "%s/%s/%s: %s",
                missing$source_id,
                missing$experiment_id,
                missing$period,
                missing$missing_reason
            ),
            "i" = "Set `allow_partial = TRUE` in shift_control() to process only complete cases."
        ))
    }
    ctx$reporter$stage_completed(
        sprintf(
            "Coverage ready for %d/%d requested case(s).",
            nrow(ready),
            nrow(cases)
        ),
        details = list(ready = nrow(ready), missing = nrow(missing))
    )
    ctx$reporter$cases_updated(cases, show = TRUE)
    climate <- shift_run__climate_for_cases(
        extracted$climate,
        cases,
        reference = FALSE
    )
    if (S7::S7_inherits(method_reference, ShiftClimate)) {
        method_reference <- shift_run__climate_for_cases(
            method_reference,
            cases,
            reference = TRUE
        )
    }
    shift_run_store__run_update(
        ctx$store,
        ctx$run_id,
        plan_ids_json = shift_persist__spec_json(climate@ids$plan_id),
        reference_plan_ids_json = if (
            S7::S7_inherits(method_reference, ShiftClimate)
        ) {
            shift_persist__spec_json(method_reference@ids$plan_id)
        } else {
            NA_character_
        }
    )
    list(cases = cases, climate = climate, method_reference = method_reference)
}
# }}}

# Phase 5: morph ready cases, write/export EPWs, and publish terminal run state.
# shift_run__plan_phase_morph_export {{{
shift_run__plan_phase_morph_export <- function(ctx, checked) {
    ctx$enter_stage("morph", "Morphing all complete requested cases.")
    morph_args <- utils::modifyList(
        list(
            baseline = ctx$meta$site,
            transform = ctx$meta$transform,
            reference = checked$method_reference,
            calibration = ctx$meta$observed_reference,
            strict = ctx$control@strict,
            complete_only = TRUE,
            by = c("source_id", "experiment_id", "variant_label", "period"),
            overwrite = ctx$overwrite,
            resume = ctx$resume
        ),
        ctx$meta$morph
    )
    climate_input <- checked$climate
    if (!is.null(ctx$meta$reanalysis_store)) {
        climate_input@meta$reanalysis_store <- ctx$meta$reanalysis_store
    }
    morphed <- shift_run__do_call_with_reporter(
        ctx$reporter,
        shift_morph,
        c(list(climate_input), morph_args)
    )
    shift_run_store__run_update(
        ctx$store,
        ctx$run_id,
        morph_id = morphed@ids$morph_id
    )
    # Scientific warnings belong to the completed run receipt, not only to
    # the transient ShiftMorphed object returned inside this process.
    shift_run_store__diagnostics_record(
        ctx$store,
        ctx$run_id,
        morphed@diagnostics
    )
    cases <- shift_run__apply_morph_case_status(
        checked$cases,
        morphed@meta$cases
    )
    shift_run_store__cases_write(ctx$store, ctx$run_id, cases)
    show_detail <- shift_ui__ui_at_least(ctx$reporter$ui(), "detail")
    ctx$reporter$cases_updated(cases, show = show_detail)
    morphed_count <- sum(cases$status == "ready")
    failed_morph_count <- sum(cases$status == "failed")
    ctx$reporter$stage_completed(
        sprintf(
            "Morphed %d requested case(s); %d failed independently.",
            morphed_count,
            failed_morph_count
        ),
        details = list(completed = morphed_count, failed = failed_morph_count)
    )

    ctx$enter_stage("write_epw", "Writing and exporting final EPW files.")
    epw_args <- utils::modifyList(
        list(
            dir = "outputs/future-epw",
            separate = identical(ctx$control@output_layout, "nested"),
            export_dir = NULL,
            keep_internal_outputs = isTRUE(ctx$control@keep_internal_outputs),
            reclaim_morph_parquet = TRUE,
            overwrite = ctx$overwrite,
            resume = ctx$resume,
            repair_corrupted = isTRUE(ctx$repair_corrupted),
            owned_export_paths = shift_stage__coalesce(
                ctx$owned_export_paths,
                character()
            ),
            owned_output_ids = shift_stage__coalesce(
                ctx$owned_output_ids,
                character()
            ),
            exclude_run_ids = shift_stage__coalesce(
                ctx$exclude_run_ids,
                character()
            )
        ),
        ctx$meta$epw
    )
    outputs_stage <- shift_run__do_call_with_reporter(
        ctx$reporter,
        shift_run__write_morphed_outputs,
        c(list(morphed), epw_args)
    )
    output_rows <- shift_outputs(outputs_stage)
    cases <- shift_run__complete_output_cases(cases, output_rows)
    shift_run_store__cases_write(ctx$store, ctx$run_id, cases)
    ctx$reporter$cases_updated(cases, show = show_detail)
    output_count <- nrow(output_rows)
    if (!output_count) {
        cli::cli_abort("The workflow produced zero final EPW files.")
    }
    ctx$reporter$stage_completed(sprintf(
        "Wrote and exported %d EPW file(s).",
        output_count
    ))
    final_status <- if (all(cases[required %in% TRUE]$status == "completed")) {
        "completed"
    } else {
        "partial"
    }
    shift_run_store__publish_result(
        ctx$store,
        ctx$run_id,
        run = list(
            status = final_status,
            current_stage = "completed",
            last_error = NA_character_
        ),
        event = list(
            stage = "completed",
            status = final_status,
            message = sprintf("Produced %d final EPW file(s).", output_count)
        ),
        snapshot = FALSE
    )
    run <- shift_run_store__run_handle(
        ctx$store,
        ctx$run_id,
        output_stage = outputs_stage,
        plan = ctx$plan
    )
    repro_future__maybe_auto_write_lock(run)
    shift_run_store__live_snapshot(ctx$store, ctx$run_id, urgent = TRUE)
    ctx$reporter$run_completed(run, shift_outputs(run, refresh = FALSE))
    run
}
# }}}

# Reconstruct ready climate stages directly from complete persisted extraction
# plans during resume so offline EPW repair works without remote catalog or
# subset-store re-resolution across foreground and background execution.
# shift_run__plan_phase_saved_extracts {{{
shift_run__plan_phase_saved_extracts <- function(ctx) {
    if (
        !isTRUE(ctx$resume) ||
            !isTRUE(shift_run__extracts_complete(ctx$store, ctx$run_id))
    ) {
        return(NULL)
    }
    run <- shift_run_store__read_run(ctx$store, ctx$run_id)
    cases <- shift_run_store__cases_read(ctx$store, ctx$run_id)
    if (nrow(run) != 1L || !nrow(cases)) {
        return(NULL)
    }
    future_ids <- shift_run__decode_id_json(run[["plan_ids_json"]][[1L]])
    if (!length(future_ids)) {
        return(NULL)
    }
    ref_ids <- shift_run__decode_id_json(run[["reference_plan_ids_json"]][[1L]])

    future_cov <- ctx$store$coverage(plan_id = future_ids)
    future_climate <- shift_stage__new(
        ShiftClimate,
        "climate",
        store_path = ctx$store$path,
        ids = list(plan_id = future_ids),
        meta = list(
            site = ctx$meta$site,
            periods = ctx$meta$periods,
            variables = unique(future_cov$variable_id),
            coverage = future_cov
        ),
        diagnostics = shift_stage__diagnostics_from_coverage(future_cov)
    )
    future_climate <- shift_climate__derive_hurs_climate(
        future_climate,
        ctx$meta$recipe,
        overwrite = FALSE,
        resume = TRUE,
        reporter = ctx$reporter
    )
    future_cov <- shift_coverage(future_climate)

    ref_climate <- NULL
    ref_cov <- data.table::data.table()
    if (length(ref_ids)) {
        ref_cov <- ctx$store$coverage(plan_id = ref_ids)
        ref_climate <- shift_stage__new(
            ShiftClimate,
            "climate",
            store_path = ctx$store$path,
            ids = list(plan_id = ref_ids),
            meta = list(
                site = ctx$meta$site,
                periods = ctx$meta$reference@periods,
                variables = unique(ref_cov$variable_id),
                coverage = ref_cov
            ),
            diagnostics = shift_stage__diagnostics_from_coverage(ref_cov)
        )
        ref_climate <- shift_climate__derive_hurs_climate(
            ref_climate,
            ctx$meta$recipe,
            overwrite = FALSE,
            resume = TRUE,
            reporter = ctx$reporter
        )
        ref_cov <- shift_coverage(ref_climate)
    }

    list(
        cases = cases,
        extracted = list(
            climate = future_climate,
            reference_climate = ref_climate,
            coverages = list(future = future_cov, reference = ref_cov),
            method_reference = shift_stage__coalesce(
                ref_climate,
                ctx$meta$reference
            )
        ),
        reference_stage = NULL
    )
}
# }}}

# Execute a persisted ShiftPlan through the existing stage primitives while
# enforcing task-level selection, coverage, and completion contracts.
# shift_run__plan_run {{{
shift_run__plan_run <- function(
    x,
    run_id,
    job_id = NULL,
    reporter = NULL,
    resume_existing = FALSE,
    ...
) {
    store <- shift_inspect__store(x, create = TRUE)
    on.exit(try(store$close(), silent = TRUE), add = TRUE)
    if (is.null(reporter)) {
        reporter <- shift_reporter__reporter(
            shift_ui("none"),
            store = store,
            run_id = run_id,
            job_id = job_id
        )
    }
    ctx <- new.env(parent = emptyenv())
    ctx$plan <- x
    ctx$meta <- x@meta
    ctx$control <- x@meta$control
    ctx$store <- store
    ctx$run_id <- run_id
    ctx$job_id <- job_id
    ctx$reporter <- reporter
    ctx$repair_owned_paths <- state__chr_nonempty(x@meta$repair_owned_paths)
    ctx$overwrite <- isTRUE(ctx$control@overwrite)
    ctx$resume <- isTRUE(ctx$control@resume) ||
        isTRUE(resume_existing) ||
        length(ctx$repair_owned_paths) > 0L
    ctx$repair_corrupted <- isTRUE(resume_existing) ||
        length(ctx$repair_owned_paths) > 0L
    run_owned <- shift_run__owned_outputs(store, run_id)
    ctx$owned_export_paths <- collapse::funique(
        c(
            run_owned$paths,
            ctx$repair_owned_paths
        ),
        sort = FALSE
    )
    ctx$owned_output_ids <- collapse::funique(
        c(
            run_owned$output_ids,
            state__chr_nonempty(x@meta$repair_owned_output_ids)
        ),
        sort = FALSE
    )
    ctx$exclude_run_ids <- collapse::funique(
        state__chr_nonempty(c(run_id, x@meta$repair_run_id)),
        sort = FALSE
    )
    ctx$current_stage <- "planned"
    reference_expected <- S7::S7_inherits(
        ctx$meta$reference,
        ShiftReferenceSpec
    ) &&
        identical(ctx$meta$reference@mode, "historical")
    stage_total <- 5L +
        as.integer(identical(ctx$control@download, "always")) +
        as.integer(reference_expected)
    stage_index <- 0L
    ctx$enter_stage <- function(stage, message) {
        stage_index <<- stage_index + 1L
        reporter$check_cancel(stage)
        ctx$current_stage <- shift_run__run_transition(
            store,
            run_id,
            stage,
            message,
            reporter = reporter,
            current = stage_index,
            total = stage_total
        )
    }
    # Reopen the elapsed-time clock for a resumed attempt while preserving the
    # original run start and all prior immutable scientific selections.
    shift_run_store__run_update(
        store,
        run_id,
        status = "running",
        completed_at = as.POSIXct(NA, tz = "UTC"),
        last_error = NA_character_
    )
    failed <- function(e) shift_run__plan_handle_failure(e, ctx)

    tryCatch(
        {
            # Fast path 1: reuse complete persisted extraction Parquets from
            # this run (including detached workers and subset-backed batches).
            saved_extracts <- shift_run__plan_phase_saved_extracts(ctx)
            if (!is.null(saved_extracts)) {
                ctx$enter_stage(
                    "coverage",
                    "Checking requested case and reference coverage."
                )
                checked <- shift_run__plan_phase_coverage(
                    ctx,
                    saved_extracts$cases,
                    saved_extracts$extracted,
                    saved_extracts$reference_stage
                )
                return(shift_run__plan_phase_morph_export(ctx, checked))
            }

            # Fast path 2: reuse verified Stage 2 subset_blocks from the shared
            # root store (or child store) with zero remote ESGF/OPeNDAP calls.
            subset_hit <- subset_adapter__child_extract(ctx)
            if (!is.null(subset_hit)) {
                ctx$enter_stage(
                    "coverage",
                    "Checking requested case and reference coverage."
                )
                checked <- shift_run__plan_phase_coverage(
                    ctx,
                    subset_hit$cases,
                    subset_hit$extracted,
                    subset_hit$reference_stage
                )
                return(shift_run__plan_phase_morph_export(ctx, checked))
            }

            ctx$enter_stage(
                "resolve",
                "Resolving complete CMIP6 workflow inputs."
            )
            resolved <- shift_run__plan_phase_resolve(ctx)
            future_stage <- resolved$future_stage
            reference_stage <- resolved$reference_stage

            if (identical(ctx$control@download, "always")) {
                ctx$enter_stage(
                    "download",
                    "Downloading selected CMIP6 source files."
                )
                downloaded <- shift_run__plan_phase_download(ctx, resolved)
                future_stage <- downloaded$future
                reference_stage <- downloaded$reference
            }

            extracted <- shift_run__plan_phase_extract(
                ctx,
                resolved$selection,
                future_stage,
                reference_stage
            )
            ctx$enter_stage(
                "coverage",
                "Checking requested case and reference coverage."
            )
            checked <- shift_run__plan_phase_coverage(
                ctx,
                resolved$cases,
                extracted,
                reference_stage
            )
            shift_run__plan_phase_morph_export(ctx, checked)
        },
        interrupt = failed,
        error = failed
    )
}
# }}}

# S7::method(shift_morph, ShiftClimate) {{{
S7::method(shift_morph, ShiftClimate) <- function(
    x,
    baseline = NULL,
    transform,
    reference = NULL,
    calibration = NULL,
    strict = TRUE,
    complete_only = TRUE,
    by = c("source_id", "experiment_id", "variant_label", "period"),
    overwrite = FALSE,
    resume = TRUE,
    ui = shift_ui()
) {
    reporter <- shift_run__current_reporter()
    transform__validate_execution_inputs(
        transform,
        reference,
        calibration
    )
    recipe <- transform__recipe(transform)
    checkmate::assert_flag(strict)
    checkmate::assert_flag(complete_only)
    checkmate::assert_character(
        by,
        any.missing = FALSE,
        min.len = 1L,
        unique = TRUE
    )
    checkmate::assert_flag(overwrite)
    checkmate::assert_flag(resume)

    store <- shift_inspect__store(x)
    on.exit(try(store$close(), silent = TRUE), add = TRUE)
    ids <- shift_inspect__ids(x)
    site <- shift_inspect__target(x)
    baseline <- shift_stage__coalesce(baseline, site)
    epw <- shift_spec__resolve_epw(baseline)
    if (is.null(site)) {
        site <- if (S7::S7_inherits(baseline, ShiftSite)) {
            baseline
        } else {
            shift_site(epw)
        }
    }
    periods <- x@meta$periods

    # Subset-blocks adapter bridge: materialize stored 2x2 native GCM
    # neighborhoods for `site` into standard extraction_plan/result tables
    # (strict frequency check, zero remote I/O) before handing off to EpwMorpher.
    if (identical(x@meta$storage, "subset_blocks")) {
        spatial_method <- shift_stage__coalesce(
            x@meta$extraction_method,
            "nearest"
        )
        req_vars <- morpher__input_variables(recipe)
        exp_freqs <- shift_spec__transform_cmip6_frequencies(
            transform,
            req_vars
        )
        fut_exps <- if (
            !is.null(x@meta$climate) &&
                S7::S7_inherits(x@meta$climate, ShiftCmip6Spec)
        ) {
            x@meta$climate@scenarios
        } else {
            setdiff(names(x@meta$years), "historical")
        }
        fut_years <- if (!is.null(periods) && is.data.frame(periods)) {
            sort(unique(as.integer(periods$year)))
        } else if (length(fut_exps) && !is.null(x@meta$years)) {
            sort(unique(unlist(x@meta$years[fut_exps], use.names = FALSE)))
        } else {
            NULL
        }
        fut_mat <- subset_adapter__materialize_to_store(
            source_store = store,
            target_store = store,
            site = site,
            experiments = fut_exps,
            variables = req_vars,
            expected_frequencies = exp_freqs,
            years = fut_years,
            source_keys = ids$source_keys,
            spatial_method = spatial_method,
            overwrite = overwrite
        )
        if (!isTRUE(fut_mat$complete) || !length(fut_mat$plan_ids)) {
            cli::cli_abort(
                "No complete stored CMIP6 subset neighborhoods match site {.val {site@id}} and the requested transform."
            )
        }
        ids$plan_id <- fut_mat$plan_ids
        mat_climate <- shift_stage__new(
            ShiftClimate,
            "climate",
            store_path = store$path,
            ids = list(query_id = fut_mat$query_id, plan_id = fut_mat$plan_ids),
            meta = list(site = site, periods = periods)
        )
        mat_climate <- shift_climate__derive_hurs_climate(
            mat_climate,
            recipe,
            overwrite = overwrite,
            resume = resume,
            reporter = reporter
        )
        ids$plan_id <- mat_climate@ids$plan_id

        # Materialize stored historical subset neighborhoods when:
        # (a) reference is a ShiftReferenceSpec(mode = "historical") and the
        #     recipe accepts model_historical (required OR optional),
        # (b) reference is NULL and the recipe requires model_historical, or
        # (c) reference is a ShiftClimate stage backed by subset_blocks.
        accepts_hist <- isTRUE(morpher__recipe_accepts_reference(recipe))
        requires_hist <- isTRUE(morpher__recipe_requires_reference(recipe))
        ref_is_subset_climate <- S7::S7_inherits(reference, ShiftClimate) &&
            identical(reference@meta$storage, "subset_blocks")
        ref_is_hist_spec <- S7::S7_inherits(reference, ShiftReferenceSpec) &&
            identical(reference@mode, "historical")
        if (
            ref_is_subset_climate ||
                (accepts_hist && ref_is_hist_spec) ||
                (requires_hist && is.null(reference))
        ) {
            ref_src_store <- if (ref_is_subset_climate) {
                reference@store_path
            } else {
                store
            }
            ref_src_keys <- if (ref_is_subset_climate) {
                reference@ids$source_keys
            } else {
                ids$source_keys
            }
            hist_exp <- if (ref_is_hist_spec) {
                reference@experiment
            } else {
                "historical"
            }
            hist_periods <- if (ref_is_hist_spec) {
                reference@periods
            } else if (
                ref_is_subset_climate &&
                    !is.null(reference@meta$years$historical)
            ) {
                yrs_h <- sort(unique(as.integer(
                    reference@meta$years$historical
                )))
                shift_spec__periods_from_input(stats::setNames(
                    list(yrs_h),
                    sprintf("%d-%d", min(yrs_h), max(yrs_h))
                ))
            } else if (!is.null(x@meta$years$historical)) {
                yrs_h <- sort(unique(as.integer(x@meta$years$historical)))
                shift_spec__periods_from_input(stats::setNames(
                    list(yrs_h),
                    sprintf("%d-%d", min(yrs_h), max(yrs_h))
                ))
            } else {
                NULL
            }
            hist_years <- if (!is.null(hist_periods)) {
                sort(unique(as.integer(hist_periods$year)))
            } else {
                NULL
            }
            ref_mat <- subset_adapter__materialize_to_store(
                source_store = ref_src_store,
                target_store = store,
                site = site,
                experiments = hist_exp,
                variables = req_vars,
                expected_frequencies = exp_freqs,
                years = hist_years,
                source_keys = ref_src_keys,
                spatial_method = spatial_method,
                overwrite = overwrite
            )
            if (isTRUE(ref_mat$complete) && length(ref_mat$plan_ids)) {
                ref_climate <- shift_stage__new(
                    ShiftClimate,
                    "climate",
                    store_path = store$path,
                    ids = list(
                        query_id = ref_mat$query_id,
                        plan_id = ref_mat$plan_ids
                    ),
                    meta = list(site = site, periods = hist_periods)
                )
                ref_climate <- shift_climate__derive_hurs_climate(
                    ref_climate,
                    recipe,
                    overwrite = overwrite,
                    resume = resume,
                    reporter = reporter
                )
                reference <- ref_climate
            }
        }
    }

    reference_resolved <- shift_reference__resolve(
        x = x,
        recipe = recipe,
        site = site,
        reference = reference,
        overwrite = overwrite,
        resume = resume,
        reporter = reporter
    )
    observed_resolved <- shift_reference__observed_reference_resolve(
        x = x,
        recipe = recipe,
        site = site,
        observed_reference = calibration,
        overwrite = overwrite,
        resume = resume,
        reporter = reporter
    )

    plan_selection <- shift_resolve__morph_complete_plan_selection(
        store,
        ids$plan_id,
        complete_only = complete_only,
        stage = "morph"
    )
    reference_selection <- shift_resolve__morph_complete_plan_selection(
        store,
        reference_resolved$plan_id,
        complete_only = complete_only,
        stage = "reference"
    )
    observed_selection <- shift_resolve__morph_complete_plan_selection(
        store,
        observed_resolved$plan_id,
        complete_only = complete_only,
        stage = "observed reference"
    )
    morpher <- epw_morpher(
        store,
        epw,
        site_id = site@id,
        transform = transform,
        label = site@label
    )
    workflow <- morpher$workflow(
        plan_id = plan_selection$plan_id,
        periods = periods,
        reference_plan_id = reference_selection$plan_id,
        reference_periods = reference_resolved$periods,
        observed_plan_id = observed_selection$plan_id,
        observed_periods = observed_resolved$periods,
        by = by,
        strict = strict,
        dir = NULL,
        overwrite = overwrite,
        resume = resume,
        reporter = reporter
    )
    summary_id <- unique(workflow$climate$summary_id)[[1L]]
    baseline_id <- unique(workflow$baseline$baseline_id)[[1L]]
    morph_id <- unique(workflow$plan$morph_id)[[1L]]
    diagnostics <- shift_stage__bind_diagnostics(
        plan_selection$diagnostics,
        reference_selection$diagnostics,
        observed_selection$diagnostics,
        shift_stage__diagnostics_normalize(workflow$diagnostics)
    )

    shift_stage__new(
        ShiftMorphed,
        "morphed",
        store_path = x@store_path,
        ids = utils::modifyList(
            ids,
            list(
                plan_id = plan_selection$plan_id,
                summary_id = summary_id,
                baseline_id = baseline_id,
                morph_id = morph_id
            )
        ),
        meta = list(
            climate = x,
            baseline = baseline,
            reference = reference_resolved$reference,
            reference_spec = reference_resolved$spec,
            reference_plan_id = reference_selection$plan_id,
            observed_reference = observed_resolved$reference,
            observed_reference_spec = observed_resolved$spec,
            observed_plan_id = observed_selection$plan_id,
            original_plan_id = ids$plan_id,
            original_reference_plan_id = reference_resolved$plan_id,
            original_observed_plan_id = observed_resolved$plan_id,
            complete_only = complete_only,
            reference_periods = reference_resolved$periods,
            observed_periods = observed_resolved$periods,
            transform = transform,
            recipe = recipe,
            workflow = workflow,
            preflight = workflow$preflight,
            climate_summary = workflow$climate,
            baseline_summary = workflow$baseline,
            preview = workflow$preview,
            plan = workflow$plan,
            cases = workflow$cases,
            results = workflow$results
        ),
        diagnostics = diagnostics
    )
}
# }}}

# Materialize EPWs from a ShiftMorphed stage either directly into an external
# export directory or inside the internal store (with optional copy export).
# shift_run__write_morphed_outputs {{{
shift_run__write_morphed_outputs <- function(
    x,
    dir = NULL,
    separate = TRUE,
    export_dir = NULL,
    keep_internal_outputs = TRUE,
    reclaim_morph_parquet = FALSE,
    overwrite = FALSE,
    resume = TRUE,
    repair_corrupted = FALSE,
    owned_export_paths = character(),
    owned_output_ids = character(),
    exclude_run_ids = character()
) {
    reporter <- shift_run__current_reporter()
    dir <- shift_stage__coalesce(dir, "outputs/future-epw")
    checkmate::assert_string(dir, min.chars = 1L)
    checkmate::assert_flag(separate)
    checkmate::assert_string(export_dir, min.chars = 1L, null.ok = TRUE)
    checkmate::assert_flag(keep_internal_outputs)
    checkmate::assert_flag(reclaim_morph_parquet)
    checkmate::assert_flag(overwrite)
    checkmate::assert_flag(resume)
    checkmate::assert_flag(repair_corrupted)
    checkmate::assert_character(owned_export_paths, any.missing = FALSE)
    checkmate::assert_character(owned_output_ids, any.missing = FALSE)
    checkmate::assert_character(exclude_run_ids, any.missing = FALSE)

    store <- shift_inspect__store(x)
    on.exit(try(store$close(), silent = TRUE), add = TRUE)
    ids <- shift_inspect__ids(x)
    site <- shift_inspect__target(x)
    epw <- shift_spec__resolve_epw(shift_stage__coalesce(x@meta$baseline, site))
    morpher <- epw_morpher(
        store,
        epw,
        site_id = site@id,
        transform = x@meta$transform,
        label = site@label
    )
    outputs <- morpher$write_epw(
        morph_id = ids$morph_id,
        dir = dir,
        separate = separate,
        export_dir = export_dir,
        keep_internal_outputs = keep_internal_outputs,
        overwrite = overwrite,
        resume = resume,
        reclaim_morph_parquet = reclaim_morph_parquet,
        repair_corrupted = repair_corrupted,
        owned_output_paths = owned_export_paths,
        owned_output_ids = owned_output_ids,
        exclude_run_ids = exclude_run_ids,
        reporter = reporter
    )
    if (is.null(export_dir)) {
        outputs <- shift_outputs_enrich__clear_internal_export_fields(outputs)
    }
    paths <- shift_stage__effective_output_paths(outputs)
    resolved_export_dir <- if (!is.null(export_dir)) {
        shift_path__canonical_workflow_path(export_dir)
    } else {
        NULL
    }

    stage <- shift_stage__new(
        ShiftOutputs,
        "outputs",
        store_path = x@store_path,
        ids = ids,
        meta = list(
            morphed = x,
            format = "epw",
            outputs = outputs,
            paths = paths,
            export_dir = resolved_export_dir
        ),
        diagnostics = shift_stage__diagnostics_empty()
    )
    if (!is.null(export_dir) && isTRUE(keep_internal_outputs)) {
        stage <- shift_export__export_outputs(
            stage,
            dir = export_dir,
            separate = separate,
            overwrite = overwrite,
            resume = resume,
            repair_corrupted = repair_corrupted,
            owned_export_paths = owned_export_paths,
            owned_output_ids = owned_output_ids,
            exclude_run_ids = exclude_run_ids,
            reporter = reporter
        )
    }
    stage
}
# }}}

# S7::method(shift_write, ShiftMorphed) {{{
S7::method(shift_write, ShiftMorphed) <- function(
    x,
    dir = NULL,
    separate = TRUE,
    export_dir = NULL,
    overwrite = FALSE,
    resume = TRUE,
    ui = shift_ui()
) {
    shift_run__write_morphed_outputs(
        x = x,
        dir = dir,
        separate = separate,
        export_dir = export_dir,
        keep_internal_outputs = TRUE,
        overwrite = overwrite,
        resume = resume
    )
}
# }}}

# S7::method(shift_write, ShiftOutputs) {{{
S7::method(shift_write, ShiftOutputs) <- function(
    x,
    dir = NULL,
    separate = TRUE,
    export_dir = NULL,
    overwrite = FALSE,
    resume = TRUE,
    ui = shift_ui()
) {
    target_dir <- shift_export__resolve_target_dir(dir, export_dir)
    checkmate::assert_flag(separate)
    checkmate::assert_flag(overwrite)
    checkmate::assert_flag(resume)
    shift_export__export_outputs(
        x,
        dir = target_dir,
        separate = separate,
        overwrite = overwrite,
        resume = resume,
        reporter = shift_run__current_reporter()
    )
}
# }}}

# Unwrap a persisted ShiftRun to its latest completed stage and validate that
# the stage matches what the target continuation function accepts.
# shift_run__unwrap_stage {{{
shift_run__unwrap_stage <- function(x, expected, fn) {
    run <- shift_inspect__refresh(x)
    status <- shift_status(run, refresh = FALSE)
    current_stage <- state__chr1(run@meta$run$current_stage[[1L]])
    if (is.na(current_stage) || !nzchar(current_stage)) {
        current_stage <- "unknown"
    }
    if (status %in% STATE_ACTIVE_STATUSES) {
        cli::cli_abort(c(
            "Shift run {.val {run@ids$run_id}} is currently {.val {status}} at stage {.val {current_stage}} and cannot be passed to {.fn {fn}} yet.",
            "i" = "Wait for the run to finish with {.fn shift_watch} before continuing."
        ))
    }
    stage <- tryCatch(
        shift_inspect__result(run),
        error = function(e) e
    )
    if (inherits(stage, "error")) {
        cli::cli_abort(c(
            "Shift run {.val {run@ids$run_id}} has no completed stage to pass to {.fn {fn}}.",
            "i" = "Current status is {.val {status}} at stage {.val {current_stage}}.",
            "x" = conditionMessage(stage)
        ))
    }
    matched <- any(vapply(
        expected,
        function(cls) S7::S7_inherits(stage, cls),
        logical(1L)
    ))
    if (!isTRUE(matched)) {
        stage_name <- if (S7::S7_inherits(stage, ShiftStage)) {
            stage@stage
        } else {
            current_stage
        }
        stage_class <- class(stage)[[1L]]
        expected_labels <- paste(
            sprintf(
                "<%s>",
                vapply(expected, function(cls) cls@name, character(1L))
            ),
            collapse = " or "
        )
        next_hint <- if (S7::S7_inherits(stage, ShiftFiles)) {
            "Continue with {.fn shift_download} or {.fn shift_extract}."
        } else if (S7::S7_inherits(stage, ShiftDownload)) {
            "Continue with {.fn shift_extract}."
        } else if (S7::S7_inherits(stage, ShiftClimate)) {
            "Continue with {.fn shift_morph}."
        } else if (S7::S7_inherits(stage, ShiftMorphed)) {
            "Continue with {.fn shift_write}."
        } else if (S7::S7_inherits(stage, ShiftOutputs)) {
            "Export with {.fn shift_write} or inspect with {.fn shift_outputs}."
        } else {
            NULL
        }
        bullets <- c(
            "Shift run {.val {run@ids$run_id}} is currently at stage {.val {stage_name}} ({.cls {stage_class}}), which cannot be passed to {.fn {fn}}.",
            "i" = "{.fn {fn}} expects {expected_labels}."
        )
        if (!is.null(next_hint)) {
            bullets <- c(bullets, "i" = next_hint)
        }
        cli::cli_abort(bullets)
    }
    stage
}
# }}}

# S7::method(shift_download, ShiftRun) {{{
S7::method(shift_download, ShiftRun) <- function(
    x,
    downloader = NULL,
    run = TRUE,
    background = FALSE,
    resume = TRUE,
    overwrite = FALSE,
    session_label = NULL,
    ui = shift_ui(),
    ...
) {
    stage <- shift_run__unwrap_stage(x, list(ShiftFiles), "shift_download")
    shift_download(
        stage,
        downloader = downloader,
        run = run,
        background = background,
        resume = resume,
        overwrite = overwrite,
        session_label = session_label,
        ui = ui,
        ...
    )
}
# }}}

# S7::method(shift_extract, ShiftRun) {{{
S7::method(shift_extract, ShiftRun) <- function(
    x,
    sites = NULL,
    periods = NULL,
    variables = NULL,
    time = NULL,
    filters = list(),
    extraction_method = "nearest",
    fallback = c("auto", "error"),
    overwrite = FALSE,
    resume = TRUE,
    store = NULL,
    ui = shift_ui(),
    years = NULL,
    transform = NULL,
    acquisition = c("opendap", "auto", "http")
) {
    stage <- shift_run__unwrap_stage(
        x,
        list(ShiftFiles, ShiftDownload),
        "shift_extract"
    )
    shift_extract(
        stage,
        sites = sites,
        periods = periods,
        variables = variables,
        time = time,
        filters = filters,
        extraction_method = extraction_method,
        fallback = fallback,
        overwrite = overwrite,
        resume = resume,
        store = store,
        ui = ui,
        years = years,
        transform = transform,
        acquisition = acquisition
    )
}
# }}}

# S7::method(shift_morph, ShiftRun) {{{
S7::method(shift_morph, ShiftRun) <- function(
    x,
    baseline = NULL,
    transform,
    reference = NULL,
    calibration = NULL,
    strict = TRUE,
    complete_only = TRUE,
    by = c("source_id", "experiment_id", "variant_label", "period"),
    overwrite = FALSE,
    resume = TRUE,
    ui = shift_ui()
) {
    stage <- shift_run__unwrap_stage(x, list(ShiftClimate), "shift_morph")
    shift_morph(
        stage,
        baseline = baseline,
        transform = transform,
        reference = reference,
        calibration = calibration,
        strict = strict,
        complete_only = complete_only,
        by = by,
        overwrite = overwrite,
        resume = resume,
        ui = ui
    )
}
# }}}

# S7::method(shift_write, ShiftRun) {{{
S7::method(shift_write, ShiftRun) <- function(
    x,
    dir = NULL,
    separate = TRUE,
    export_dir = NULL,
    overwrite = FALSE,
    resume = TRUE,
    ui = shift_ui()
) {
    stage <- shift_run__unwrap_stage(
        x,
        list(ShiftMorphed, ShiftOutputs),
        "shift_write"
    )
    shift_write(
        stage,
        dir = dir,
        separate = separate,
        export_dir = export_dir,
        overwrite = overwrite,
        resume = resume,
        ui = ui
    )
}
# }}}

# Combine independently planned extraction partitions into one climate stage.
# Coverage is re-read from the store for the union of plan IDs so resume and
# diagnostics use the same durable view as an ordinary shift_extract() call.
# shift_run__combine_climate_stages {{{
shift_run__combine_climate_stages <- function(stages) {
    stages <- Filter(
        function(stage) S7::S7_inherits(stage, ShiftClimate),
        stages
    )
    if (!length(stages)) {
        cli::cli_abort(
            "No CMIP6 extraction partition produced a climate stage."
        )
    }
    if (length(stages) == 1L) {
        return(stages[[1L]])
    }
    first <- stages[[1L]]
    plan_id <- unique(unlist(
        lapply(stages, function(stage) stage@ids$plan_id),
        use.names = FALSE
    ))
    query_id <- unique(unlist(
        lapply(stages, function(stage) stage@ids$query_id),
        use.names = FALSE
    ))
    coverage <- shift_inspect__with_store(
        first,
        function(store) store$coverage(plan_id = plan_id)
    )
    bind_meta <- function(name) {
        values <- lapply(stages, function(stage) stage@meta[[name]])
        values <- Filter(is.data.frame, values)
        if (!length(values)) {
            NULL
        } else {
            data.table::rbindlist(values, use.names = TRUE, fill = TRUE)
        }
    }
    upstream_name <- if (S7::S7_inherits(first@meta$download, ShiftDownload)) {
        "download"
    } else {
        "files"
    }
    upstream <- first@meta[[upstream_name]]
    shift_stage__new(
        ShiftClimate,
        "climate",
        store_path = first@store_path,
        ids = list(query_id = query_id, plan_id = plan_id),
        meta = c(
            stats::setNames(list(upstream), upstream_name),
            list(
                site = first@meta$site,
                periods = first@meta$periods,
                variables = unique(unlist(
                    lapply(stages, function(stage) stage@meta$variables),
                    use.names = FALSE
                )),
                plan = bind_meta("plan"),
                processed = bind_meta("processed"),
                coverage = coverage
            )
        ),
        diagnostics = shift_stage__diagnostics_from_coverage(coverage)
    )
}
# }}}

# Extract each exact source/member/table/grid partition separately and merge the
# resulting plan IDs only after planning. Selection facets are re-applied after
# user extraction overrides so workflow intent cannot be widened accidentally.
# shift_run__extract_selected_partitions {{{
shift_run__extract_selected_partitions <- function(
    stage,
    selection,
    experiments,
    site,
    periods,
    role = c("future", "reference"),
    time = NULL,
    method = "nearest",
    fallback = "auto",
    overwrite = FALSE,
    resume = TRUE,
    overrides = list(),
    reporter = NULL
) {
    role <- match.arg(role)
    partitions <- shift_resolve__selection_partition_rows(selection, role)
    groups <- unique(partitions[, .(
        source_id,
        variant_label,
        frequency,
        table_id,
        grid_label
    )])
    stages <- vector("list", nrow(groups))
    custom_filters <- shift_stage__coalesce(overrides$filters, list())
    overrides$filters <- NULL
    if ("method" %in% names(overrides)) {
        if (!"extraction_method" %in% names(overrides)) {
            overrides$extraction_method <- overrides$method
        }
        overrides$method <- NULL
    }
    for (i in seq_len(nrow(groups))) {
        group <- groups[i]
        variables <- unique(partitions[
            shift_resolve__catalog_match(source_id, group$source_id[[1L]]) &
                shift_resolve__catalog_match(
                    variant_label,
                    group$variant_label[[1L]]
                ) &
                shift_resolve__catalog_match(frequency, group$frequency[[1L]]) &
                shift_resolve__catalog_match(table_id, group$table_id[[1L]]) &
                shift_resolve__catalog_match(
                    grid_label,
                    group$grid_label[[1L]]
                ),
            variable_id
        ])
        exact_filters <- list(
            source_id = group$source_id[[1L]],
            experiment_id = experiments,
            variant_label = group$variant_label[[1L]],
            grid_label = group$grid_label[[1L]],
            frequency = group$frequency[[1L]],
            table_id = group$table_id[[1L]]
        )
        args <- utils::modifyList(
            list(
                sites = site,
                periods = periods,
                variables = variables,
                time = time,
                filters = utils::modifyList(custom_filters, exact_filters),
                extraction_method = method,
                fallback = fallback,
                overwrite = overwrite,
                resume = resume
            ),
            overrides
        )
        # Re-pin scientific selection fields after generic overrides.
        args$sites <- site
        args$periods <- periods
        args$variables <- variables
        args$filters <- utils::modifyList(custom_filters, exact_filters)
        args$overwrite <- overwrite
        args$resume <- resume
        if (identical(fallback, "error")) {
            args$fallback <- "error"
        }
        stages[[i]] <- shift_run__do_call_with_reporter(
            reporter,
            shift_extract,
            c(list(stage), args)
        )
    }
    shift_run__combine_climate_stages(stages)
}
# }}}

# vim: fdm=marker :
