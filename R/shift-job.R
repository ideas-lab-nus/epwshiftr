#' @include shift-stage.R shift-run-store.R
NULL

# Orchestrate persisted shift jobs: resume, watch, cancel, background worker
# launch, and detached worker entry. All DuckDB shift_run* persistence,
# sidecar snapshots, and lock-fallback reconciliation live in shift-run-store.R.

# Rebuild a persisted future-weather plan along with any immutable resolved
# CMIP6 selection stored alongside the run row.
# shift_job__plan_from_run_row {{{
shift_job__plan_from_run_row <- function(row, store_path) {
    spec <- shift_run_store__decode_json(row$spec_json, strict = TRUE)
    shift_persist__verify_baseline_identity(spec)
    plan <- shift_persist__plan_from_spec(spec, store = store_path)
    resolved <- shift_run_store__decode_json(
        row$resolved_spec_json,
        default = NULL,
        strict = TRUE
    )
    if (!is.null(resolved)) {
        # Resolved member/grid/node choices are immutable across resume.
        plan@meta$resolved <- resolved
    }
    if ("write_lock" %in% names(row) && isTRUE(row$write_lock[[1L]])) {
        plan@meta$control@write_lock <- TRUE
    }
    plan
}
# }}}

# Rebuild one failed, cancelled, or partial standalone step from its immutable
# input and scientific spec. UI choices are supplied by the new attempt and are
# intentionally absent from the persisted step hash.
# shift_job__resume_generic_task {{{
shift_job__resume_generic_task <- function(run, step, ui, background = FALSE) {
    # The public resume path checks resumability and the saved input before
    # changing run state; this executor only restores that accepted request.
    input_ref <- shift_run_store__decode_json(
        step$input_stage_json,
        simplify = FALSE,
        strict = TRUE
    )
    input <- shift_persist__stage_from_ref(input_ref)
    spec <- shift_run_store__decode_json(step$spec_json, strict = TRUE)
    task <- as.character(step$task[[1L]])
    # A queued download is a durable checkpoint even when transfer never
    # returned. Carry its session into the next attempt instead of enqueueing
    # new task IDs whose partial-file names would no longer match.
    if (identical(task, "download")) {
        checkpoint <- shift_run_store__decode_json(
            step$output_stage_json,
            default = NULL,
            simplify = FALSE,
            strict = TRUE
        )
        if (!is.null(checkpoint)) {
            session_id <- state__chr1(unlist(checkpoint$ids$session_id))
            if (!is.na(session_id) && nzchar(session_id)) {
                input@ids$session_id <- session_id
            }
        }
    }
    if (isTRUE(background) && !identical(task, "download")) {
        cli::cli_abort(
            "Background resume is currently supported only for standalone download steps."
        )
    }

    call <- switch(
        task,
        datasets = list(
            what = shift_datasets,
            args = list(
                input,
                store = run@store_path,
                all = isTRUE(spec$all),
                limit = spec$limit,
                ui = ui
            )
        ),
        collect = list(
            what = shift_collect,
            args = c(
                list(
                    input,
                    store = run@store_path,
                    fields = as.character(spec$fields),
                    all = isTRUE(spec$all),
                    limit = spec$limit,
                    label = state__chr1(spec$label),
                    ui = ui
                ),
                shift_stage__coalesce(spec$options, list())
            )
        ),
        download = list(
            what = shift_download,
            args = c(
                list(
                    input,
                    run = isTRUE(spec$run),
                    background = isTRUE(background) || isTRUE(spec$background),
                    resume = TRUE,
                    overwrite = isTRUE(spec$overwrite),
                    session_label = state__chr1(spec$session_label),
                    ui = ui
                ),
                shift_stage__coalesce(spec$options, list())
            )
        ),
        extract = list(
            what = shift_extract,
            args = c(list(input, ui = ui), shift_persist__extract_args(spec))
        ),
        morph = list(
            what = shift_morph,
            args = c(list(input, ui = ui), shift_persist__morph_args(spec))
        ),
        write_epw = list(
            what = shift_write,
            args = list(
                input,
                dir = state__chr1(spec$dir),
                separate = isTRUE(spec$separate),
                export_dir = state__chr1(spec$export_dir),
                overwrite = isTRUE(spec$overwrite),
                resume = TRUE,
                ui = ui
            )
        ),
        export_epw = list(
            what = shift_write,
            args = list(
                input,
                dir = as.character(spec$dir),
                separate = isTRUE(spec$separate),
                overwrite = isTRUE(spec$overwrite),
                resume = TRUE,
                ui = ui
            )
        ),
        cli::cli_abort("Unsupported standalone shift task: {.val {task}}.")
    )
    # Remove JSON nulls restored as NA scalar strings before public validation.
    call$args <- lapply(call$args, function(value) {
        if (is.character(value) && length(value) == 1L && is.na(value)) {
            NULL
        } else {
            value
        }
    })
    shift_run__with_run_override(run@ids$run_id, do.call(call$what, call$args))
}
# }}}

# Identify completed or running batch child job rows whose logged process PID
# belongs to the multi-child batch coordinator rather than a standalone worker.
# shift_job__is_batch_child_job {{{
shift_job__is_batch_child_job <- function(job_row) {
    if (
        !is.data.frame(job_row) ||
            !nrow(job_row) ||
            !"log_path" %in% names(job_row)
    ) {
        return(FALSE)
    }
    log_path <- state__nonempty_chr1(job_row$log_path[[1L]], default = NULL)
    !is.null(log_path) &&
        startsWith(basename(log_path), "batch-job-") &&
        file.exists(file.path(dirname(log_path), "batch-job.json"))
}
# }}}

#' @rdname shift_api
#' @export
# shift_resume {{{
shift_resume <- function(x, store = NULL, background = FALSE, ui = shift_ui()) {
    checkmate::assert_flag(background)
    if (!S7::S7_inherits(ui, ShiftUiOptions)) {
        cli::cli_abort("`ui` must be created by {.fn shift_ui}.")
    }
    if (is.character(x)) {
        x <- shift_get(x, store = store)
    }
    if (S7::S7_inherits(x, ShiftBatch)) {
        return(shift_batch_execution__resume(
            x,
            background = background,
            ui = ui
        ))
    }
    shift_job__resume_one(x, store, background, ui)
}
# }}}

# Resume one durable task with the same execution context as a fresh task.
# shift_job__resume_one {{{
shift_job__resume_one <- function(
    x,
    store = NULL,
    background = FALSE,
    ui = shift_ui(),
    execution = NULL
) {
    run <- shift_run_store__run_get(x, store = store)
    status <- shift_run_store__run_status(run)
    row <- run@meta$run
    task <- as.character(row$task[[1L]])
    if (status %in% "completed") {
        artifacts_ok <- if (identical(task, "future_epw")) {
            shift_run_store__with_store(
                run,
                function(run_store) {
                    shift_run__run_artifacts_complete(run_store, run@ids$run_id)
                },
                allow_error = TRUE,
                default = FALSE
            )
        } else {
            TRUE
        }
        if (isTRUE(artifacts_ok)) {
            repro_future__maybe_auto_write_lock(
                run,
                background = background,
                execution = execution
            )
            return(run)
        }
    }
    if (status %in% STATE_ACTIVE_STATUSES) {
        cli::cli_abort(
            "Shift run {.val {run@ids$run_id}} is already active with status {.val {status}}."
        )
    }
    if (identical(status, "waiting")) {
        cli::cli_abort(c(
            "Shift run {.val {run@ids$run_id}} is waiting for its next stage, not interrupted.",
            "i" = "Pass the run or latest stage object to the next {.fn shift_*} stage function (for example {.fn shift_extract}, {.fn shift_morph}, or {.fn shift_write})."
        ))
    }
    if (!identical(task, "future_epw")) {
        run_store <- shift_run_store__open(run)
        on.exit(try(run_store$close(), silent = TRUE), add = TRUE)
        step <- shift_run_store__latest_step(run_store, run@ids$run_id)
        if (!nrow(step)) {
            cli::cli_abort(
                "Shift run {.val {run@ids$run_id}} has no resumable step."
            )
        }
        if (!isTRUE(step$resumable[[1L]])) {
            reason <- state__chr1(step$nonresumable_reason[[1L]])
            cli::cli_abort(c(
                "Shift step {.val {step$step_id[[1L]]}} cannot be resumed across sessions.",
                "x" = if (is.na(reason)) {
                    "Its original input is session-local."
                } else {
                    reason
                }
            ))
        }
        if (
            is.na(step$input_stage_json[[1L]]) ||
                !nzchar(step$input_stage_json[[1L]])
        ) {
            cli::cli_abort(
                "Shift step {.val {step$step_id[[1L]]}} has no reconstructible input stage."
            )
        }
        shift_run_store__run_update(
            run_store,
            run@ids$run_id,
            status = "waiting",
            current_stage = step$task[[1L]],
            completed_at = as.POSIXct(NA, tz = "UTC"),
            last_error = NA_character_
        )
        shift_run_store__event_append(
            run_store,
            run@ids$run_id,
            "resume",
            "waiting",
            sprintf("Resume requested for %s.", step$task[[1L]]),
            details = list(step_id = step$step_id[[1L]]),
            step_id = step$step_id[[1L]]
        )
        refreshed <- shift_run_store__run_handle(run_store, run@ids$run_id)
        return(tryCatch(
            shift_job__resume_generic_task(
                refreshed,
                step,
                ui = ui,
                background = background
            ),
            error = function(e) {
                latest_run <- shift_run_store__run_handle(
                    run_store,
                    run@ids$run_id
                )
                if (
                    identical(
                        shift_run_store__run_status(latest_run),
                        "waiting"
                    )
                ) {
                    shift_run_store__run_finish(
                        run_store,
                        run@ids$run_id,
                        "failed",
                        current_stage = step$task[[1L]],
                        last_error = conditionMessage(e)
                    )
                }
                stop(e)
            }
        ))
    }
    plan <- shift_job__plan_from_run_row(row, run@store_path)
    if (!is.null(run@meta$shared_inputs)) {
        plan@meta$shared_inputs <- run@meta$shared_inputs
    }
    if (isTRUE(background)) {
        shift_job__validate_background_plan(plan)
    }
    run_store <- shift_run_store__open(run)
    on.exit(try(run_store$close(), silent = TRUE), add = TRUE)
    shift_run_store__event_append(
        run_store,
        run@ids$run_id,
        "resume",
        "running",
        "Workflow resume requested."
    )
    shift_run__start_plan(
        plan,
        run_store,
        run@ids$run_id,
        background,
        ui,
        execution,
        resume_existing = TRUE
    )
}
# }}}

# Isolate watch-loop wall-clock reads so cadence tests can advance a deterministic
# clock without depending on runner speed or instrumentation overhead.
# shift_job__watch_now {{{
shift_job__watch_now <- function() {
    Sys.time()
}
# }}}

# Isolate frame waiting for the same deterministic watch-loop tests while the
# production path continues to yield normally between dashboard updates.
# shift_job__watch_sleep {{{
shift_job__watch_sleep <- function(seconds) {
    Sys.sleep(seconds)
}
# }}}

# Wait briefly for a detached worker process to finish OS-level teardown after
# publishing its terminal status so DuckDB locks are released before returning.
# shift_job__wait_for_exit {{{
shift_job__wait_for_exit <- function(
    pid,
    timeout = 10,
    interval = 0.05,
    now_fn = shift_job__watch_now,
    sleep_fn = shift_job__watch_sleep
) {
    if (!length(pid)) {
        return(invisible(TRUE))
    }
    pid <- suppressWarnings(as.integer(pid[[1L]]))
    if (is.na(pid) || pid <= 0L || identical(pid, Sys.getpid())) {
        return(invisible(TRUE))
    }
    started <- now_fn()
    repeat {
        if (!isTRUE(state__pid_alive(pid))) {
            return(invisible(TRUE))
        }
        elapsed <- as.numeric(difftime(now_fn(), started, units = "secs"))
        if (elapsed >= timeout) {
            return(invisible(FALSE))
        }
        sleep_fn(interval)
    }
}
# }}}

# Identify completed or running batch child job rows whose logged process PID
# belongs to the multi-child batch coordinator rather than a standalone worker.
# shift_job__is_batch_child_job {{{
shift_job__is_batch_child_job <- function(job_row) {
    if (
        !is.data.frame(job_row) ||
            !nrow(job_row) ||
            !"log_path" %in% names(job_row)
    ) {
        return(FALSE)
    }
    log_path <- state__nonempty_chr1(job_row$log_path[[1L]], default = NULL)
    !is.null(log_path) &&
        startsWith(basename(log_path), "batch-job-") &&
        file.exists(file.path(dirname(log_path), "batch-job.json"))
}
# }}}

#' @rdname shift_api
#' @param follow Whether to continue watching until the run reaches a terminal
#'   status.
#' @param interval Polling interval in seconds.
#' @param events Number of recent events to display or return.
#' @param ui Runtime presentation options from [shift_ui()].
#' @export
# shift_watch {{{
shift_watch <- function(
    x,
    store = NULL,
    follow = TRUE,
    interval = 1,
    events = 10L,
    ui = shift_ui()
) {
    checkmate::assert_flag(follow)
    checkmate::assert_number(interval, lower = 0.1, finite = TRUE)
    checkmate::assert_count(events, positive = FALSE)
    if (!S7::S7_inherits(ui, ShiftUiOptions)) {
        cli::cli_abort("`ui` must be created by {.fn shift_ui}.")
    }
    if (is.character(x)) {
        x <- shift_get(x, store = store)
    }
    if (S7::S7_inherits(x, ShiftBatch)) {
        return(shift_batch_ui__watch(
            x,
            follow,
            interval,
            events,
            ui,
            refresh_fn = shift_batch__refresh
        ))
    }
    run <- shift_run_store__run_get(x, store = store)
    run_id <- run@ids$run_id
    store_path <- run@store_path
    terminal <- STATE_WATCH_TERMINAL_STATUSES
    interrupted <- FALSE
    last <- shift_tui__watch_loop(
        poll = function(polls) {
            if (polls == 1L && !isTRUE(follow)) {
                run
            } else {
                shift_run_store__run_get(run_id, store = store_path)
            }
        },
        is_done = function(snapshot, polls) {
            !isTRUE(follow) ||
                shift_run_store__run_status(snapshot) %in% terminal
        },
        render_view = function(snapshot, motion, frame) {
            shift_ui_view__ui_run_view(
                snapshot,
                width = term__width(),
                detail = ui@detail,
                motion = motion,
                frame = frame
            )
        },
        print_view = function(snapshot, final = FALSE) {
            term__print_view(
                shift_ui_view__ui_run_view(
                    snapshot,
                    width = term__width(),
                    detail = ui@detail,
                    motion = "none"
                ),
                include_tables = TRUE
            )
        },
        ui = ui,
        interval = interval,
        event_delta = function(snapshot, cursor, initial) {
            shift_ui_state__ui_event_delta(
                snapshot@meta$events,
                last_event_id = cursor,
                initial_limit = events,
                initial = initial
            )
        },
        on_interrupt = function(mode) {
            interrupted <<- TRUE
            if (!identical(mode, "none")) {
                cli::cli_alert_info(
                    "Stopped watching {.val {run_id}}; the workflow continues. Use {.fn shift_cancel} to cancel it."
                )
            }
        }
    )
    if (!isTRUE(follow)) {
        return(last)
    }
    if (!isTRUE(interrupted)) {
        jobs <- data.table::as.data.table(last@meta$jobs)
        if (nrow(jobs)) {
            latest <- jobs[which.max(jobs[["attempt"]])]
            if (
                nrow(latest) &&
                    identical(as.character(latest$mode[[1L]]), "process") &&
                    !shift_job__is_batch_child_job(latest)
            ) {
                shift_job__wait_for_exit(latest$pid[[1L]])
            }
        }
    }
    shift_run_store__run_get(run_id, store = store_path)
}
# }}}

# Identify completed or running batch child job rows whose logged process PID
# belongs to the multi-child batch coordinator rather than a standalone worker.
# shift_job__is_batch_child_job {{{
shift_job__is_batch_child_job <- function(job_row) {
    if (
        !is.data.frame(job_row) ||
            !nrow(job_row) ||
            !"log_path" %in% names(job_row)
    ) {
        return(FALSE)
    }
    log_path <- state__nonempty_chr1(job_row$log_path[[1L]], default = NULL)
    !is.null(log_path) &&
        startsWith(basename(log_path), "batch-job-") &&
        file.exists(file.path(dirname(log_path), "batch-job.json"))
}
# }}}

#' @rdname shift_api
#' @param force If `FALSE`, request cancellation at the next safe workflow
#'   boundary. If `TRUE`, persist the request and then terminate the recorded
#'   background worker process immediately. For coordinated batches, send an
#'   interrupt to the owner so it can close its source workers; cooperative
#'   cancellation remains requested if the platform cannot deliver the interrupt.
#' @export
# shift_cancel {{{
shift_cancel <- function(x, store = NULL, force = FALSE) {
    checkmate::assert_flag(force)
    if (is.character(x)) {
        x <- shift_get(x, store = store)
    }
    if (S7::S7_inherits(x, ShiftBatch)) {
        return(shift_batch__cancel(x, force = force))
    }
    run <- shift_run_store__run_get(x, store = store)
    status <- shift_run_store__run_status(run)
    if (status %in% STATE_TERMINAL_STATUSES) {
        return(run)
    }
    if (status %in% c("running", "stopping")) {
        cancelled_download <- shift_run_store__with_store(
            run,
            function(download_store) {
                download_context <- shift_run_store__background_download_context(
                    download_store,
                    run@ids$run_id
                )
                if (is.null(download_context)) {
                    return(NULL)
                }
                downloader_job_id <- if (nrow(download_context$jobs)) {
                    as.character(download_context$jobs$job_id[[
                        nrow(download_context$jobs)
                    ]])
                } else {
                    NA_character_
                }
                # Stop the owning Downloader job first, then mark any queued or
                # active tasks so its session reaches a deterministic terminal
                # state that the shared run reconciler can observe.
                if (!is.na(downloader_job_id) && nzchar(downloader_job_id)) {
                    download_context$downloader$stop_job(
                        downloader_job_id,
                        force = force
                    )
                }
                download_context$downloader$cancel(
                    session_id = download_context$session_id
                )
                shift_run_store__publish_result(
                    download_store,
                    run@ids$run_id,
                    run = list(
                        status = "stopping",
                        last_error = "Cancelled by user."
                    ),
                    event = list(
                        stage = "download",
                        status = "stopping",
                        message = "Background download cancellation requested.",
                        details = list(
                            step_id = download_context$step$step_id[[1L]],
                            session_id = download_context$session_id,
                            downloader_job_id = downloader_job_id,
                            force = force
                        ),
                        step_id = download_context$step$step_id[[1L]]
                    )
                )
                shift_run_store__reconcile_background_download(
                    download_store,
                    run@ids$run_id
                )
                shift_run_store__run_handle(download_store, run@ids$run_id)
            }
        )
        if (!is.null(cancelled_download)) {
            return(cancelled_download)
        }
    }
    if (identical(status, "waiting")) {
        # No process is active between object-carried stages. Cancelling here
        # closes the resumable run immediately instead of creating a stopping
        # state that no worker could ever acknowledge.
        run_store <- shift_run_store__open(run)
        on.exit(try(run_store$close(), silent = TRUE), add = TRUE)
        shift_run_store__publish_result(
            run_store,
            run@ids$run_id,
            run = list(
                status = "cancelled",
                current_stage = run@meta$run$current_stage[[1L]],
                last_error = "Cancelled by user while waiting for the next stage."
            ),
            event = list(
                stage = run@meta$run$current_stage[[1L]],
                status = "cancelled",
                message = "Waiting shift run cancelled by user."
            )
        )
        return(shift_run_store__run_handle(run_store, run@ids$run_id))
    }
    job <- data.table::as.data.table(run@meta$jobs)
    if (nrow(job)) {
        job <- job[which.max(job[["attempt"]])]
    }
    if (!nrow(job)) {
        cli::cli_abort(
            "Shift run {.val {run@ids$run_id}} has no execution job to cancel."
        )
    }
    now <- state__now_utc()
    pid <- suppressWarnings(as.integer(job$pid[[1L]]))
    shift_run_store__cancel_request_write(
        run@store_path,
        run@ids$run_id,
        job$job_id[[1L]],
        force = force
    )

    # A detached worker owns DuckDB's write lock for the duration of an active
    # stage. If the manifest cannot be opened, the sidecar marker is the
    # cooperative signal and the live handle is updated in memory immediately.
    run_store <- tryCatch(
        EsgStore$new(run@store_path, create = FALSE),
        error = function(e) e
    )
    if (inherits(run_store, "error")) {
        if (!shift_run_store__manifest_locked(run_store)) {
            stop(run_store)
        }
        live_status <- if (isTRUE(force)) "cancelled" else "stopping"
        marked <- shift_run_store__live_cancel_mark(
            run@store_path,
            run@ids$run_id,
            job$job_id[[1L]],
            live_status
        )
        if (!is.null(marked)) {
            run <- marked
        }
        if (isTRUE(force) && !is.na(pid)) {
            state__pid_kill(pid)
            # Wait briefly for DuckDB to release its process lock, then let the
            # normal stale reconciliation record a cancelled terminal state.
            for (i in seq_len(40L)) {
                if (!state__pid_alive(pid)) {
                    break
                }
                Sys.sleep(0.05)
            }
            refreshed <- tryCatch(
                shift_run_store__run_get(run@ids$run_id, run@store_path),
                error = function(e) NULL
            )
            if (!is.null(refreshed)) {
                return(refreshed)
            }
        }
        return(run)
    }
    on.exit(try(run_store$close(), silent = TRUE), add = TRUE)
    job <- shift_run_store__latest_job(run_store, run@ids$run_id)
    immediate <- identical(job$status[[1L]], "queued") && is.na(pid)
    job_status <- if (isTRUE(immediate) || isTRUE(force)) {
        "cancelled"
    } else {
        "stopping"
    }
    shift_run_store__publish_result(
        run_store,
        run@ids$run_id,
        run = list(status = job_status, last_error = "Cancelled by user."),
        event = list(
            stage = run@meta$run$current_stage[[1L]],
            status = job_status,
            message = "Cancellation requested by user.",
            details = list(job_id = job$job_id[[1L]], force = force, pid = pid)
        ),
        job = list(
            job_id = job$job_id[[1L]],
            status = job_status,
            cancel_requested_at = now,
            exit_code = if (identical(job_status, "cancelled")) {
                130L
            } else {
                job$exit_code
            },
            last_error = "Cancelled by user."
        )
    )
    if (isTRUE(force) && !is.na(pid)) {
        state__pid_kill(pid)
    }
    shift_run_store__run_handle(run_store, run@ids$run_id)
}
# }}}

# Background workers require a JSON-safe public transform and plan; validate
# both by reconstructing the exact persisted specification before registration.
# shift_job__validate_background_plan {{{
shift_job__validate_background_plan <- function(plan) {
    spec <- shift_persist__plan_spec(plan)
    tryCatch(
        shift_persist__plan_from_spec(spec, store = plan@store_path),
        error = function(e) {
            cli::cli_abort(
                c(
                    "The shift plan cannot be reconstructed for background execution.",
                    "x" = conditionMessage(e),
                    "i" = "Run with {.code background = FALSE} for session-local inputs."
                ),
                parent = e
            )
        }
    )
    invisible(TRUE)
}
# }}}

# Build the detached Rscript command without serializing live R objects into
# the child process; the durable run and job IDs are its only inputs.
# shift_job__launch_job {{{
shift_job__launch_job <- function(store_path, run_id, job_id, log_path) {
    status <- tryCatch(
        shift_execution__launch(
            "shift_job__job_main",
            list(
                store_path = store_path,
                run_id = run_id,
                job_id = job_id
            ),
            log_path
        ),
        error = function(e) e
    )
    if (inherits(status, "error")) {
        failed_store <- EsgStore$new(store_path, create = FALSE)
        on.exit(try(failed_store$close(), silent = TRUE), add = TRUE)
        shift_run_store__job_update(
            failed_store,
            job_id,
            status = "failed",
            completed_at = state__now_utc(),
            exit_code = 1L,
            last_error = conditionMessage(status)
        )
        shift_run_store__run_finish(
            failed_store,
            run_id,
            status = "failed",
            last_error = conditionMessage(status)
        )
        cli::cli_abort(
            "Failed to launch background shift job: {conditionMessage(status)}"
        )
    }
    invisible(status)
}
# }}}

# Execute one detached workflow attempt from persisted intent. The worker uses
# log mode because its stdout/stderr are redirected to the job log.
# shift_job__job_main {{{
shift_job__job_main <- function(store_path, run_id, job_id) {
    store <- shift_run_store__open_with_retry(store_path)
    on.exit(try(store$close(), silent = TRUE), add = TRUE)
    jobs <- shift_run_store__job_read(store, job_id)
    job <- jobs[
        jobs[["job_id"]] == job_id &
            jobs[["run_id"]] == run_id
    ]
    if (!nrow(job)) {
        cli::cli_abort("Background shift job {.val {job_id}} was not found.")
    }
    ui_spec <- shift_run_store__decode_json(job$ui_json, strict = TRUE)
    ui <- shift_ui(
        # Detached workers use stable logs for every visible mode, while an
        # explicit none setting remains completely quiet.
        progress = if (identical(as.character(ui_spec$progress), "none")) {
            "none"
        } else {
            "log"
        },
        detail = as.character(ui_spec$detail),
        motion = as.character(ui_spec$motion),
        refresh = as.numeric(ui_spec$refresh),
        heartbeat = as.numeric(ui_spec$heartbeat)
    )
    shift_run_store__run_update(
        store,
        run_id,
        status = "running",
        completed_at = as.POSIXct(NA, tz = "UTC"),
        last_error = NA_character_
    )

    row <- shift_run_store__read_run(store, run_id)
    if (!nrow(row)) {
        cli::cli_abort("Background shift run {.val {run_id}} was not found.")
    }
    plan <- shift_job__plan_from_run_row(row, store_path)
    context <- shift_execution__context(store_path, job, store)
    reporter <- shift_reporter__reporter(
        ui,
        store = store,
        run_id = run_id,
        job_id = job_id,
        background = TRUE,
        execution = context
    )
    on.exit(reporter$close(), add = TRUE)
    reporter$run_started(plan, run_id, background = TRUE)
    shift_execution__run(
        context,
        shift_run__plan_run(
            plan,
            run_id = run_id,
            job_id = job_id,
            reporter = reporter,
            resume_existing = job$attempt[[1L]] > 1L
        )
    )
    invisible(TRUE)
}
# }}}

# vim: fdm=marker :
