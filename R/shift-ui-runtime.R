#' @include shift-stage.R shift-ui-state.R terminal-primitives.R shift-ui-views.R
NULL

# Interactive terminal runtime for Shift workflows:
# 1. Presentation mode/motion resolution backed by an injectable term__adapter().
# 2. Live ANSI framebuffer (`ShiftFrameRenderer`) and backend selection.
# 3. Shared live watch loop (`shift_tui__watch_loop`).
# 4. Batch reporting, watching, and model-discovery live session hooks.

# Session capability & mode resolution {{{

# Resolve effective presentation mode ("dynamic", "log", or "none") from
# ShiftUiOptions and an injectable terminal capability adapter.
# shift_ui_render__mode {{{
shift_ui_render__mode <- function(ui, terminal = NULL) {
    if (!S7::S7_inherits(ui, ShiftUiOptions)) {
        cli::cli_abort("`ui` must be created by {.fn shift_ui}.")
    }
    if (!identical(ui@progress, "auto")) {
        return(ui@progress)
    }
    env_get <- if (!is.null(terminal) && is.function(terminal$env_get)) {
        terminal$env_get
    } else {
        function(name, unset = "") Sys.getenv(name, unset = unset)
    }
    ci <- tolower(trimws(env_get("CI", "")))
    if (
        (nzchar(ci) && !ci %in% c("0", "false", "no")) ||
            identical(tolower(env_get("TERM", "")), "dumb")
    ) {
        return("log")
    }
    dyn <- if (!is.null(terminal) && is.function(terminal$is_dynamic_tty)) {
        isTRUE(terminal$is_dynamic_tty())
    } else {
        isTRUE(cli::is_dynamic_tty())
    }
    if (dyn) "dynamic" else "log"
}
# }}}

# Resolve effective animation policy ("full", "reduced", or "none") for a mode.
# shift_ui_render__motion {{{
shift_ui_render__motion <- function(
    ui,
    mode = shift_ui_render__mode(ui, terminal = terminal),
    terminal = NULL
) {
    if (!S7::S7_inherits(ui, ShiftUiOptions)) {
        cli::cli_abort("`ui` must be created by {.fn shift_ui}.")
    }
    if (!identical(mode, "dynamic")) {
        return("none")
    }
    if (identical(ui@motion, "auto")) "full" else ui@motion
}
# }}}

# Open a presentation session, falling back from dynamic to log mode if no live
# terminal renderer is available.
# shift_ui_render__open_session {{{
shift_ui_render__open_session <- function(ui, terminal = NULL) {
    mode <- shift_ui_render__mode(ui, terminal = terminal)
    motion <- shift_ui_render__motion(ui, mode)
    renderer <- tryCatch(
        if (is.null(terminal)) {
            shift_tui__ui_renderer(mode)
        } else {
            shift_tui__ui_renderer(mode, terminal = terminal)
        },
        error = function(e) NULL
    )
    if (identical(mode, "dynamic") && is.null(renderer)) {
        mode <- "log"
        motion <- "none"
    }
    list(mode = mode, motion = motion, renderer = renderer)
}
# }}}

# }}}

# Live ANSI Framebuffer & Renderer Factory {{{

SHIFT_TUI_ERASE_LINE <- "\033[K"

# Build an ANSI cursor-up escape sequence for moving back over painted lines.
# shift_tui__tui_cursor_up {{{
shift_tui__tui_cursor_up <- function(lines) {
    n <- as.integer(lines)
    if (!length(n) || is.na(n) || n <= 0L) "" else sprintf("\033[%dA", n)
}
# }}}

# Flatten embedded newlines out of frame lines before painting.
# shift_tui__tui_normalize_lines {{{
shift_tui__tui_normalize_lines <- function(lines) {
    gsub(
        "[\r\n]+",
        " ",
        as.character(shift_stage__coalesce(lines, character()))
    )
}
# }}}

# ShiftFrameRenderer owns the live terminal region for one workflow behind a
# narrow injectable term__adapter() capability and writer boundary.
# ShiftFrameRenderer {{{
ShiftFrameRenderer <- R6::R6Class(
    "ShiftFrameRenderer",
    lock_class = TRUE,
    public = list(
        initialize = function(
            output = cli::cli_output_connection(),
            backend = c("frame", "compact"),
            writer = NULL,
            terminal = NULL
        ) {
            backend <- match.arg(backend)
            if (is.null(terminal)) {
                if (!inherits(output, "connection")) {
                    cli::cli_abort("`output` must be an R connection.")
                }
                if (!is.null(writer) && !is.function(writer)) {
                    cli::cli_abort("`writer` must be a function or `NULL`.")
                }
                terminal <- term__adapter(output = output, write = writer)
            } else {
                if (!is.list(terminal)) {
                    cli::cli_abort(
                        "`terminal` must be created by {.fn term__adapter}."
                    )
                }
                if (!is.null(writer)) {
                    if (!is.function(writer)) {
                        cli::cli_abort("`writer` must be a function or `NULL`.")
                    }
                    terminal$write <- writer
                }
            }
            private$terminal <- terminal
            private$backend_value <- backend
        },

        draw = function(lines, compact = NULL) {
            lines <- shift_tui__tui_normalize_lines(lines)
            if (!length(lines)) {
                return(invisible(FALSE))
            }
            compact <- shift_tui__tui_normalize_lines(
                shift_stage__coalesce(compact, lines[[1L]])
            )[[1L]]
            private$last_frame <- lines
            private$last_compact <- compact
            private$frame_compacted <- identical(
                private$backend_value,
                "frame"
            ) &&
                length(lines) > term__height(terminal = private$terminal)
            if (private$frame_compacted) {
                lines <- compact
            }
            if (isTRUE(private$suspended)) {
                return(invisible(TRUE))
            }
            if (identical(private$backend_value, "compact")) {
                return(invisible(private$draw_compact(compact)))
            }
            invisible(private$draw_frame(lines))
        },

        clear = function() {
            if (identical(private$backend_value, "compact")) {
                private$close_compact("done")
            } else {
                private$clear_frame()
            }
            invisible(NULL)
        },

        suspend = function(code) {
            if (!is.function(code)) {
                cli::cli_abort("`code` must be a function.")
            }
            if (
                isTRUE(private$suspended) ||
                    !identical(private$backend_value, "frame") ||
                    !isTRUE(private$active_value)
            ) {
                return(code())
            }
            private$clear_frame()
            private$suspended <- TRUE
            on.exit(
                {
                    private$suspended <- FALSE
                    if (!isTRUE(private$closed) && length(private$last_frame)) {
                        self$draw(private$last_frame, private$last_compact)
                    }
                },
                add = TRUE
            )
            code()
        },

        commit = function(result = c("done", "failed", "cancelled")) {
            private$teardown(match.arg(result), preserve = TRUE)
        },
        close = function(result = c("done", "failed", "cancelled")) {
            private$teardown(match.arg(result), preserve = FALSE)
        },
        backend = function() private$backend_value,
        active = function() isTRUE(private$active_value)
    ),
    private = list(
        terminal = NULL,
        backend_value = NULL,
        painted_lines = 0L,
        last_frame = character(),
        frame_compacted = FALSE,
        last_compact = NULL,
        compact_id = NULL,
        cursor_hidden = FALSE,
        suspended = FALSE,
        active_value = FALSE,
        closed = FALSE,

        write = function(text) {
            tryCatch(
                {
                    if (private$terminal$num_colors() > 1L) {
                        text <- paste0("\033[0m", text, "\033[0m")
                    }
                    private$terminal$write(text)
                    TRUE
                },
                error = function(e) FALSE
            )
        },

        draw_frame = function(lines) {
            if (isTRUE(private$closed)) {
                return(FALSE)
            }
            if (!isTRUE(private$cursor_hidden)) {
                try(private$terminal$hide_cursor(), silent = TRUE)
                private$cursor_hidden <- TRUE
            }
            prev <- min(
                private$painted_lines,
                term__height(terminal = private$terminal)
            )
            cur <- length(lines)
            body <- paste(
                paste0("\r", lines, SHIFT_TUI_ERASE_LINE),
                collapse = "\n"
            )
            tail <- if (prev > cur) {
                ex <- prev - cur
                paste0(
                    strrep(paste0("\n\r", SHIFT_TUI_ERASE_LINE), ex),
                    shift_tui__tui_cursor_up(ex),
                    "\r"
                )
            } else {
                ""
            }
            out <- paste0(
                if (prev > 1L) shift_tui__tui_cursor_up(prev - 1L) else "",
                body,
                "\r",
                tail
            )
            if (!isTRUE(private$write(out))) {
                return(FALSE)
            }
            private$painted_lines <- cur
            private$active_value <- TRUE
            TRUE
        },

        clear_frame = function() {
            n <- min(
                private$painted_lines,
                term__height(terminal = private$terminal)
            )
            if (n <= 0L) {
                private$active_value <- FALSE
                return(invisible(NULL))
            }
            up <- if (n > 1L) shift_tui__tui_cursor_up(n - 1L) else ""
            erased <- paste(
                rep(paste0("\r", SHIFT_TUI_ERASE_LINE), n),
                collapse = "\n"
            )
            private$write(paste0(up, erased, up))
            private$painted_lines <- 0L
            private$active_value <- FALSE
            invisible(NULL)
        },

        draw_compact = function(line) {
            if (isTRUE(private$closed)) {
                return(FALSE)
            }
            if (!length(private$compact_id)) {
                private$compact_id <- tryCatch(
                    private$terminal$progress_open(line),
                    error = function(e) NULL
                )
            }
            if (!length(private$compact_id)) {
                return(FALSE)
            }
            ok <- tryCatch(
                isTRUE(private$terminal$progress_update(
                    private$compact_id,
                    line
                )),
                error = function(e) FALSE
            )
            private$active_value <- isTRUE(ok)
            ok
        },

        teardown = function(result, preserve = FALSE) {
            if (isTRUE(private$closed)) {
                return(invisible(NULL))
            }
            if (identical(private$backend_value, "compact")) {
                private$close_compact(
                    if (identical(result, "done")) "done" else "failed"
                )
            } else {
                if (isTRUE(preserve)) {
                    if (isTRUE(private$frame_compacted)) {
                        private$clear_frame()
                        private$write(paste0(
                            paste(private$last_frame, collapse = "\n"),
                            "\n"
                        ))
                    } else if (isTRUE(private$active_value)) {
                        private$write("\n")
                    }
                } else {
                    private$clear_frame()
                }
                if (isTRUE(private$cursor_hidden)) {
                    try(private$terminal$show_cursor(), silent = TRUE)
                    private$cursor_hidden <- FALSE
                }
            }
            private$closed <- TRUE
            private$active_value <- FALSE
            private$painted_lines <- 0L
            private$last_frame <- character()
            private$last_compact <- NULL
            invisible(NULL)
        },

        close_compact = function(result = "done") {
            if (length(private$compact_id)) {
                try(
                    private$terminal$progress_close(
                        private$compact_id,
                        result
                    ),
                    silent = TRUE
                )
            }
            private$compact_id <- NULL
            private$active_value <- FALSE
            invisible(NULL)
        }
    )
)
# }}}

# Select renderer backend ("frame", "compact", or "log") from terminal
# capabilities.
# shift_tui__ui_renderer_backend {{{
shift_tui__ui_renderer_backend <- function(
    output = cli::cli_output_connection(),
    terminal = NULL
) {
    term <- state__coalesce(terminal, term__adapter(output = output))
    ansi <- tryCatch(
        isTRUE(term$is_tty()) && isTRUE(term$is_ansi_tty()),
        error = function(e) FALSE
    )
    if (ansi) {
        return("frame")
    }
    dyn <- tryCatch(isTRUE(term$is_dynamic_tty()), error = function(e) FALSE)
    if (dyn) "compact" else "log"
}
# }}}

# Instantiate a live ShiftFrameRenderer when mode is dynamic and backend
# supports redraws.
# shift_tui__ui_renderer {{{
shift_tui__ui_renderer <- function(
    mode = c("dynamic", "log", "none"),
    output = cli::cli_output_connection(),
    backend = NULL,
    writer = NULL,
    terminal = NULL
) {
    if (!identical(match.arg(mode), "dynamic")) {
        return(NULL)
    }
    backend <- shift_stage__coalesce(
        backend,
        shift_tui__ui_renderer_backend(output = output, terminal = terminal)
    )
    if (identical(backend, "log")) {
        return(NULL)
    }
    ShiftFrameRenderer$new(
        output = output,
        backend = backend,
        writer = writer,
        terminal = terminal
    )
}
# }}}

# }}}

# Shared Live Watch Loop {{{

# Poll a workflow snapshot until completion or interrupt, managing dynamic
# redraws, graceful log fallback, incremental event deltas, and final receipts.
# shift_tui__watch_loop {{{
shift_tui__watch_loop <- function(
    poll,
    is_done,
    render_view,
    print_view,
    ui = shift_ui(),
    interval = 1,
    event_delta = NULL,
    initial_cursor = NA_character_,
    gap_message = paste(
        "Some older workflow events are no longer available",
        "in the live buffer; continuing from its oldest event."
    ),
    on_interrupt = NULL,
    on_poll = NULL,
    max_polls = Inf,
    animate = TRUE,
    now_fn = shift_job__watch_now,
    sleep_fn = shift_job__watch_sleep,
    terminal = NULL
) {
    session <- shift_ui_render__open_session(ui, terminal = terminal)
    mode <- session$mode
    motion <- session$motion
    renderer <- session$renderer
    close_renderer <- function(result = "done") {
        if (!is.null(renderer)) {
            renderer$close(result = result)
            renderer <<- NULL
        }
    }
    on.exit(close_renderer(), add = TRUE)
    sleep_for <- function() {
        if (isTRUE(animate) && identical(mode, "dynamic")) {
            if (identical(motion, "full")) {
                return(ui@refresh)
            }
            if (identical(motion, "reduced")) return(max(1, ui@refresh))
        }
        interval
    }
    frame <- 0L
    polls <- 0L
    first <- TRUE
    last_poll <- as.POSIXct(NA)
    cursor <- initial_cursor
    cursor_init <- FALSE
    snapshot <- NULL
    tryCatch(
        repeat {
            now <- now_fn()
            due <- first ||
                is.na(last_poll) ||
                as.numeric(difftime(now, last_poll, units = "secs")) >= interval
            if (due) {
                polls <- polls + 1L
                snapshot <- poll(polls)
                last_poll <- now
            }
            done <- isTRUE(is_done(snapshot, polls))
            if (due && is.function(on_poll)) {
                on_poll(snapshot, first = first, done = done)
            }
            if (identical(mode, "log") && due && is.function(event_delta)) {
                delta <- event_delta(snapshot, cursor, initial = !cursor_init)
                if (cursor_init) {
                    if (isTRUE(delta$gap) && !is.null(gap_message)) {
                        cli::cli_alert_info(gap_message)
                    }
                    for (i in seq_len(nrow(delta$rows))) {
                        ev_line <- shift_ui_view__ui_persisted_event_line(
                            delta$rows[i],
                            detail = ui@detail
                        )
                        cli::cli_text("{ev_line}")
                    }
                }
                cursor <- delta$cursor
                cursor_init <- TRUE
            }
            if (done) {
                close_renderer("done")
                if (!identical(mode, "none")) {
                    print_view(snapshot, final = TRUE)
                }
                break
            }
            frame <- frame + 1L
            if (identical(mode, "dynamic")) {
                view <- render_view(snapshot, motion = motion, frame = frame)
                if (
                    !isTRUE(renderer$draw(view$lines, compact = view$compact))
                ) {
                    close_renderer("failed")
                    mode <- "log"
                    motion <- "none"
                    print_view(snapshot, final = FALSE)
                    if (is.function(event_delta)) {
                        cursor <- event_delta(
                            snapshot,
                            cursor,
                            initial = TRUE
                        )$cursor
                        cursor_init <- TRUE
                    }
                }
            } else if (identical(mode, "log") && due && first) {
                print_view(snapshot, final = FALSE)
            }
            first <- FALSE
            if (!is.infinite(max_polls) && polls >= max_polls) {
                if (identical(mode, "dynamic")) {
                    close_renderer("done")
                    print_view(snapshot, final = TRUE)
                }
                break
            }
            sleep_fn(sleep_for())
        },
        interrupt = function(e) {
            close_renderer("cancelled")
            if (is.function(on_interrupt)) on_interrupt(mode)
        }
    )
    invisible(snapshot)
}
# }}}

# }}}

# Batch Live Reporting, Watching & Model Discovery Hooks {{{

# Run multi-method CMIP6 model discovery under a single live ShiftReporter.
# shift_batch_ui__discover_models {{{
shift_batch_ui__discover_models <- function(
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

# Push discovery progress updates onto the active discovery reporter if any.
# shift_batch_ui__discovery_update {{{
shift_batch_ui__discovery_update <- function(context, reset = FALSE) {
    rep <- shift_run__current_reporter()
    if (!is.null(rep) && identical(rep$ui()@batch_context$kind, "discovery")) {
        rep$discovery_updated(context, reset = reset)
    }
    invisible(NULL)
}
# }}}

# Emit a discovery milestone notice onto the active discovery reporter if any.
# shift_batch_ui__discovery_notice {{{
shift_batch_ui__discovery_notice <- function(message, outcome = "completed") {
    rep <- shift_run__current_reporter()
    if (!is.null(rep) && identical(rep$ui()@batch_context$kind, "discovery")) {
        rep$notice(message, outcome = outcome)
    }
    invisible(NULL)
}
# }}}

# Print the final batch summary receipt when enabled in ShiftUiOptions.
# shift_batch_ui__report {{{
shift_batch_ui__report <- function(x, ui, terminal = NULL) {
    if (
        isTRUE(ui@batch_receipt) &&
            !identical(shift_ui_render__mode(ui, terminal = terminal), "none")
    ) {
        term__print_view(shift_batch_ui__view(
            shift_batch_ui__snapshot(x, refresh = FALSE),
            detail = ui@detail
        ))
    }
    invisible(x)
}
# }}}

# Watch a running batch workflow through shift_tui__watch_loop().
# shift_batch_ui__watch {{{
shift_batch_ui__watch <- function(
    x,
    follow,
    interval,
    events,
    ui,
    terminal = NULL,
    now_fn = shift_job__watch_now,
    sleep_fn = shift_job__watch_sleep
) {
    shift_tui__watch_loop(
        poll = function(polls) {
            x <<- shift_batch__refresh(x)
            shift_batch_ui__snapshot(x, event_count = events, refresh = FALSE)
        },
        is_done = function(snap, polls) {
            !follow ||
                (snap$batch$active == 0L &&
                    !snap$batch$status %in% STATE_ACTIVE_STATUSES)
        },
        render_view = function(snap, motion, frame) {
            shift_batch_ui__view(
                snap,
                detail = ui@detail,
                motion = motion,
                frame = frame,
                height = term__height(terminal = terminal)
            )
        },
        print_view = function(snap, final = FALSE) {
            term__print_view(
                shift_batch_ui__view(snap, detail = ui@detail),
                include_tables = TRUE
            )
        },
        ui = ui,
        interval = interval,
        event_delta = function(snap, cursor, initial) {
            shift_batch_ui__event_delta(
                shift_stage__coalesce(
                    attr(snap, "shift_ui_events"),
                    snap$events
                ),
                cursor = cursor,
                initial_limit = events,
                initial = initial
            )
        },
        initial_cursor = list(),
        gap_message = "Older batch events are no longer available.",
        on_interrupt = function(mode) {
            if (!identical(mode, "none")) {
                cli::cli_alert_info(
                    "Stopped watching; batch children continue. Use shift_cancel() to cancel them."
                )
            }
        },
        now_fn = now_fn,
        sleep_fn = sleep_fn,
        terminal = terminal
    )
    x
}
# }}}

# }}}

# vim: fdm=marker :
