#' @include shift-stage.R shift-ui-state.R terminal-primitives.R
NULL

# Pure state-to-lines dashboard and table view builders for Shift single-run,
# discovery, and batch workflows. Depends strictly downward on
# R/terminal-primitives.R and R/shift-ui-state.R with no framebuffer or watch
# loop side effects, so both R/shift-ui-render.R and R/cli-render.R consume
# these views without depending on each other.

# Shared Shift view helpers {{{

# Compose a styled panel header with title, status badge, elapsed time, and
# optional short run identifier.
# shift_ui_render__panel_header {{{
shift_ui_render__panel_header <- function(
    title,
    status,
    stage = NULL,
    elapsed = NULL,
    run_id = NULL,
    detail = NULL,
    sep = "  "
) {
    run_label <- if (!is.null(run_id)) {
        shift_ui_view__ui_run_short(run_id)
    } else {
        ""
    }
    parts <- list(
        cli::style_bold(title),
        term__status_badge(status, stage),
        if (!is.null(elapsed)) {
            cli::style_dim(shift_ui_view__format_elapsed(elapsed))
        },
        if (nzchar(run_label) && !identical(detail, "normal")) {
            cli::style_dim(paste("run", run_label))
        }
    )
    paste(unlist(parts, use.names = FALSE), collapse = sep)
}
# }}}

# Build bracketed event context tags from stage, node, and catalog role details.
# shift_ui_render__event_context {{{
shift_ui_render__event_context <- function(
    stage,
    details = list(),
    detail = "normal",
    prefix = character(),
    include_phase = FALSE
) {
    ctx <- c(prefix, shift_ui_view__ui_stage_label(stage))
    node <- shift_ui_state__chr1(details$node)
    if (!is.null(node)) {
        ctx <- c(
            ctx,
            if (identical(detail, "debug")) {
                node
            } else {
                shift_ui_view__node_label(node)
            }
        )
    }
    role <- shift_ui_state__chr1(details$catalog_role)
    if (
        is.null(role) &&
            isTRUE(include_phase) &&
            !isTRUE(details$phase %in% c("stage", "unit", "notice"))
    ) {
        role <- shift_ui_state__chr1(details$phase)
    }
    c(ctx, role)
}
# }}}

# Detect whether current unit details correspond to reanalysis calibration.
# shift_ui_render__is_calibration {{{
shift_ui_render__is_calibration <- function(details) {
    isTRUE(
        details$unit_type %in% c("reanalysis_variable", "reanalysis_request")
    )
}
# }}}

# Map a workflow status onto the canonical status marker token for live glyphs.
# shift_ui_render__status_marker {{{
shift_ui_render__status_marker <- function(status, include_queued = FALSE) {
    st <- state__nonempty_chr1(status, default = "running")
    if (identical(st, "waiting")) {
        return("completed")
    }
    if (identical(st, "queued")) {
        return(if (isTRUE(include_queued)) "queued" else "running")
    }
    if (st %in% STATE_STATUS_PRECEDENCE) {
        return(st)
    }
    "running"
}
# }}}

# Format active node and catalog role context prefixes for live status lines.
# shift_ui_render__current_context {{{
shift_ui_render__current_context <- function(details, suffix_catalog = TRUE) {
    node <- shift_ui_state__chr1(details$node)
    role <- shift_ui_state__chr1(details$catalog_role)
    c(
        if (!is.null(node)) shift_ui_view__node_label(node),
        if (!is.null(role)) {
            if (isTRUE(suffix_catalog) && role %in% c("future", "reference")) {
                paste(role, "catalog")
            } else {
                role
            }
        }
    )
}
# }}}

# }}}

# Single-Run Dashboard Views & Tables {{{

# Format wrapped plan context items under an aligned Plan label.
# shift_ui_view__ui_plan_lines {{{
shift_ui_view__ui_plan_lines <- function(
    plan_context,
    width = term__width()
) {
    width <- term__width(width)
    items <- shift_stage__coalesce(plan_context$items, character())
    if (!length(items)) {
        line <- as.character(shift_stage__coalesce(
            plan_context$line,
            "Workflow context unavailable"
        ))[[1L]]
        items <- strsplit(line, " \u00b7 ", fixed = TRUE)[[1L]]
    }
    if (width <= 9L) {
        return(c(
            term__fit(term__labeled_line("Plan", ""), width),
            unlist(
                lapply(items, term__wrap_lines, width = width),
                use.names = FALSE
            )
        ))
    }
    vals <- term__pack_items(items, width - 9L)
    vapply(
        seq_along(vals),
        function(i) {
            term__labeled_line(
                if (i == 1L) "Plan" else "",
                vals[[i]]
            )
        },
        character(1L)
    )
}
# }}}

# Render the startup plan summary lines for a ShiftPlan before execution begins.
# shift_ui_view__ui_plan_summary {{{
shift_ui_view__ui_plan_summary <- function(
    plan,
    run_id,
    background = FALSE,
    width = term__width(),
    detail = "normal"
) {
    f <- shift_ui_state__plan_fields(plan)
    model <- shift_stage__coalesce(
        shift_print__display_values(f$request$source),
        "<model>"
    )
    scens <- shift_stage__coalesce(
        shift_print__display_values(f$request$experiment),
        "<scenario>"
    )
    status <- if (isTRUE(background)) "QUEUED" else "STARTING"
    n_exp <- nrow(f$expected_cases)
    t_line <- if (identical(f$transform@output_type, "multi_year")) {
        sprintf(
            "%s \u00b7 %d case(s); one EPW per weather year",
            f$transform@label,
            n_exp
        )
    } else {
        sprintf(
            "%s \u00b7 %s \u00b7 %d expected output(s)",
            f$transform@label,
            shift_ui_view__ui_reference(f$meta$reference),
            n_exp
        )
    }
    lines <- c(
        term__fit(
            sprintf("Future EPW \u00b7 %s \u00b7 %s", run_id, status),
            width
        ),
        term__fit(
            sprintf(
                "%s \u00b7 %s \u00b7 %s",
                model,
                scens,
                shift_ui_view__ui_periods(f$meta$periods)
            ),
            width
        ),
        term__fit(t_line, width),
        term__prefixed_lines(
            "Selection ",
            shift_ui_view__ui_selection(plan),
            width
        ),
        term__fit(
            paste("Output", shift_print__display_path(f$output_dir)),
            width
        ),
        if (!is.null(f$meta$observed_reference)) {
            term__labeled_lines(
                "Observed",
                shift_ui_view__ui_reference(f$meta$observed_reference),
                width
            )
        }
    )
    if (!identical(detail, "normal")) {
        opts <- shift_print__format_options(unclass(f$transform@options))
        policy <- if (isTRUE(f$control@allow_partial)) {
            "partial cases allowed"
        } else {
            "all cases required"
        }
        lines <- c(
            lines,
            if (!is.null(opts)) {
                term__labeled_lines("Options", opts, width)
            },
            term__fit(
                sprintf(
                    "Policy %s \u00b7 store %s",
                    policy,
                    shift_print__display_path(plan@store_path)
                ),
                width
            )
        )
    }
    lines
}
# }}}

# Render live ESGF catalog request wait time and response counters.
# shift_ui_view__ui_query_lines {{{
shift_ui_view__ui_query_lines <- function(
    state,
    width = term__width()
) {
    d <- shift_stage__coalesce(state$current_details, list())
    if (is.null(d$request_started_at)) {
        return(character())
    }
    now <- shift_stage__coalesce(state$now_seconds, as.numeric(Sys.time()))
    active <- isTRUE(d$transfer_state %in% c("started", "transfer"))
    req_t <- if (active) {
        now - d$request_started_at
    } else {
        shift_stage__coalesce(d$request_seconds, 0)
    }
    parts <- c(
        paste(
            if (active) "waiting" else "response in",
            shift_ui_view__format_elapsed(req_t)
        ),
        if (isTRUE(d$query_timeout > 0) && active) {
            paste("timeout", shift_ui_view__format_elapsed(d$query_timeout))
        },
        if (!is.null(d$last_response_at) && active) {
            paste(
                "last response",
                shift_ui_view__format_elapsed(now - d$last_response_at),
                "ago"
            )
        }
    )
    counts <- c(
        sprintf("%d responses", shift_stage__coalesce(d$responses, 0L)),
        sprintf("%d cached", shift_stage__coalesce(d$cache_hits, 0L)),
        sprintf(
            "%d %s catalog records received",
            shift_stage__coalesce(d$records_received, 0L),
            shift_stage__coalesce(d$catalog_role, "")
        )
    )
    c(
        term__labeled_lines(
            "Request",
            paste(parts, collapse = " \u00b7 "),
            width
        ),
        term__labeled_lines(
            "Received",
            paste(counts, collapse = " \u00b7 "),
            width
        )
    )
}
# }}}

# Render stage-specific progress metrics (catalog, calibration, transfer,
# extraction, coverage, morphing, or EPW export).
# shift_ui_view__ui_metric_line {{{
shift_ui_view__ui_metric_line <- function(
    state,
    width = term__width()
) {
    width <- term__width(width)
    d <- shift_stage__coalesce(state$current_details, list())
    stage <- as.character(shift_stage__coalesce(state$stage, "planned"))[[1L]]
    prog <- shift_ui_state__ui_progress_values(state)
    cur <- prog$current
    tot <- prog$total
    ctx <- shift_stage__coalesce(state$plan_context, list())
    row <- function(label, ...) {
        term__labeled_lines(
            label,
            paste(c(...), collapse = " \u00b7 "),
            width
        )
    }
    det <- function(a = cur, b = tot) term__determinate(a, b, width)

    if (identical(d$unit_type, "catalog")) {
        return(shift_ui_view__ui_query_lines(state, width))
    }
    if (identical(d$unit_type, "epw_summary")) {
        return(row("EPWs", shift_stage__coalesce(det(), "Reading local files")))
    }
    if (shift_ui_render__is_calibration(d)) {
        req_id <- if (!is.null(d$request_id)) paste("request", d$request_id)
        return(row("Variables", det(), req_id, d$status))
    }
    if (identical(stage, "resolve")) {
        att <- if (!is.na(cur) && !is.na(tot)) {
            sprintf("node %d of %d", as.integer(cur), as.integer(tot))
        } else {
            "checking catalogs"
        }
        return(row("Status", att, ctx$selection))
    }
    if (
        identical(d$unit_type, "download_session") ||
            identical(stage, "download")
    ) {
        bd <- shift_ui_view__ui_metric_number(d, "bytes_done")
        bt <- shift_ui_view__ui_metric_number(d, "bytes_total")
        spd <- shift_ui_view__ui_metric_number(d, "speed_bps")
        act <- shift_ui_view__ui_metric_number(d, "active_task_count")
        bytes_str <- if (!is.na(bd)) {
            if (is.na(bt)) {
                shift_ui_view__ui_bytes(bd)
            } else {
                sprintf(
                    "%s/%s",
                    shift_ui_view__ui_bytes(bd),
                    shift_ui_view__ui_bytes(bt)
                )
            }
        }
        return(row(
            "Transfer",
            det(),
            bytes_str,
            if (!is.na(spd) && spd > 0) {
                paste0(shift_ui_view__ui_bytes(spd), "/s")
            },
            shift_ui_view__ui_eta(shift_ui_view__ui_metric_number(
                d,
                "eta_seconds"
            )),
            if (!is.na(act) && act > 0) sprintf("%d active", as.integer(act))
        ))
    }
    if (stage %in% c("extract_future", "extract_reference")) {
        return(row("Plans", det(), shift_ui_state__chr1(d$access_method)))
    }
    ready <- as.integer(shift_stage__coalesce(state$cases_ready, 0L))
    total <- as.integer(shift_stage__coalesce(state$cases_total, 0L))
    outs <- as.integer(shift_stage__coalesce(state$outputs_completed, 0L))
    if (identical(stage, "coverage")) {
        return(row(
            "Cases",
            det(ready, total),
            sprintf("ready %d", ready),
            sprintf("missing %d", max(0L, total - ready))
        ))
    }
    if (identical(stage, "morph")) {
        c_val <- if (!is.na(cur)) as.integer(cur) else 0L
        t_val <- if (!is.na(tot)) as.integer(tot) else ready
        return(row(
            "Cases",
            shift_stage__coalesce(
                det(c_val, t_val),
                sprintf("%d/%d", c_val, t_val)
            )
        ))
    }
    if (identical(stage, "write_epw")) {
        c_val <- if (!is.na(cur)) as.integer(cur) else outs
        t_val <- if (!is.na(tot)) as.integer(tot) else total
        return(row(
            "EPWs",
            det(c_val, t_val),
            sprintf("exported %d files", outs)
        ))
    }
    if (is.null(ctx$selection)) character() else row("Status", ctx$selection)
}
# }}}

SHIFT_UI_RAIL_SHORT <- c(
    collect = "Collect",
    resolve = "Resolve",
    download = "Download",
    extract = "Extract",
    extract_future = "Future",
    extract_reference = "Reference",
    coverage = "Coverage",
    morph = "Morph",
    write_epw = "EPW",
    export_epw = "Export"
)

# Render the horizontal stage progression rail, collapsing gracefully on narrow
# viewports.
# shift_ui_render__stage_rail {{{
shift_ui_render__stage_rail <- function(
    state,
    width = term__width(),
    motion = "none",
    frame = 0L
) {
    width <- term__width(width)
    seq_s <- as.character(shift_stage__coalesce(
        state$stage_sequence,
        character()
    ))
    cur <- as.character(shift_stage__coalesce(state$stage, "planned"))[[1L]]
    if (!length(seq_s)) {
        seq_s <- unique(c(
            cur,
            as.character(shift_stage__coalesce(state$next_stage, character()))
        ))
    }
    seq_s <- shift_ui_state__nonempty(seq_s)
    if (!length(seq_s)) {
        return(term__labeled_lines(
            "Flow",
            "Waiting for workflow stages",
            width
        ))
    }
    labels <- vapply(
        seq_s,
        function(s) {
            if (s %in% names(SHIFT_UI_RAIL_SHORT)) {
                SHIFT_UI_RAIL_SHORT[[s]]
            } else {
                shift_ui_view__ui_stage_label(s)
            }
        },
        character(1L)
    )
    done <- as.character(shift_stage__coalesce(
        state$completed_stages,
        character()
    ))
    term <- as.character(shift_stage__coalesce(state$status, "running"))[[1L]]
    vals <- vapply(
        seq_along(seq_s),
        function(i) {
            st <- seq_s[[i]]
            ss <- if (st %in% done || identical(term, "completed")) {
                "completed"
            } else if (identical(st, cur)) {
                if (term %in% c("failed", "cancelled", "partial", "stopping")) {
                    term
                } else {
                    "current"
                }
            } else {
                "pending"
            }
            lbl <- if (identical(ss, "completed")) {
                cli::col_green(labels[[i]])
            } else if (identical(ss, "pending")) {
                cli::style_dim(labels[[i]])
            } else {
                cli::style_bold(term__colorize(ss, labels[[i]]))
            }
            paste(term__state_symbol(ss, "none", frame), lbl)
        },
        character(1L)
    )
    full <- term__labeled_line(
        "Flow",
        paste(vals, collapse = cli::style_dim("  \u203a  "))
    )
    if (cli::ansi_nchar(full, type = "width") <= width) {
        return(full)
    }
    pos <- match(cur, seq_s)
    if (is.na(pos)) {
        pos <- 1L
    }
    nxt <- if (pos < length(vals)) {
        paste("next", vals[[pos + 1L]])
    } else {
        "final stage"
    }
    rows <- vapply(
        c(
            sprintf(
                "[%d/%d] %s \u00b7 %s",
                pos,
                length(seq_s),
                vals[[pos]],
                nxt
            ),
            sprintf("[%d/%d] %s", pos, length(seq_s), vals[[pos]]),
            vals[[pos]]
        ),
        function(v) term__labeled_line("Flow", v),
        character(1L)
    )
    fit <- which(cli::ansi_nchar(rows, type = "width") <= width)
    if (length(fit)) {
        rows[[fit[[1L]]]]
    } else {
        term__fit(rows[[length(rows)]], width)
    }
}
# }}}

# Format the two most recent workflow milestone lines with status glyphs.
# shift_ui_render__recent_lines {{{
shift_ui_render__recent_lines <- function(
    state,
    width = term__width()
) {
    vals <- shift_ui_state__nonempty(shift_stage__coalesce(
        state$recent_events,
        shift_stage__coalesce(state$last_event, character())
    ))
    vals <- utils::tail(vals, 2L)
    outs <- as.character(shift_stage__coalesce(
        state$recent_outcomes,
        character()
    ))
    if (length(outs) < length(vals)) {
        outs <- c(rep("completed", length(vals) - length(outs)), outs)
    }
    outs <- utils::tail(outs, length(vals))
    if (!length(vals)) {
        vals <- "No completed activity yet"
        outs <- "pending"
    }
    body <- unlist(
        lapply(seq_along(vals), function(i) {
            pfx <- paste0(
                "  ",
                term__state_symbol(outs[[i]], "none"),
                " "
            )
            term__prefixed_lines(pfx, vals[[i]], width)
        }),
        use.names = FALSE
    )
    c(
        term__fit(term__labeled_line("Recent", ""), width),
        body,
        rep("", max(0L, 2L - length(body)))
    )
}
# }}}

# Render completed/partial output summaries, file listings, and warnings.
# shift_ui_render__result_lines {{{
shift_ui_render__result_lines <- function(
    state,
    width = term__width()
) {
    outs <- as.integer(shift_stage__coalesce(state$outputs_completed, 0L))
    tot <- as.integer(shift_stage__coalesce(state$cases_total, outs))
    if (is.na(tot) || tot < outs) {
        tot <- outs
    }
    summary <- shift_stage__coalesce(
        state$result_summary,
        sprintf(
            "%d/%d EPW%s exported \u00b7 %d missing",
            outs,
            tot,
            if (tot == 1L) "" else "s",
            max(0L, tot - outs)
        )
    )
    out_dir <- shift_ui_state__chr1(shift_stage__coalesce(
        state$output_dir,
        state$plan_context$output
    ))
    paths <- unique(shift_ui_state__nonempty(shift_stage__coalesce(
        state$output_paths,
        character()
    )))
    lim <- suppressWarnings(as.numeric(shift_stage__coalesce(
        state$output_path_limit,
        5L
    ))[[1L]])
    if (!length(lim) || is.na(lim) || lim < 1) {
        lim <- 5L
    }
    shown <- if (is.finite(lim)) utils::head(paths, as.integer(lim)) else paths
    omitted <- length(paths) - length(shown)
    c(
        term__labeled_lines("Summary", summary, width),
        if (!is.null(out_dir)) {
            term__labeled_lines(
                "Output",
                shift_print__display_path(out_dir),
                width
            )
        },
        unlist(
            lapply(seq_along(shown), function(i) {
                term__labeled_lines(
                    if (i == 1L) "Files" else "",
                    basename(shown[[i]]),
                    width
                )
            }),
            use.names = FALSE
        ),
        if (omitted > 0L) {
            term__labeled_lines(
                "",
                sprintf(
                    "\u2026 %d more output%s",
                    omitted,
                    if (omitted == 1L) "" else "s"
                ),
                width
            )
        },
        if (!is.null(state$field_summary)) {
            term__labeled_lines("Fields", state$field_summary, width)
        },
        unlist(
            lapply(utils::head(state$warning_messages, 3L), function(m) {
                term__labeled_lines("Warning", m, width)
            }),
            use.names = FALSE
        )
    )
}
# }}}

# Render structured failure diagnosis lines with closest candidate evidence.
# shift_ui_render__failure_lines {{{
shift_ui_render__failure_lines <- function(
    state,
    width = term__width()
) {
    failure <- shift_stage__coalesce(state$failure_details, list())
    f <- shift_ui_state__failure_fields(failure)
    counts <- c(
        if (f$coverage) sprintf("%d incomplete", f$coverage),
        if (f$timeout) sprintf("%d timeout", f$timeout),
        if (f$network) sprintf("%d network", f$network),
        if (f$other) sprintf("%d other", f$other)
    )
    summary <- if (f$checked > 0L) {
        paste(
            c(
                sprintf("%d checked", f$checked),
                counts,
                sprintf("%d usable", f$usable)
            ),
            collapse = " \u00b7 "
        )
    } else {
        shift_stage__coalesce(failure$kind, "workflow failed")
    }
    reason <- as.character(shift_stage__coalesce(
        failure$cause,
        shift_stage__coalesce(
            failure$summary,
            shift_stage__coalesce(state$last_event, "Workflow failed")
        )
    ))[[1L]]
    ev <- c(
        if (length(f$identity)) {
            paste("Closest", paste(f$identity, collapse = "/"))
        },
        if (length(f$missing)) paste("Missing", f$missing[[1L]])
    )
    if (!length(ev)) {
        ev <- "Inspect the persisted run for complete diagnostics"
    }
    c(
        term__labeled_lines("Summary", summary, width),
        term__prefixed_lines(
            paste0("  ", term__state_symbol("failed", "none"), " "),
            reason,
            width
        ),
        term__prefixed_lines(
            paste0("  ", cli::col_blue("i"), " "),
            paste(ev, collapse = " \u00b7 "),
            width
        )
    )
}
# }}}

# Summarize a resolver node attempt row into a compact human-readable outcome.
# shift_ui_render__node_result_short {{{
shift_ui_render__node_result_short <- function(row) {
    outcome <- as.character(shift_stage__coalesce(row$outcome, "rejected"))[[
        1L
    ]]
    result <- as.character(shift_stage__coalesce(row$result, outcome))[[1L]]
    if (outcome %in% c("completed", "skipped", "reused")) {
        return(result)
    }
    fut <- suppressWarnings(as.numeric(shift_stage__coalesce(
        row$future,
        NA_real_
    )))
    ref <- suppressWarnings(as.numeric(shift_stage__coalesce(
        row$reference,
        NA_real_
    )))
    if (!is.na(ref) && ref == 0 && !is.na(fut) && fut > 0) {
        return("no reference files")
    }
    if (!is.na(fut) && fut == 0) {
        return("no future files")
    }
    switch(
        shift_ui_view__ui_error_kind(result),
        timeout = "request timed out",
        network = "network error",
        coverage = "incomplete coverage",
        ambiguity = "ambiguous selection",
        term__fit(term__error_summary(result), 48L)
    )
}
# }}}

# Render the live resolver node attempt summary section inside a status panel.
# shift_ui_render__live_node_lines {{{
shift_ui_render__live_node_lines <- function(
    state,
    width = term__width(),
    motion = "none",
    frame = 0L
) {
    rows <- data.table::as.data.table(shift_stage__coalesce(
        state$node_rows,
        data.table::data.table()
    ))
    attempts <- nrow(rows)
    vals <- character()
    if (attempts) {
        rows <- utils::tail(rows, 2L)
        vals <- unlist(
            lapply(seq_len(nrow(rows)), function(i) {
                out <- if ("outcome" %in% names(rows)) {
                    as.character(shift_stage__coalesce(
                        rows$outcome[[i]],
                        "rejected"
                    ))
                } else {
                    "rejected"
                }
                dur <- if ("duration" %in% names(rows)) {
                    shift_ui_state__chr1(rows$duration[[i]])
                }
                cnts <- c(
                    if ("future" %in% names(rows) && !is.na(rows$future[[i]])) {
                        sprintf("%d future", rows$future[[i]])
                    },
                    if (
                        "reference" %in%
                            names(rows) &&
                            !is.na(rows$reference[[i]])
                    ) {
                        sprintf("%d reference", rows$reference[[i]])
                    },
                    if (!is.null(dur) && !identical(dur, "\u2014")) dur
                )
                sfx <- if (length(cnts)) {
                    paste0(" \u00b7 ", paste(cnts, collapse = " \u00b7 "))
                } else {
                    ""
                }
                pfx <- sprintf(
                    "  %s %-6s ",
                    term__state_symbol(out, "none", frame),
                    rows$node[[i]]
                )
                term__prefixed_lines(
                    pfx,
                    paste0(
                        shift_ui_render__node_result_short(as.list(rows[i])),
                        sfx
                    ),
                    width
                )
            }),
            use.names = FALSE
        )
    }
    vals <- c(vals, rep("", max(0L, 2L - length(vals))))
    d <- shift_stage__coalesce(state$current_details, list())
    cur <- shift_ui_view__ui_metric_number(d, "current", 0)
    tot <- shift_ui_view__ui_metric_number(d, "total", NA_real_)
    hd <- if (!is.na(tot) && tot > 0) {
        sprintf(
            "%d tried \u00b7 %d remaining",
            attempts,
            max(0L, as.integer(tot) - as.integer(cur))
        )
    } else {
        sprintf("%d tried", attempts)
    }
    c(
        term__fit(term__labeled_line("Attempts", hd), width),
        vapply(vals, term__fit, character(1L), width = width)
    )
}
# }}}

# Render the full bordered or narrow single-run dashboard lines from state.
# shift_ui_view__ui_status_lines {{{
shift_ui_view__ui_status_lines <- function(
    state,
    width = term__width(),
    motion = c("none", "full", "reduced"),
    frame = 0L,
    height = NULL
) {
    motion <- match.arg(motion)
    if (
        identical(state$batch_context$kind, "discovery") &&
            identical(state$stage, "discovery")
    ) {
        return(shift_batch_ui__discovery_lines(
            state,
            width,
            motion,
            frame,
            height = height
        ))
    }
    lay <- term__layout(width)
    cw <- lay$content_width
    status <- as.character(shift_stage__coalesce(state$status, "running"))[[1L]]
    ctx <- shift_stage__coalesce(state$plan_context, list())
    task_label <- as.character(shift_stage__coalesce(
        state$task_label,
        shift_stage__coalesce(ctx$title, "Future EPW")
    ))[[1L]]
    header <- term__fit(
        shift_ui_render__panel_header(
            task_label,
            status,
            stage = state$stage,
            elapsed = shift_stage__coalesce(state$elapsed_seconds, 0),
            run_id = state$run_id,
            detail = state$detail
        ),
        lay$width
    )
    plan_lines <- shift_ui_view__ui_plan_lines(ctx, width = cw)
    if (
        length(ctx$items) && all(ctx$items %in% c(task_label, "input request"))
    ) {
        plan_lines <- character()
    }
    batch <- shift_stage__coalesce(state$batch_context, list())
    if (length(batch)) {
        bline <- if (identical(batch$kind, "discovery")) {
            term__labeled_lines("Discovery", batch$message, cw)
        } else {
            term__labeled_lines(
                "Batch",
                sprintf(
                    "%s \u00b7 child %d/%d \u00b7 %d completed \u00b7 %d failed",
                    batch$id,
                    batch$current,
                    batch$total,
                    batch$completed,
                    batch$failed
                ),
                cw
            )
        }
        plan_lines <- c(bline, plan_lines)
    }
    d <- shift_stage__coalesce(state$current_details, list())
    cur_ctx <- shift_ui_render__current_context(d, suffix_catalog = TRUE)
    cur_lbl <- shift_stage__coalesce(
        state$unit_label,
        shift_stage__coalesce(state$stage_message, "Waiting")
    )
    if (length(cur_ctx)) {
        cur_lbl <- paste(c(cur_ctx, cur_lbl), collapse = " \u00b7 ")
    }
    cur_stat <- shift_ui_render__status_marker(status, include_queued = TRUE)
    cur_name <- if (identical(status, "failed")) {
        "Failure"
    } else if (identical(status, "cancelled")) {
        "Stopped"
    } else if (shift_ui_render__is_calibration(d)) {
        "Calibration"
    } else {
        "Now"
    }
    current <- term__labeled_lines(
        cur_name,
        sprintf(
            "%s %s",
            term__state_symbol(cur_stat, motion, frame),
            cli::style_bold(cur_lbl)
        ),
        cw
    )
    metrics <- shift_ui_view__ui_metric_line(state, width = cw)
    term_prob <- status %in% c("failed", "cancelled")
    term_res <- status %in% c("completed", "partial", "waiting")
    context <- if (term_prob) {
        shift_ui_render__failure_lines(state, cw)
    } else if (term_res) {
        shift_ui_render__result_lines(state, cw)
    } else if (identical(state$stage, "resolve")) {
        shift_ui_render__live_node_lines(state, cw, motion, frame)
    } else {
        shift_ui_render__recent_lines(state, cw)
    }
    plan_lines <- vapply(
        plan_lines,
        term__fit,
        character(1L),
        width = cw
    )
    workflow <- vapply(
        c(
            if (length(state$stage_sequence) > 1L) {
                shift_ui_render__stage_rail(state, cw, motion, frame)
            },
            if (!term_res) current,
            if (
                !term_res ||
                    isTRUE(state$stage %in% c("coverage", "morph", "write_epw"))
            ) {
                metrics
            }
        ),
        term__fit,
        character(1L),
        width = cw
    )
    term__panel_box(
        header,
        list(
            list(title = NULL, lines = plan_lines),
            list(title = "Workflow", lines = workflow, omit_if_empty = TRUE),
            list(
                title = if (term_prob) {
                    "Diagnosis"
                } else if (term_res) {
                    "Results"
                } else {
                    "Activity"
                },
                lines = context
            )
        ),
        width = lay$width,
        panel = lay$panel
    )
}
# }}}

# Render a single-line compact fallback status summary from workflow state.
# shift_ui_view__ui_compact_line {{{
shift_ui_view__ui_compact_line <- function(
    state,
    width = term__width(),
    motion = c("none", "full", "reduced"),
    frame = 0L
) {
    motion <- match.arg(motion)
    width <- term__width(width)
    status <- as.character(shift_stage__coalesce(state$status, "running"))[[1L]]
    stage <- shift_ui_view__ui_stage_label(shift_stage__coalesce(
        state$stage,
        "planned"
    ))
    batch <- shift_stage__coalesce(state$batch_context, list())
    if (
        identical(batch$kind, "discovery") &&
            identical(state$stage, "discovery")
    ) {
        fin <- status %in% STATE_TERMINAL_STATUSES
        summary <- if (fin) {
            shift_stage__coalesce(state$result_summary, state$unit_label)
        } else {
            q <- shift_stage__coalesce(state$current_details, list())
            paste(
                c(
                    if (!is.null(batch$current)) {
                        sprintf("method %d/%d", batch$current, batch$total)
                    },
                    batch$scope,
                    if (
                        isTRUE(q$transfer_state %in% c("started", "transfer"))
                    ) {
                        paste(
                            "wait",
                            shift_ui_view__format_elapsed(
                                as.numeric(Sys.time()) - q$request_started_at
                            )
                        )
                    } else if (!is.null(batch$alternative)) {
                        sprintf(
                            "inputs %d/%d",
                            batch$alternative,
                            batch$alternatives
                        )
                    }
                ),
                collapse = " \u00b7 "
            )
        }
        return(term__fit(
            paste(
                term__state_symbol(status, motion, frame),
                if (fin) toupper(status) else "Discovery",
                summary
            ),
            width
        ))
    }
    if (identical(batch$kind, "discovery")) {
        stage <- if (!is.null(batch$method_label)) {
            sprintf(
                "Discovery %d/%d: %s / inputs %d/%d / %s",
                batch$current,
                batch$total,
                batch$method_label,
                batch$alternative,
                batch$alternatives,
                batch$scope
            )
        } else {
            paste("Discovery", batch$message)
        }
    }
    vals <- shift_ui_state__ui_progress_values(state)
    counter <- if (
        !identical(batch$kind, "discovery") &&
            !is.na(vals$current) &&
            !is.na(vals$total) &&
            vals$total > 0
    ) {
        sprintf("%d/%d", as.integer(vals$current), as.integer(vals$total))
    }
    d <- shift_stage__coalesce(state$current_details, list())
    if (shift_ui_render__is_calibration(d)) {
        stage <- "Calibration"
        if (!is.null(counter)) counter <- paste(counter, "variables")
    }
    ctx <- shift_ui_render__current_context(d, suffix_catalog = FALSE)
    unit <- as.character(shift_stage__coalesce(
        state$unit_label,
        shift_stage__coalesce(state$stage_message, "Waiting")
    ))[[1L]]
    if (
        length(ctx) &&
            !all(vapply(ctx, grepl, logical(1L), x = unit, fixed = TRUE))
    ) {
        unit <- paste(c(ctx, unit), collapse = " \u00b7 ")
    }
    marker <- shift_ui_render__status_marker(status)
    if (identical(status, "stopping")) {
        stage <- paste("STOPPING", stage)
    }
    if (identical(status, "waiting")) {
        stage <- paste(
            cli::ansi_strip(term__status_badge(status, state$stage)),
            stage
        )
    }
    parts <- c(
        paste(term__state_symbol(marker, motion, frame), stage),
        counter,
        unit,
        shift_ui_view__format_elapsed(shift_stage__coalesce(
            state$elapsed_seconds,
            0
        ))
    )
    term__fit(
        paste(shift_ui_state__nonempty(parts), collapse = " \u00b7 "),
        width
    )
}
# }}}

# Render the resolver node attempt table using shared borderless table rows.
# shift_ui_view__ui_node_table {{{
shift_ui_view__ui_node_table <- function(
    rows,
    width = term__width(),
    detail = "normal"
) {
    rows <- data.table::as.data.table(rows)
    if (!nrow(rows)) {
        return(character())
    }
    width <- term__width(width)
    inc_cnt <- width >= 56L
    inc_dur <- width >= 72L && "duration" %in% names(rows)
    cols <- c(
        "Node",
        if (inc_cnt) c("Future", "Reference"),
        if (inc_dur) "Time"
    )
    sizes <- c(
        term__col_width("Node", rows$node, 4L, 12L),
        if (inc_cnt) c(7L, 9L),
        if (inc_dur) 7L
    )
    cols <- c(cols, "Result")
    sizes <- c(sizes, max(1L, width - 2L - sum(sizes) - 2L * length(sizes)))
    body <- vapply(
        seq_len(nrow(rows)),
        function(i) {
            res <- if (identical(detail, "normal")) {
                shift_ui_render__node_result_short(as.list(rows[i]))
            } else {
                cli::ansi_strip(rows$result[[i]])
            }
            vals <- c(
                rows$node[[i]],
                if (inc_cnt) c(rows$future[[i]], rows$reference[[i]]),
                if (inc_dur) rows$duration[[i]],
                res
            )
            term__table_row(vals, sizes, width)
        },
        character(1L)
    )
    lines <- c(
        cli::style_bold("Resolver attempts"),
        cli::style_dim(term__table_row(cols, sizes, width)),
        body
    )
    vapply(lines, term__fit, character(1L), width = width)
}
# }}}

# Render single-model or multi-model/batch case status tables.
# shift_ui_view__ui_case_table {{{
shift_ui_view__ui_case_table <- function(
    rows,
    width = term__width(),
    detail = "normal"
) {
    rows <- data.table::as.data.table(rows)
    if (!nrow(rows)) {
        return(character())
    }
    width <- term__width(width)
    miss_lines <- function(i, use_pfx = FALSE) {
        if (identical(detail, "normal") || !"missing_reason" %in% names(rows)) {
            return(character())
        }
        reason <- shift_ui_state__chr1(rows$missing_reason[[i]])
        if (is.null(reason)) {
            return(character())
        }
        if (use_pfx) {
            term__prefixed_lines("    ", reason, width)
        } else {
            paste0(
                "    ",
                cli::ansi_strwrap(reason, width = max(1L, width - 4L))
            )
        }
    }
    multi <- "method" %in%
        names(rows) ||
        ("source_id" %in%
            names(rows) &&
            data.table::uniqueN(rows$source_id) > 1L)
    if (multi) {
        cols <- intersect(
            c(
                "method",
                "scale",
                "reconstruction",
                "model",
                "source_id",
                "experiment_id",
                "period",
                "variant_label",
                "status"
            ),
            names(rows)
        )
        if ("model" %in% cols) {
            cols <- setdiff(cols, "source_id")
        }
        body <- unlist(
            lapply(seq_len(nrow(rows)), function(i) {
                vals <- vapply(
                    cols,
                    function(col) as.character(rows[[col]][[i]]),
                    character(1L)
                )
                c(
                    term__prefixed_lines(
                        "  ",
                        paste(vals, collapse = " \u00b7 "),
                        width
                    ),
                    miss_lines(i, TRUE)
                )
            }),
            use.names = FALSE
        )
        return(c("Cases", body))
    }
    col_or <- function(nm, def = "\u2014") {
        if (nm %in% names(rows)) rows[[nm]] else rep(def, nrow(rows))
    }
    scen <- col_or("experiment_id")
    per <- col_or("period")
    mem <- col_or("variant_label")
    stat <- col_or("status", "unknown")
    inc_m <- width >= 68L
    sw <- term__col_width("Scenario", scen, 8L, 14L)
    pw <- term__col_width("Period", per, 6L, 12L)
    mw <- if (inc_m) term__col_width("Member", mem, 6L, 14L) else 0L
    cols <- c("Scenario", "Period", if (inc_m) "Member", "Status")
    sizes <- c(
        sw,
        pw,
        if (inc_m) mw,
        max(10L, width - (sw + pw + mw + if (inc_m) 10L else 7L))
    )
    body <- unlist(
        lapply(seq_len(nrow(rows)), function(i) {
            vals <- c(scen[[i]], per[[i]], if (inc_m) mem[[i]], stat[[i]])
            c(
                term__table_row(vals, sizes, width),
                miss_lines(i, FALSE)
            )
        }),
        use.names = FALSE
    )
    vapply(
        c("Cases", term__table_row(cols, sizes, width), body),
        term__fit,
        character(1L),
        width = width
    )
}
# }}}

# Assemble a complete single-run dashboard view (lines, compact, nodes, cases)
# from persisted or live state tables.
# shift_ui_view__ui_table_view {{{
shift_ui_view__ui_table_view <- function(
    row,
    cases,
    events,
    width = term__width(),
    detail = "normal",
    motion = "none",
    frame = 0L,
    outputs = NULL,
    diagnostics = NULL,
    ui_state = NULL
) {
    state <- shift_ui_state__ui_live_state(
        row,
        shift_ui_state__ui_table_state(row, events, cases),
        ui_state
    )
    if (!is.null(outputs) && state$status %in% c("completed", "partial")) {
        comp <- shift_inspect__completion(
            cases,
            outputs,
            shift_stage__coalesce(diagnostics, shift_stage__diagnostics_empty())
        )
        state[names(comp)] <- comp
        state$outputs_completed <- nrow(outputs)
        state$output_paths <- shift_stage__effective_output_paths(outputs)
    }
    state$output_path_limit <- if (identical(detail, "normal")) 5L else Inf
    list(
        state = state,
        lines = shift_ui_view__ui_status_lines(state, width, motion, frame),
        compact = shift_ui_view__ui_compact_line(state, width, motion, frame),
        nodes = shift_ui_view__ui_node_table(
            shift_ui_state__ui_event_nodes(events),
            width,
            detail
        ),
        cases = shift_ui_view__ui_case_table(cases, width, detail)
    )
}
# }}}

# Build a dashboard view directly from a ShiftRun object.
# shift_ui_view__ui_run_view {{{
shift_ui_view__ui_run_view <- function(
    run,
    width = term__width(),
    detail = "normal",
    motion = "none",
    frame = 0L
) {
    outputs <- if (is.null(run@store_path) || !nzchar(run@store_path)) {
        run@meta$outputs
    } else {
        tryCatch(shift_outputs(run, refresh = FALSE), error = function(e) NULL)
    }
    shift_ui_view__ui_table_view(
        row = run@meta$run,
        cases = shift_cases(run, refresh = FALSE),
        events = run@meta$events,
        width = width,
        detail = detail,
        motion = motion,
        frame = frame,
        outputs = outputs,
        diagnostics = shift_diagnostics(run, refresh = FALSE),
        ui_state = run@meta$ui_state
    )
}
# }}}

# Format one persisted workflow event row into a timestamped log line.
# shift_ui_view__ui_persisted_event_line {{{
shift_ui_view__ui_persisted_event_line <- function(
    event,
    detail = "normal",
    width = NULL
) {
    details <- shift_ui_state__ui_event_details(event)[[1L]]
    pfx <- if ("method" %in% names(event)) {
        c(event$method[[1L]], event$model[[1L]])
    } else {
        character()
    }
    ctx <- shift_ui_render__event_context(
        event$stage[[1L]],
        details,
        detail,
        prefix = pfx
    )
    line <- sprintf(
        "%s [%s] %s",
        format(event$created_at[[1L]], "%F %T"),
        paste(ctx, collapse = "]["),
        event$message[[1L]]
    )
    if (is.null(width)) line else term__fit(line, width)
}
# }}}

# }}}

# Batch & Model-Discovery Pure View Builders {{{

# Summarize variable combinations for model-discovery status panels.
# shift_batch_ui__discovery_variables {{{
shift_batch_ui__discovery_variables <- function(variables, detail = "normal") {
    if (!length(variables)) {
        return(NULL)
    }
    if (!identical(detail, "normal")) {
        return(paste(variables, collapse = ", "))
    }
    hum <- if ("hurs" %in% variables) {
        "relative humidity (hurs)"
    } else if (all(c("huss", "ps") %in% variables)) {
        "specific humidity + pressure (huss + ps)"
    }
    paste(c(paste(length(variables), "variables"), hum), collapse = " \u00b7 ")
}
# }}}

# Render the multi-method CMIP6 model discovery status panel lines.
# shift_batch_ui__discovery_lines {{{
shift_batch_ui__discovery_lines <- function(
    state,
    width,
    motion,
    frame,
    height = NULL
) {
    b <- state$batch_context
    status <- shift_stage__coalesce(state$status, "running")
    term <- status %in% STATE_TERMINAL_STATUSES
    lay <- term__layout(width)
    inner <- lay$content_width
    row <- function(label, val) {
        if (!length(val)) {
            character()
        } else {
            term__labeled_lines(
                label,
                paste(val, collapse = " \u00b7 "),
                inner
            )
        }
    }
    title <- shift_ui_render__panel_header(
        "Discover CMIP6 models",
        status,
        elapsed = state$elapsed_seconds,
        sep = " "
    )
    plan <- c(
        row("Site", b$site),
        row(
            "Target",
            c(
                if (is.null(b$target_models)) {
                    "all compatible GCMs"
                } else {
                    paste(b$target_models, "GCMs")
                },
                paste(length(b$scenarios), "scenarios"),
                paste(b$total, "methods")
            )
        ),
        row("Scenarios", b$scenarios),
        row("Periods", b$periods)
    )
    current <- if (!term) {
        c(
            row(
                "Method",
                if (!is.null(b$current)) {
                    sprintf("%d/%d: %s", b$current, b$total, b$method_label)
                }
            ),
            row(
                "Inputs",
                c(
                    if (!is.null(b$alternative)) {
                        sprintf(
                            "combination %d/%d",
                            b$alternative,
                            b$alternatives
                        )
                    },
                    shift_batch_ui__discovery_variables(
                        b$variables,
                        shift_stage__coalesce(state$detail, "normal")
                    )
                )
            ),
            row("Check", c(b$scope, b$scope_periods)),
            row(
                "Node",
                if (!is.null(b$node)) {
                    c(
                        shift_ui_view__node_label(b$node),
                        if (isTRUE(b$node_index > 1L)) {
                            sprintf(
                                "fallback node %d/%d",
                                b$node_index,
                                b$node_total
                            )
                        }
                    )
                }
            ),
            row(
                "Now",
                c(
                    term__state_symbol("running", motion, frame),
                    shift_stage__coalesce(state$unit_label, state$stage_message)
                )
            ),
            shift_ui_view__ui_query_lines(state, inner),
            row(
                "Cancel",
                if (interactive()) {
                    "Interrupt R to cancel"
                } else {
                    "Ctrl+C to cancel"
                }
            )
        )
    } else {
        character()
    }
    pool <- if (identical(b$common, FALSE)) {
        row("Pool", "Independent selection for each method")
    } else {
        row(
            "Common",
            if (is.null(b$common_models)) {
                "Pending checks across all methods"
            } else {
                paste(b$common_models, "compatible GCMs")
            }
        )
    }
    result <- if (identical(status, "completed")) {
        c(
            row("Summary", state$result_summary),
            row("Models", b$selected_models)
        )
    } else if (term) {
        shift_ui_render__failure_lines(state, inner)
    } else {
        c(pool, shift_ui_render__recent_lines(state, inner))
    }
    chrome <- if (lay$panel) 4L else 1L
    if (
        !term &&
            length(plan) + length(current) + length(result) + chrome >
                term__height(height)
    ) {
        recent <- state
        recent$recent_events <- utils::tail(state$recent_events, 1L)
        recent$recent_outcomes <- utils::tail(state$recent_outcomes, 1L)
        result <- c(pool, shift_ui_render__recent_lines(recent, inner))
    }
    term__panel_box(
        title,
        list(
            list(title = NULL, lines = plan),
            list(
                title = "Current search",
                lines = current,
                omit_if_empty = TRUE
            ),
            list(
                title = if (term) "Results" else "Recent checks",
                lines = result
            )
        ),
        width = lay$width,
        panel = lay$panel
    )
}
# }}}

# Render prioritized error and warning diagnostic lines for a batch snapshot.
# shift_batch_ui__diagnostic_lines {{{
shift_batch_ui__diagnostic_lines <- function(
    snapshot,
    width,
    limit = 3L,
    compact = FALSE
) {
    rows <- data.table::copy(snapshot$diagnostics)
    rows <- rows[rows$severity %in% c("error", "warning")]
    if (!nrow(rows)) {
        return(character())
    }
    rows <- rows[order(match(rows$severity, c("error", "warning")))]
    shown <- min(nrow(rows), limit)
    field <- function(l, v) term__field(l, v, width, compact)
    lines <- unlist(
        lapply(seq_len(shown), function(i) {
            r <- rows[i]
            act <- state__chr1(r$action)
            c(
                field(
                    if (identical(r$severity, "error")) {
                        "Failure"
                    } else {
                        "Warning"
                    },
                    paste(
                        c(r$method, r$model, r$message),
                        collapse = " \u00b7 "
                    )
                ),
                if (!is.na(act) && nzchar(act)) field("Action", act)
            )
        }),
        use.names = FALSE
    )
    if (shown < nrow(rows)) {
        lines <- c(
            lines,
            field(
                "More",
                sprintf(
                    "%d more diagnostics; use shift diagnostics",
                    nrow(rows) - shown
                )
            )
        )
    }
    lines
}
# }}}

# Render one batch child workflow's summary and live activity lines.
# shift_batch_ui__child_lines {{{
shift_batch_ui__child_lines <- function(
    child,
    index,
    state,
    width,
    detail,
    compact,
    motion,
    frame
) {
    field <- function(l, v) term__field(l, v, width, compact)
    id <- shift_ui_state__nonempty(c(child$site_id, child$method, child$model))
    label <- sprintf(
        "%s %s [%s] \u00b7 %s",
        term__state_symbol(child$status, motion, frame),
        cli::style_bold(paste(id, collapse = " / ")),
        child$method_status,
        child$status
    )
    cfg <- shift_ui_state__nonempty(c(
        child$scale,
        child$reconstruction,
        if (!is.na(child$current_stage)) {
            shift_ui_view__ui_stage_label(child$current_stage)
        }
    ))
    lines <- c(
        field(sprintf("#%d", index), label),
        field("", cli::style_dim(paste(cfg, collapse = " \u00b7 ")))
    )
    active <- child$status %in% STATE_ACTIVE_STATUSES
    if (length(state) && (active || !identical(detail, "normal"))) {
        cur <- shift_stage__coalesce(state$unit_label, state$stage_message)
        metric <- shift_ui_view__ui_metric_line(state, width)
        upd <- state__chr1(state$updated_at)
        elap <- paste(
            shift_ui_view__format_elapsed(shift_stage__coalesce(
                state$elapsed_seconds,
                0
            )),
            "elapsed"
        )
        lines <- c(
            lines,
            if (!is.null(cur)) field(if (active) "Now" else "Last", cur),
            if (compact) utils::head(metric, 1L) else metric,
            if (!is.null(state$last_event) && !identical(detail, "normal")) {
                field("Event", state$last_event)
            },
            field(
                "Updated",
                paste(c(if (!is.na(upd)) upd, elap), collapse = " \u00b7 ")
            )
        )
    }
    if (!identical(detail, "normal")) {
        vals <- shift_ui_state__nonempty(c(
            child$member,
            child$grid,
            child$run_id
        ))
        lines <- c(lines, field("Identity", paste(vals, collapse = " \u00b7 ")))
    }
    lines
}
# }}}

# Render the full or height-capped batch dashboard view from a batch snapshot.
# shift_batch_ui__view {{{
shift_batch_ui__view <- function(
    snapshot,
    width = term__width(),
    detail = "normal",
    motion = "none",
    frame = 0L,
    height = Inf
) {
    s <- snapshot$batch
    lay <- term__layout(width)
    cw <- lay$content_width
    compact <- is.finite(height)
    field <- function(l, v) term__field(l, v, cw, compact)
    header <- shift_ui_render__panel_header("Future EPW Batch", s$status)
    counts <- c(
        completed = s$completed,
        active = s$active,
        failed = s$failed,
        partial = s$partial,
        waiting = s$waiting,
        cancelled = shift_stage__coalesce(s$cancelled, 0L)
    )
    if (compact) {
        counts <- counts[
            counts > 0 | names(counts) %in% c("completed", "active")
        ]
    }
    prog <- snapshot$source_progress
    overview <- c(
        field("Batch", s$batch_id),
        field(
            "Matrix",
            sprintf(
                "%d configurations \u00b7 %d models \u00b7 %d children \u00b7 %d cases",
                s$configurations,
                s$models,
                s$children,
                s$cases
            )
        ),
        field(
            "Status",
            paste(
                sprintf("%d %s", counts, names(counts)),
                collapse = " \u00b7 "
            )
        ),
        if (identical(prog$unit_type, "source_reads")) {
            field(
                "Sources",
                sprintf(
                    "%d/%d files finished; %d active",
                    prog$current,
                    prog$total,
                    prog$active
                )
            )
        }
    )
    children <- snapshot$children
    groups <- lapply(seq_len(nrow(children)), function(i) {
        ch <- children[i]
        rows <- shift_batch_ui__child_lines(
            ch,
            i,
            snapshot$activity[[ch$child_key]],
            cw,
            detail,
            compact,
            motion,
            frame
        )
        if (!identical(detail, "normal") && nrow(snapshot$outputs)) {
            comp <- shift_inspect__completion(
                data.table::data.table(),
                snapshot$outputs[snapshot$outputs$child_key == ch$child_key],
                shift_stage__diagnostics_empty()
            )
            if (!is.null(comp$field_summary)) {
                rows <- c(rows, field("Fields", comp$field_summary))
            }
        }
        rows
    })
    exec <- snapshot$execution
    diag_lim <- if (compact) {
        1L
    } else if (identical(detail, "normal")) {
        3L
    } else {
        Inf
    }
    results <- c(
        field(
            "Summary",
            sprintf("%d EPW files \u00b7 %d warnings", s$epw_files, s$warnings)
        ),
        shift_batch_ui__diagnostic_lines(
            snapshot,
            cw,
            limit = diag_lim,
            compact = compact
        ),
        if (nrow(exec)) {
            field(
                "Call",
                sprintf(
                    "%d children reused \u00b7 %d started/resumed \u00b7 %s",
                    sum(exec$action == "reused"),
                    sum(exec$action != "reused"),
                    shift_ui_view__format_elapsed(shift_stage__coalesce(
                        snapshot$call_elapsed_seconds,
                        sum(exec$elapsed_seconds, na.rm = TRUE)
                    ))
                )
            )
        },
        if (
            !is.null(
                out_dir <- shift_print__display_path(
                    shift_ui_state__chr1(s$output_dir)
                )
            )
        ) {
            field("Output", out_dir)
        }
    )
    omitted <- 0L
    shortened <- FALSE
    if (compact) {
        prio <- match(children$status, STATE_STATUS_PRECEDENCE)
        ord <- order(prio, seq_len(nrow(children)), na.last = TRUE)
        focus <- c(
            utils::head(
                ord[
                    children$status[ord] %in%
                        c("unavailable", "failed", "blocked")
                ],
                1L
            ),
            utils::head(
                ord[children$status[ord] %in% STATE_ACTIVE_STATUSES],
                1L
            )
        )
        indices <- unique(c(focus, ord))
        rem <- max(
            0L,
            height -
                ((if (lay$panel) 4L else 1L) +
                    length(overview) +
                    length(results)) -
                1L
        )
        f_rows <- if (rem >= 2L * length(focus)) 2L else 1L
        selected <- list()
        for (pos in seq_along(indices)) {
            idx <- indices[[pos]]
            resv <- sum(match(focus, indices) > pos) * f_rows
            if (rem - resv < (if (idx %in% focus) f_rows else 2L)) {
                break
            }
            keep <- min(length(groups[[idx]]), rem - resv)
            shortened <- shortened || keep < length(groups[[idx]])
            selected[[length(selected) + 1L]] <- utils::head(
                groups[[idx]],
                keep
            )
            rem <- rem - keep
        }
        omitted <- length(groups) - length(selected)
        groups <- selected
    }
    workflows <- c(
        unlist(groups, use.names = FALSE),
        if (omitted > 0L) {
            field(
                "More",
                sprintf("%d children hidden; use shift show --verbose", omitted)
            )
        } else if (shortened) {
            field("More", "Activity shortened; use shift show --verbose")
        }
    )
    diag_mode <- s$status %in% c("failed", "blocked", "cancelled", "partial")
    lines <- term__panel_box(
        header,
        list(
            list(title = NULL, lines = overview),
            list(title = "Workflows", lines = workflows),
            list(
                title = if (diag_mode) "Diagnosis" else "Results",
                lines = results
            )
        ),
        width = lay$width,
        panel = lay$panel,
        wrap_header = TRUE
    )
    compact_line <- term__fit(
        sprintf(
            "Batch %s \u00b7 %d/%d children complete \u00b7 %d EPW files \u00b7 %d warnings",
            s$status,
            s$completed,
            s$children,
            s$epw_files,
            s$warnings
        ),
        lay$width
    )
    if (compact && length(lines) > height) {
        body <- c(
            compact_line,
            shift_batch_ui__diagnostic_lines(
                snapshot,
                cw,
                limit = 1L,
                compact = TRUE
            ),
            field("More", "Full details: shift show --verbose")
        )
        lines <- if (lay$panel && height >= 4L) {
            term__panel_box(
                header,
                list(list(
                    title = NULL,
                    lines = utils::head(body, height - 2L)
                )),
                width = lay$width,
                panel = TRUE
            )
        } else {
            utils::head(body, height)
        }
    }
    list(
        lines = lines,
        compact = compact_line,
        nodes = character(),
        cases = if (!identical(detail, "normal")) {
            shift_ui_view__ui_case_table(snapshot$cases, lay$width, detail)
        } else {
            character()
        }
    )
}
# }}}

# }}}

# vim: fdm=marker :
