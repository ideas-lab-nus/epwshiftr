#' @include shift-ui-state.R terminal-primitives.R shift-ui-views.R
NULL

# CLI presentation dispatch and command-group renderers. Consumes
# R/terminal-primitives.R and R/shift-ui-views.R strictly downward with zero
# dependency on R/shift-ui-render.R.

# Context & top-level CLI rendering dispatch {{{

# epwshiftr_cli_context {{{
epwshiftr_cli_context <- function(parsed) {
    args <- parsed$args
    if (
        isTRUE(parsed$help) || (length(args) && identical(args[[1L]], "help"))
    ) {
        topic <- if (isTRUE(parsed$help)) args else args[-1L]
        return(list(
            group = "help",
            command = paste(topic, collapse = " "),
            action = NULL
        ))
    }
    if (!length(args)) {
        return(list(group = NULL, command = NULL, action = NULL))
    }
    columns <- if (
        length(args) >= 2L &&
            identical(args[[1L]], "query") &&
            identical(args[[2L]], "search")
    ) {
        epwshiftr_cli_csv(
            epwshiftr_cli_parse_command(
                args[-seq_len(2L)],
                flags = c("--all", "--dry-run", "--no-progress"),
                options = cli_render__cols(
                    "--index-node --type --fields --columns --limit"
                )
            )$options[["--columns"]]
        )
    }
    list(
        group = args[[1L]],
        command = if (length(args) >= 2L) args[[2L]] else NULL,
        action = if (length(args) >= 3L) args[[3L]] else NULL,
        columns = columns
    )
}
# }}}

# epwshiftr_cli_render {{{
epwshiftr_cli_render <- function(result, context = NULL) {
    context <- shift_stage__coalesce(context, list())
    if (is.character(result)) {
        for (line in result) {
            cli::cli_text("{line}")
        }
        return(invisible(NULL))
    }
    group <- shift_stage__coalesce(context$group, "")
    command <- context$command
    action <- context$action
    switch(
        group,
        doctor = cli_render__dispatch_section(result, "doctor"),
        query = epwshiftr_cli_render_query(result, command, context = context),
        download = epwshiftr_cli_render_download(result, command, action),
        esgf = if (identical(command, "report")) {
            cli_render__dispatch_section(result, "esgf:report")
        } else {
            epwshiftr_cli_render_default(result)
        },
        storage = epwshiftr_cli_render_storage(result, command, action),
        shift = epwshiftr_cli_render_shift(result, command),
        extract = if (!cli_render__dispatch_table(result, "extract", command)) {
            epwshiftr_cli_render_table(
                result,
                title = cli_render__title("extract", command)
            )
        },
        morph = epwshiftr_cli_render_morph(result, command),
        epwshiftr_cli_render_default(result)
    )
}
# }}}

# }}}

# Declarative CLI table & multi-section specifications {{{

# Split a space-delimited column specification into a character vector.
# cli_render__cols {{{
cli_render__cols <- function(x) {
    if (is.null(x) || length(x) > 1L) {
        x
    } else {
        strsplit(x, " ", fixed = TRUE)[[1L]]
    }
}
# }}}

# Declarative lookup table for static (group, command) table views, multi-
# section views, command aliases, and fallback titles.
CLI_RENDER_SPECS <- local({
    tbl <- function(
        title,
        columns = NULL,
        field = NULL,
        show_types = TRUE,
        optional = FALSE
    ) {
        list(
            field = field,
            title = title,
            columns = cli_render__cols(columns),
            show_types = show_types,
            optional = optional
        )
    }
    sum_f <- function(field = "summary", title = "Summary", optional = FALSE) {
        list(field = field, title = title, optional = optional)
    }
    sum_k <- function(fields, title = "Summary") {
        list(fields = cli_render__cols(fields), title = title, optional = FALSE)
    }
    sec <- function(heading = NULL, summaries = list(), tables = list()) {
        list(heading = heading, summaries = summaries, tables = tables)
    }

    c_out <- "path case_id source_id experiment_id variant_label period morph_id"
    c_case <- "status source_id experiment_id variant_label grid_label period missing_reason"
    c_dl <- "status filename bytes_done size speed_bps eta_seconds attempts last_error job_id session_id task_id file_key"
    c_node <- "data_node service failure_rate failure_count success_count last_latency cooldown_until"
    c_chg <- "change_type filename size version data_node file_key query_id"
    c_sfile <- "relative_path size mtime"
    c_sreg <- "source file_key relative_path size"

    raw_tables <- list(
        "query:list" = c(
            "Stored ESGF queries",
            "query_id label tracked last_checked_at created_at updated_at"
        ),
        "query:preview" = c(
            "Query update preview",
            "query_id label file_total current_count new_count changed_count stale_count"
        ),
        "query:update" = c(
            "Query updates",
            "query_id label new_count changed_count stale_count file_total created_at update_id"
        ),
        "download:logs" = c(
            "Download events",
            "line message created_at event status error data_node job_id session_id task_id file_key"
        ),
        "download:jobs" = c(
            "Download jobs",
            "status mode bytes_done bytes_total speed_bps active_task_count job_id pid error created_at updated_at"
        ),
        "download:daemon" = c(
            "Download daemon",
            "status daemon_id pid port heartbeat_at error started_at stopped_at"
        ),
        "download:status" = c("Download tasks", c_dl),
        "download:sessions" = c(
            "Download sessions",
            "session_id status task_count label created_at finished_at started_at"
        ),
        "download:nodes" = c("Data nodes", paste(c_node, "dry_run")),
        "extract:plan" = c(
            "Extraction plan",
            "plan_id status query_id file_key site_id variable_id time_start time_stop"
        ),
        "extract:run" = c(
            "Extraction run",
            "plan_id status query_id site_id variable_id attempt_count last_error updated_at"
        ),
        "extract:retry" = c(
            "Extraction retry",
            "plan_id status query_id site_id variable_id attempt_count last_error dry_run"
        ),
        "extract:coverage" = c(
            "Extraction coverage",
            "plan_id complete status query_id site_id variable_id output_rows output_time_count last_error"
        ),
        "extract:artifacts" = c(
            "Extraction artifacts",
            "artifact_id kind role relative_path path created_at"
        ),
        "morph:variables" = c("Morph variables", "variable_id"),
        "morph:backends" = c(
            "Morph backends",
            "backend label required_variables methods"
        ),
        "morph:epw" = c("Morph EPW outputs", c_out),
        "morph:retry" = c(
            "Morph retry",
            "morph_id status label summary_id reference_summary_id baseline_id strict last_error dry_run case_id row_count output_path"
        ),
        "morph:status" = c(
            "Morph status",
            "morph_id status label strict summary_id reference_summary_id baseline_id updated_at last_error"
        ),
        "morph:outputs" = c("Morph outputs", c_out)
    )

    list(
        aliases = c(
            "download:events" = "download:logs",
            "download:stop" = "download:jobs",
            "download:tasks" = "download:status",
            "download:reset-nodes" = "download:nodes"
        ),
        tables = lapply(raw_tables, function(v) tbl(v[[1L]], v[[2L]])),
        sections = list(
            "doctor" = sec(
                "epwshiftr doctor",
                list(sum_f()),
                list(tbl("Checks", "check status message detail", "checks"))
            ),
            "query:preview" = sec(
                "Query update preview",
                list(sum_f()),
                list(tbl("Changes", c_chg, "changes"))
            ),
            "download:preflight" = sec(
                "Download preflight",
                list(sum_f()),
                list(
                    tbl(
                        "Changes",
                        setdiff(cli_render__cols(c_chg), "query_id"),
                        "changes"
                    ),
                    tbl(
                        "Files",
                        "status filename size local_path file_key",
                        "files"
                    ),
                    tbl(
                        "Candidates",
                        "data_node priority check_ok check_latency check_cached target_rel_path file_key url",
                        "candidates"
                    )
                )
            ),
            "download:watch" = sec(
                "Download activity",
                list(sum_f()),
                list(
                    tbl(
                        "Jobs",
                        "status mode bytes_done bytes_total speed_bps active_task_count job_id pid error",
                        "jobs",
                        optional = TRUE
                    ),
                    tbl("Tasks", c_dl, "tasks"),
                    tbl("Data nodes", c_node, "nodes"),
                    tbl(
                        "Recent events",
                        "created_at event status error job_id session_id task_id file_key",
                        "events"
                    )
                )
            ),
            "esgf:report" = sec(
                "ESGF report",
                tables = list(
                    tbl(
                        "Summary",
                        "query_id label tracked file_total current_count local_count bytes_missing download_incomplete download_retryable last_download_session_id",
                        "summary"
                    ),
                    tbl(
                        "Updates",
                        "query_id new_count changed_count stale_count file_total created_at update_id",
                        "updates"
                    ),
                    tbl("Changes", c_chg, "changes"),
                    tbl(
                        "Downloads",
                        "status filename bytes_done size last_error session_id task_id file_key",
                        "downloads"
                    ),
                    tbl("Data nodes", c_node, "nodes")
                )
            ),
            "storage:report" = sec(
                "Storage report",
                list(sum_f()),
                list(
                    tbl("Download files", c_sfile, "downloads"),
                    tbl("Registered files", c_sreg, "registered"),
                    tbl("Untracked files", c_sfile, "untracked_files"),
                    tbl("Missing records", c_sreg, "missing_records"),
                    tbl("Temporary files", c_sfile, "tmp"),
                    tbl(
                        "Orphan records",
                        "file_key filename size local_path",
                        "orphan_records"
                    )
                )
            ),
            "storage:validate" = sec(
                "Storage validation",
                list(sum_f()),
                list(
                    tbl(
                        "Files",
                        "file_key filename local_path exists size_ok checksum_ok layout_ok",
                        "files"
                    ),
                    tbl(
                        "Artifacts",
                        "artifact_id file_key relative_path exists size_ok",
                        "artifacts"
                    ),
                    tbl("Untracked files", c_sfile, "untracked"),
                    tbl(
                        "Actions",
                        "action target file_key from to reason",
                        "actions"
                    )
                )
            ),
            "shift:run" = sec(
                "Shift workflow",
                list(
                    sum_f("intent", "Requested workflow", optional = TRUE),
                    sum_k("status run_id query_id morph_id diagnostic_count")
                ),
                list(
                    tbl("Cases", c_case, "cases"),
                    tbl("Outputs", c_out, "outputs"),
                    tbl(
                        "Next steps",
                        "step command",
                        "next_steps",
                        show_types = FALSE
                    )
                )
            ),
            "shift:show" = sec(
                "Shift workflow run",
                list(sum_f("run", "Run")),
                list(
                    tbl("Cases", c_case, "cases", show_types = FALSE),
                    tbl(
                        "Outputs",
                        "path export_path source_id experiment_id variant_label period",
                        "outputs",
                        show_types = FALSE
                    ),
                    tbl(
                        "Events",
                        "created_at stage status message",
                        "events",
                        show_types = FALSE
                    ),
                    tbl(
                        "Diagnostics",
                        "stage severity code message action",
                        "diagnostics",
                        show_types = FALSE
                    )
                )
            ),
            "shift:config:validate" = sec(
                "Shift config validation",
                list(
                    sum_f("intent", "Requested workflow"),
                    sum_k("status config validation readiness")
                ),
                list(
                    tbl("Cases", NULL, "cases"),
                    tbl("Plan", NULL, "explain"),
                    tbl("Selected models", NULL, "selected_models"),
                    tbl(
                        "Readiness checks",
                        "severity code message action",
                        "diagnostics"
                    )
                )
            ),
            "shift:watch" = sec(
                tables = list(
                    tbl("Outputs", c_out, "outputs", show_types = FALSE),
                    tbl(
                        "Diagnostics",
                        "stage severity code message query_id plan_id morph_id action",
                        "diagnostics",
                        show_types = FALSE
                    )
                )
            ),
            "shift:prune" = sec(
                "Shift store prune",
                list(
                    sum_k(
                        "target dry_run compacted skipped_active db_bytes_before db_bytes_after"
                    )
                ),
                list(
                    tbl(
                        "Summary",
                        "scope items bytes pruned_items pruned_bytes",
                        "summary"
                    ),
                    tbl(
                        "Items",
                        "scope action relative_path size pruned",
                        "items",
                        show_types = FALSE
                    )
                )
            ),
            "morph:run" = sec(
                "Morph run",
                list(sum_k("status morph_id diagnostic_count")),
                list(
                    tbl(
                        "Plan",
                        "morph_id status summary_id reference_summary_id baseline_id strict last_error",
                        "plan"
                    ),
                    tbl(
                        "Results",
                        "case_id row_count output_path morph_id",
                        "results"
                    )
                )
            )
        ),
        titles = list(
            query = c(
                status = "Query status",
                files = "Query files",
                updates = "Query updates",
                changes = "Query changes",
                tags = "Query tags",
                track = "Query tracking",
                untrack = "Query tracking",
                tag = "Query tags",
                untag = "Query tags",
                remove = "Query removal",
                .default = "Query result"
            ),
            download = c(
                run = "Download run",
                resume = "Download resume",
                verify = "Download verification",
                cancel = "Download cancellation",
                retry = "Download retry",
                .default = "Download result"
            ),
            storage = c(
                repair = "Storage repair",
                cleanup = "Storage cleanup",
                .default = "Storage result"
            ),
            shift = c(
                cancel = "Shift cancellation",
                logs = "Shift job logs",
                status = "Shift status",
                diagnostics = "Shift diagnostics",
                outputs = "Shift outputs",
                data = "Shift data",
                resume = "Shift resume",
                spec = "Workflow specification",
                lock = "Workflow provenance lock",
                verify = "Workflow lock verification",
                replay = "Workflow replay",
                prune = "Shift store prune",
                .default = "Shift result"
            ),
            extract = c(.default = "Extraction result"),
            morph = c(run = "Morph run", .default = "Morph result")
        )
    )
})

# Resolve the static fallback title for a CLI group/command pair.
# cli_render__title {{{
cli_render__title <- function(group, command) {
    titles <- CLI_RENDER_SPECS$titles[[group]]
    if (is.null(titles)) {
        return(NULL)
    }
    key <- if (!is.null(command) && command %in% names(titles)) {
        command
    } else {
        ".default"
    }
    unname(titles[[key]])
}
# }}}

# Render a command whose human output is one declarative table specification.
# cli_render__dispatch_table {{{
cli_render__dispatch_table <- function(result, group, command) {
    if (is.null(command)) {
        return(FALSE)
    }
    key <- paste(group, command, sep = ":")
    if (key %in% names(CLI_RENDER_SPECS$aliases)) {
        key <- CLI_RENDER_SPECS$aliases[[key]]
    }
    spec <- CLI_RENDER_SPECS$tables[[key]]
    if (is.null(spec)) {
        return(FALSE)
    }
    epwshiftr_cli_render_table(
        result,
        title = spec$title,
        columns = spec$columns,
        show_types = shift_stage__coalesce(spec$show_types, TRUE)
    )
    TRUE
}
# }}}

# Render a declarative multi-section CLI view from CLI_RENDER_SPECS$sections.
# cli_render__dispatch_section {{{
cli_render__dispatch_section <- function(result, key) {
    spec <- CLI_RENDER_SPECS$sections[[key]]
    if (!is.null(spec$heading)) {
        cli::cli_h1(spec$heading)
    }
    for (s in spec$summaries) {
        value <- if (!is.null(s$fields)) {
            result[intersect(s$fields, names(result))]
        } else {
            result[[s$field]]
        }
        if (!isTRUE(s$optional) || !is.null(value)) {
            epwshiftr_cli_render_summary(value, s$title)
        }
    }
    for (t in spec$tables) {
        value <- result[[t$field]]
        if (!isTRUE(t$optional) || !is.null(value)) {
            epwshiftr_cli_render_table(
                value,
                title = t$title,
                columns = t$columns,
                show_types = shift_stage__coalesce(t$show_types, TRUE)
            )
        }
    }
    invisible(NULL)
}
# }}}

# }}}

# Command-group CLI renderers {{{

# epwshiftr_cli_render_query {{{
epwshiftr_cli_render_query <- function(result, command, context = NULL) {
    if (identical(command, "search")) {
        if (is.list(result) && !is.data.frame(result)) {
            cli::cli_h1("ESGF search")
            epwshiftr_cli_render_summary(
                result[setdiff(names(result), "query")],
                "Dry run"
            )
            if (!is.null(result$query)) {
                epwshiftr_cli_render_default(
                    result$query,
                    title = "Query parameters"
                )
            }
            return(invisible(NULL))
        }
        columns <- context$columns
        if (!is.null(columns)) {
            missing <- setdiff(columns, names(result))
            if (length(missing)) {
                epwshiftr_cli_usage_abort(sprintf(
                    "Unknown display column(s): %s. Add them to --fields if they are ESGF result fields.",
                    paste(missing, collapse = ", ")
                ))
            }
        } else {
            columns <- cli_render__cols(
                "title filename variable_id experiment_id source_id data_node size id dataset_id"
            )
        }
        return(epwshiftr_cli_render_table(
            result,
            title = "ESGF search results",
            columns = columns
        ))
    }
    if (
        identical(command, "preview") &&
            is.list(result) &&
            !is.data.frame(result)
    ) {
        return(cli_render__dispatch_section(result, "query:preview"))
    }
    if (identical(command, "show")) {
        return(epwshiftr_cli_render_named_list(result, title = "Query"))
    }
    if (cli_render__dispatch_table(result, "query", command)) {
        return(invisible(NULL))
    }
    epwshiftr_cli_render_default(
        result,
        title = cli_render__title("query", command)
    )
}
# }}}

# epwshiftr_cli_render_download {{{
epwshiftr_cli_render_download <- function(result, command, action = NULL) {
    if (identical(command, "preflight")) {
        return(cli_render__dispatch_section(result, "download:preflight"))
    }
    if (identical(command, "watch")) {
        return(epwshiftr_cli_render_download_watch(result))
    }
    if (identical(command, "config")) {
        return(epwshiftr_cli_render_named_list(
            result,
            title = paste(
                "Download config",
                shift_stage__coalesce(shift_ui_state__chr1(action), "")
            )
        ))
    }
    if (cli_render__dispatch_table(result, "download", command)) {
        return(invisible(NULL))
    }
    epwshiftr_cli_render_default(
        result,
        title = cli_render__title("download", command)
    )
}
# }}}

# epwshiftr_cli_render_download_watch {{{
epwshiftr_cli_render_download_watch <- function(result) {
    cli_render__dispatch_section(result, "download:watch")
}
# }}}

# epwshiftr_cli_render_storage {{{
epwshiftr_cli_render_storage <- function(result, command, action = NULL) {
    if (identical(command, "report")) {
        if (is.list(result) && !is.data.frame(result)) {
            return(cli_render__dispatch_section(result, "storage:report"))
        }
        return(epwshiftr_cli_render_summary(result, "Storage report"))
    }
    if (identical(command, "validate")) {
        return(cli_render__dispatch_section(result, "storage:validate"))
    }
    if (identical(command, "layout")) {
        return(epwshiftr_cli_render_summary(
            result,
            paste(
                "Storage layout",
                shift_stage__coalesce(shift_ui_state__chr1(action), "")
            )
        ))
    }
    epwshiftr_cli_render_default(
        result,
        title = cli_render__title("storage", command)
    )
}
# }}}

# epwshiftr_cli_render_shift {{{
epwshiftr_cli_render_shift <- function(result, command) {
    if (identical(command, "spec") || inherits(result, "shift_spec")) {
        return(cli_render__shift_spec(result))
    }
    if (identical(command, "lock") || inherits(result, "shift_lock")) {
        return(cli_render__shift_lock(result))
    }
    if (
        identical(command, "verify") ||
            inherits(result, "shift_verify_result")
    ) {
        return(cli_render__shift_verify(result))
    }
    if (
        identical(command, "replay") &&
            inherits(result, "shift_replay_result")
    ) {
        return(cli_render__shift_replay(result))
    }
    if (
        identical(command, "prune") ||
            inherits(result, "shift_prune_result")
    ) {
        return(cli_render__dispatch_section(result, "shift:prune"))
    }
    if (identical(command, "list")) {
        return(cli_shift__render_history(result))
    }
    if (identical(command, "summary")) {
        return(cli_shift__render_summary(result))
    }
    if (is.list(result) && !is.data.frame(result) && !is.null(result$batch)) {
        return(cli_shift__render_batch(result))
    }
    if (
        is.data.frame(result) &&
            "method" %in% names(result) &&
            command %in% c("outputs", "diagnostics")
    ) {
        return(cli_shift__render_records(result, command))
    }
    if (identical(command, "run")) {
        disp <- result
        if (is.list(disp) && !is.data.frame(disp) && !is.null(disp$intent)) {
            disp$intent <- cli_render__mask_intent(disp$intent)
        }
        return(cli_render__dispatch_section(disp, "shift:run"))
    }
    if (identical(command, "show")) {
        return(epwshiftr_cli_render_shift_show(result))
    }
    if (identical(command, "config")) {
        return(epwshiftr_cli_render_shift_config(result))
    }
    if (identical(command, "watch")) {
        return(epwshiftr_cli_render_shift_watch(result))
    }
    epwshiftr_cli_render_default(
        result,
        title = cli_render__title("shift", command)
    )
}
# }}}

# Emit a named list of scalar fields as aligned labeled lines via shared
# terminal primitives.
# cli_render__emit_fields {{{
cli_render__emit_fields <- function(values, width = term__width()) {
    for (name in names(values)) {
        val <- values[[name]]
        if (!is.null(shift_ui_state__chr1(val))) {
            cli::cli_verbatim(term__labeled_lines(name, val, width))
        }
    }
    invisible(NULL)
}
# }}}

# Join present, non-empty identity fields from a single-row data.table.
# cli_render__row_identity {{{
cli_render__row_identity <- function(row, fields) {
    present <- intersect(fields, names(row))
    vals <- if (length(present)) {
        unlist(row[, present, with = FALSE], use.names = FALSE)
    } else {
        character()
    }
    paste(shift_ui_state__nonempty(vals), collapse = " / ")
}
# }}}

# Render complete run/batch identities and their exact stores so a history row
# can always be used with show/watch, even when child stores are independent.
# cli_shift__render_history {{{
cli_shift__render_history <- function(rows) {
    cli::cli_h1("Workflow history")
    if (!nrow(rows)) {
        cli::cli_text("No matching saved workflows.")
        return(invisible(NULL))
    }
    width <- term__width()
    for (index in seq_len(nrow(rows))) {
        row <- rows[index]
        values <- list()
        values[[term__title(row$type)]] <- row$id
        values$Status <- paste(
            shift_ui_state__nonempty(c(row$status, row$updated_at)),
            collapse = " \u00b7 "
        )
        plan_id <- cli_render__row_identity(row, c("method", "model"))
        if (nzchar(plan_id)) {
            values$Plan <- plan_id
        }
        values$Store <- row$store
        if (!is.na(row$error)) {
            values$Failure <- row$error
        }
        cli_render__emit_fields(values, width)
        cli::cli_verbatim("")
    }
    total <- shift_stage__coalesce(
        attr(rows, "shift_history_total"),
        nrow(rows)
    )
    if (total > nrow(rows)) {
        cli::cli_text(
            "{total - nrow(rows)} more records; increase --limit or filter --type/--status."
        )
    }
    cli::cli_text(
        "Use shift show/watch with --run or --batch and the row's --store path."
    )
    invisible(NULL)
}
# }}}

# Keep scientific identity, output type, denominators, and missing-file counts
# together in each comparison record. No weather metric implies method ranking.
# cli_shift__render_summary {{{
cli_shift__render_summary <- function(rows) {
    cli::cli_h1("Workflow comparison")
    if (!nrow(rows)) {
        cli::cli_text("No workflow cases to summarize.")
        return(invisible(NULL))
    }
    id_fields <- cli_render__cols(
        "method scale reconstruction model scenario member grid period"
    )
    weather_specs <- list(
        Temp = c("mean_temperature_c", "degC", "temperature_hours"),
        Humidity = c("mean_relative_humidity_pct", "%", "humidity_hours"),
        Wind = c("mean_wind_speed_ms", "m/s", "wind_hours"),
        Solar = c(
            "mean_global_horizontal_radiation_wh_m2",
            "Wh/m2 per hour",
            "radiation_hours"
        )
    )
    width <- term__width()
    for (index in seq_len(nrow(rows))) {
        row <- rows[index]
        output <- shift_ui_state__nonempty(c(
            row$output_type,
            row$weather_years
        ))
        values <- list(
            Plan = cli_render__row_identity(row, id_fields),
            Status = sprintf(
                "%s \u00b7 %d/%d cases complete \u00b7 %d EPW files (%d available)",
                row$status,
                row$completed_cases,
                row$cases,
                row$epw_files,
                row$available_files
            ),
            Output = if (length(output)) {
                paste(output, collapse = " \u00b7 ")
            } else {
                "Not generated"
            },
            Checks = sprintf(
                "%d warnings \u00b7 %d errors",
                row$warnings,
                row$errors
            ),
            Fields = row$field_roles
        )
        if ("weather_hours" %in% names(row)) {
            values$Weather <- sprintf(
                "%d hourly rows \u00b7 %d unreadable files",
                row$weather_hours,
                row$unreadable_files
            )
            for (nm in names(weather_specs)) {
                sp <- weather_specs[[nm]]
                values[[nm]] <- sprintf(
                    "%.2f %s \u00b7 %d valid hours",
                    row[[sp[[1L]]]],
                    sp[[2L]],
                    row[[sp[[3L]]]]
                )
            }
            if (!is.na(row$weather_error)) {
                values$Failure <- row$weather_error
            }
        }
        cli_render__emit_fields(values, width)
        cli::cli_verbatim("")
    }
    invisible(NULL)
}
# }}}

# Keep the default overview bounded and render complete wrapped records only
# when explicitly requested. Debug additionally exposes raw JSON payloads.
# epwshiftr_cli_render_shift_show {{{
epwshiftr_cli_render_shift_show <- function(result) {
    detail <- shift_stage__coalesce(attr(result, "shift_ui_detail"), "normal")
    if (identical(detail, "normal")) {
        return(cli_render__dispatch_section(result, "shift:show"))
    }
    cli::cli_h1("Shift workflow run")
    for (name in cli_render__cols(
        "run cases outputs events diagnostics explain"
    )) {
        cli_shift__render_detail_records(
            result[[name]],
            term__title(name),
            debug = identical(detail, "debug")
        )
    }
    invisible(NULL)
}
# }}}

# Print every row and every selected field without cell or row truncation.
# Vertical records keep long paths, actions and raw payloads readable on small
# terminals while preserving their complete text across wrapped lines.
# cli_shift__render_detail_records {{{
cli_shift__render_detail_records <- function(rows, title, debug = FALSE) {
    rows <- data.table::as.data.table(rows)
    width <- term__width()
    cli::cli_h2(title)
    if (!nrow(rows)) {
        cli::cli_alert_info("No rows.")
        return(invisible(NULL))
    }
    fields <- names(rows)
    if (!debug) {
        fields <- fields[!grepl("_json$", fields)]
    }
    for (index in seq_len(nrow(rows))) {
        cli::cli_h3("{title} {index}/{nrow(rows)}")
        values <- stats::setNames(
            lapply(fields, function(f) {
                paste(
                    term__format_named_cell(rows[[f]][index], f),
                    collapse = ", "
                )
            }),
            term__title(fields)
        )
        cli_render__emit_fields(values, width)
    }
    invisible(NULL)
}
# }}}

# Compact absolute local paths in CLI display summaries while leaving relative
# path hints and placeholder tokens such as "<unbound>" untouched.
# cli_render__display_path {{{
cli_render__display_path <- function(path) {
    val <- state__nonempty_chr1(path, default = NULL)
    if (is.null(val) || !isTRUE(store_is_abs_path(val))) {
        return(path)
    }
    state__coalesce(shift_print__display_path(val), val)
}
# }}}

# Compact absolute bound baseline paths inside `intent$Baseline` (`SITE: PATH; ...`)
# while keeping site labels, relative `epw_hint` values, and `<unbound>` intact.
# cli_render__display_baseline_intent {{{
cli_render__display_baseline_intent <- function(text) {
    val <- state__nonempty_chr1(text, default = NULL)
    if (is.null(val)) {
        return(text)
    }
    parts <- strsplit(val, "; ", fixed = TRUE)[[1L]]
    masked <- vapply(
        parts,
        function(entry) {
            pos <- regexpr(": ", entry, fixed = TRUE)[[1L]]
            if (is.na(pos) || pos < 1L) {
                return(entry)
            }
            prefix <- substr(entry, 1L, pos + 1L)
            loc <- substring(entry, pos + 2L)
            paste0(prefix, cli_render__display_path(loc))
        },
        character(1L)
    )
    paste(masked, collapse = "; ")
}
# }}}

# Compact absolute local paths inside a `Requested workflow` intent list while
# leaving relative hints, `<unbound>` placeholders, and structured results intact.
# cli_render__mask_intent {{{
cli_render__mask_intent <- function(intent) {
    if (!is.list(intent) || is.data.frame(intent)) {
        return(intent)
    }
    out <- as.list(intent)
    if ("Output" %in% names(out)) {
        out$Output <- cli_render__display_path(out$Output)
    }
    if ("Baseline" %in% names(out)) {
        out$Baseline <- cli_render__display_baseline_intent(out$Baseline)
    }
    out
}
# }}}

# epwshiftr_cli_render_shift_config {{{
epwshiftr_cli_render_shift_config <- function(result) {
    if (identical(result$action, "example")) {
        cli::cli_h1("Shift config example")
        summary <- result[intersect(c("status", "output"), names(result))]
        if ("output" %in% names(summary)) {
            summary$output <- cli_render__display_path(summary$output)
        }
        epwshiftr_cli_render_summary(summary, "Summary")
        if (is.na(result$output[[1L]])) {
            json <- jsonlite::toJSON(
                result$config,
                auto_unbox = TRUE,
                pretty = TRUE,
                null = "null"
            )
            for (line in strsplit(json, "\n", fixed = TRUE)[[1L]]) {
                cli::cli_text("{line}")
            }
        }
        return(invisible(NULL))
    }
    if (identical(result$action, "validate")) {
        disp <- result
        if ("config" %in% names(disp)) {
            disp$config <- cli_render__display_path(disp$config)
        }
        if (!is.null(disp$intent)) {
            disp$intent <- cli_render__mask_intent(disp$intent)
        }
        return(cli_render__dispatch_section(disp, "shift:config:validate"))
    }
    epwshiftr_cli_render_default(result, title = "Shift config")
}
# }}}

# Render exported Draft 2020-12 `Spec` summaries and optional JSON preview.
# cli_render__shift_spec {{{
cli_render__shift_spec <- function(result) {
    cli::cli_h1("Workflow specification (Spec)")
    output_path <- attr(result, "cli_output_path", exact = TRUE)
    spec_sha <- tryCatch(
        repro__canonical_sha256(result),
        error = function(e) NA_character_
    )
    summary <- list(
        pipeline = state__nonempty_chr1(result$pipeline, default = "unknown"),
        schema_version = state__nonempty_chr1(
            result$schema_version,
            default = "unknown"
        ),
        spec_sha256 = spec_sha,
        sites = length(result$sites),
        transforms = if (is.list(result$transforms)) {
            length(result$transforms)
        } else {
            0L
        }
    )
    if (!is.null(output_path)) {
        summary$output <- cli_render__display_path(output_path)
    }
    epwshiftr_cli_render_summary(summary, "Summary")
    if (is.null(output_path)) {
        json <- jsonlite::toJSON(
            unclass(result),
            auto_unbox = TRUE,
            pretty = TRUE,
            null = "null"
        )
        for (line in strsplit(json, "\n", fixed = TRUE)[[1L]]) {
            cli::cli_text("{line}")
        }
    }
    invisible(NULL)
}
# }}}

# Render exported Draft 2020-12 `Lock` provenance summaries.
# cli_render__shift_lock {{{
cli_render__shift_lock <- function(result) {
    cli::cli_h1("Workflow provenance lock (Lock)")
    output_path <- attr(result, "cli_output_path", exact = TRUE)
    spec_output_path <- attr(result, "cli_spec_output_path", exact = TRUE)
    summary <- list(
        pipeline = state__nonempty_chr1(result$pipeline, default = "unknown"),
        schema_version = state__nonempty_chr1(
            result$schema_version,
            default = "unknown"
        ),
        spec_sha256 = state__nonempty_chr1(
            result$spec_sha256,
            default = NA_character_
        ),
        outputs = if (is.list(result$outputs)) length(result$outputs) else 0L,
        baselines = if (
            is.list(result$inputs) && is.list(result$inputs$baseline_epws)
        ) {
            length(result$inputs$baseline_epws)
        } else {
            0L
        },
        cmip6_files = if (
            is.list(result$inputs) && is.list(result$inputs$cmip6_files)
        ) {
            length(result$inputs$cmip6_files)
        } else {
            0L
        }
    )
    if (!is.null(output_path)) {
        summary$output <- cli_render__display_path(output_path)
    }
    if (!is.null(spec_output_path)) {
        summary$spec_output <- cli_render__display_path(spec_output_path)
    }
    epwshiftr_cli_render_summary(summary, "Summary")
    invisible(NULL)
}
# }}}

# Render offline `shift_verify_result` integrity verification tables.
# cli_render__shift_verify {{{
cli_render__shift_verify <- function(result) {
    cli::cli_h1("Workflow lock verification")
    all_valid <- isTRUE(attr(result, "all_valid", exact = TRUE))
    n_total <- nrow(result)
    n_ok <- if (n_total > 0L && "status" %in% names(result)) {
        sum(result[["status"]] == "ok")
    } else {
        0L
    }
    pipeline <- state__chr1(
        attr(result, "pipeline", exact = TRUE),
        default = "unknown"
    )
    summary <- list(
        pipeline = pipeline,
        status = if (all_valid) "valid" else "failed",
        outputs = sprintf("%d/%d valid", n_ok, n_total),
        lock_sha256 = state__chr1(attr(result, "lock_sha256", exact = TRUE)),
        spec_sha256 = state__chr1(attr(result, "spec_sha256", exact = TRUE))
    )
    epwshiftr_cli_render_summary(summary, "Summary")
    if (!n_total) {
        epwshiftr_cli_render_table(
            result,
            title = "Outputs",
            show_types = FALSE
        )
        return(invisible(NULL))
    }
    max_rows <- 20L
    tbl <- repro_verify__display_table(
        result,
        max_rows = max_rows,
        pipeline = pipeline
    )
    epwshiftr_cli_render_table(
        tbl$disp,
        title = "Outputs",
        max_rows = max_rows,
        show_types = FALSE,
        total_rows = n_total,
        column_max_widths = c(product_id = tbl$pid_max_w)
    )
    if (all(c("status", "message") %in% names(result))) {
        msgs <- as.character(result[["message"]])
        bad <- which(
            as.character(result[["status"]]) != "ok" &
                !is.na(msgs) &
                nzchar(trimws(msgs))
        )
        if (length(bad)) {
            cli::cli_h2("Details")
            max_show <- 10L
            shown <- bad[seq_len(min(length(bad), max_show))]
            for (i in shown) {
                lbl <- state__chr1(tbl$all_disp_pids[[i]], default = "?")
                msg_i <- msgs[[i]]
                cli::cli_bullets(c("x" = "{lbl}: {msg_i}"))
            }
            if (length(bad) > max_show) {
                n_more <- length(bad) - max_show
                cli::cli_bullets(c(
                    "i" = "... and {n_more} more failing output(s)."
                ))
            }
        }
    }
    invisible(NULL)
}
# }}}

# Render `shift_replay_result` 3-tier classification and drift attribution tables.
# cli_render__shift_replay {{{
cli_render__shift_replay <- function(result) {
    cli::cli_h1("Workflow replay")
    all_bit <- isTRUE(attr(result, "all_bit_exact", exact = TRUE))
    all_eq <- isTRUE(attr(result, "all_equivalent", exact = TRUE))
    n_total <- nrow(result)
    n_eq <- if (n_total > 0L && "classification" %in% names(result)) {
        sum(
            result[["classification"]] %in%
                c("bit_exact", "numerically_equivalent")
        )
    } else {
        0L
    }
    pipeline <- state__chr1(
        attr(result, "pipeline", exact = TRUE),
        default = "unknown"
    )
    new_lock_path <- state__chr1(attr(result, "new_lock_path", exact = TRUE))
    summary <- list(
        mode = state__chr1(
            attr(result, "mode", exact = TRUE),
            default = "unknown"
        ),
        pipeline = pipeline,
        status = if (all_bit) {
            "bit_exact"
        } else if (all_eq) {
            "numerically_equivalent"
        } else {
            "drifted"
        },
        outputs = sprintf("%d/%d equivalent", n_eq, n_total),
        original_lock_sha256 = state__chr1(attr(
            result,
            "original_lock_sha256",
            exact = TRUE
        )),
        new_lock_sha256 = state__chr1(attr(
            result,
            "new_lock_sha256",
            exact = TRUE
        )),
        spec_sha256 = state__chr1(attr(result, "spec_sha256", exact = TRUE))
    )
    if (!is.na(new_lock_path) && nzchar(new_lock_path)) {
        summary$lock_file <- cli_render__display_path(new_lock_path)
    }
    epwshiftr_cli_render_summary(summary, "Summary")
    if (!n_total) {
        epwshiftr_cli_render_table(
            result,
            title = "Outputs",
            show_types = FALSE
        )
        return(invisible(NULL))
    }
    max_rows <- 20L
    tbl <- repro_replay__display_table(
        result,
        max_rows = max_rows,
        pipeline = pipeline,
        details_all_rows = TRUE
    )
    epwshiftr_cli_render_table(
        tbl$disp,
        title = "Outputs",
        max_rows = max_rows,
        show_types = FALSE,
        total_rows = n_total,
        column_max_widths = c(product_id = tbl$pid_max_w)
    )
    if (length(tbl$details)) {
        cli::cli_h2("Details")
        max_show <- 10L
        shown_d <- tbl$details[seq_len(min(length(tbl$details), max_show))]
        for (line in shown_d) {
            cli::cli_bullets(c("*" = "{line}"))
        }
        if (length(tbl$details) > max_show) {
            n_more <- length(tbl$details) - max_show
            cli::cli_bullets(c(
                "i" = "... and {n_more} more output detail(s)."
            ))
        }
    }
    invisible(NULL)
}
# }}}

# Render CLI watch snapshots with the same pure dashboard view builder as the
# foreground R reporter, then append terminal artifacts when they exist.
# epwshiftr_cli_render_shift_watch {{{
epwshiftr_cli_render_shift_watch <- function(
    result,
    detail = shift_stage__coalesce(attr(result, "shift_ui_detail"), "normal")
) {
    if (!is.null(result$batch)) {
        return(cli_shift__render_batch(result, detail = detail))
    }
    cli::cli_h1("Shift activity")
    view <- shift_ui_view__ui_table_view(
        row = result$run,
        cases = result$cases,
        events = shift_stage__coalesce(
            attr(result, "shift_ui_events"),
            result$events
        ),
        width = term__width(),
        detail = detail,
        outputs = result$outputs,
        diagnostics = result$diagnostics,
        ui_state = attr(result, "shift_ui_state")
    )
    term__print_view(view, include_tables = TRUE)
    cli_render__dispatch_section(result, "shift:watch")
}
# }}}

# epwshiftr_cli_render_morph {{{
epwshiftr_cli_render_morph <- function(result, command) {
    if (identical(command, "transforms")) {
        cli::cli_h1("Weather transformations")
        for (index in seq_len(nrow(result))) {
            row <- result[index]
            identity <- paste(
                row$scale,
                row$method,
                if (!is.na(row$reconstruction)) row$reconstruction else ""
            )
            cli::cli_text("{trimws(identity)} [{row$status}]")
            cli::cli_text("  {row$label}")
            cli::cli_text("  {row$evidence} \u00b7 {row$output_type}")
        }
        cli::cli_alert_info(
            "Use morph describe --scale SCALE --method METHOD for inputs, options, and field roles."
        )
        return(invisible(NULL))
    }
    if (identical(command, "describe")) {
        cli::cli_h1("Weather transformation")
        method_fields <- cli_render__cols(
            "method label scale status evidence references reconstruction reconstruction_choices output_type stochastic_variables validation"
        )
        epwshiftr_cli_render_summary(
            result[intersect(method_fields, names(result))],
            "Method"
        )
        cli_morph__render_inputs(result$required_inputs, "Required inputs")
        cli_morph__render_inputs(result$optional_inputs, "Optional inputs")
        cli::cli_h2("Options")
        width <- term__width()
        for (index in seq_len(nrow(result$options))) {
            row <- result$options[index]
            cli::cli_verbatim(term__prefixed_lines(
                "  ",
                sprintf(
                    "%s (%s): default %s; selected %s",
                    row$option,
                    row$type,
                    row$default,
                    row$value
                ),
                width
            ))
        }
        epwshiftr_cli_render_summary(result$field_roles, "EPW field roles")
        return(invisible(NULL))
    }
    if (
        identical(command, "run") && is.list(result) && !is.data.frame(result)
    ) {
        return(cli_render__dispatch_section(result, "morph:run"))
    }
    if (cli_render__dispatch_table(result, "morph", command)) {
        return(invisible(NULL))
    }
    epwshiftr_cli_render_table(
        result,
        title = cli_render__title("morph", command)
    )
}
# }}}

# Render AND/OR variable alternatives explicitly; the generic named-list
# renderer cannot display the unnamed vectors inside input contracts.
# cli_morph__render_inputs {{{
cli_morph__render_inputs <- function(inputs, title) {
    cli::cli_h2(title)
    if (!length(inputs)) {
        cli::cli_text("None.")
        return(invisible(NULL))
    }
    width <- term__width()
    for (role in names(inputs)) {
        input <- inputs[[role]]
        items <- sprintf(
            "%s: %s; frequency %s",
            role,
            paste(input$representations, collapse = " / "),
            paste(input$frequencies, collapse = " / ")
        )
        if (length(input$variable_sets)) {
            alts <- vapply(
                input$variable_sets,
                function(vars) paste0("(", paste(vars, collapse = " + "), ")"),
                character(1L)
            )
            items <- c(
                items,
                paste("Variables:", paste(alts, collapse = " OR "))
            )
        }
        if (length(input$variable_frequencies)) {
            vf <- vapply(
                input$variable_frequencies,
                paste,
                character(1L),
                collapse = "/"
            )
            items <- c(
                items,
                paste(
                    "Variable frequencies:",
                    paste(
                        names(input$variable_frequencies),
                        vf,
                        sep = "=",
                        collapse = ", "
                    )
                )
            )
        }
        if (length(input$calendars)) {
            items <- c(
                items,
                paste("Calendars:", paste(input$calendars, collapse = ", "))
            )
        }
        for (item in items) {
            cli::cli_verbatim(term__prefixed_lines(
                "  ",
                item,
                width
            ))
        }
    }
    invisible(NULL)
}
# }}}

# Keep one batch rendering contract for run receipts, show, status, and watch.
# Status-only results use their available summary without requiring case data.
# cli_shift__render_batch {{{
cli_shift__render_batch <- function(
    result,
    detail = shift_stage__coalesce(attr(result, "shift_ui_detail"), "normal")
) {
    if (!is.null(result$intent)) {
        epwshiftr_cli_render_summary(
            cli_render__mask_intent(result$intent),
            "Requested workflow"
        )
    }
    if (all(c("cases", "outputs", "diagnostics") %in% names(result))) {
        term__print_view(
            shift_batch_ui__view(result, detail = detail),
            include_tables = !identical(detail, "normal")
        )
    } else {
        epwshiftr_cli_render_summary(
            as.list(result$batch[1L]),
            "Future EPW Batch"
        )
        epwshiftr_cli_render_table(
            result$children,
            "Children",
            cli_render__cols("method model scale status run_id")
        )
    }
    if (!is.null(result$outputs) && nrow(result$outputs)) {
        cli_shift__render_records(result$outputs, "outputs")
    }
    if (!identical(detail, "normal") && !is.null(result$explain)) {
        epwshiftr_cli_render_table(result$explain, "Plan details")
    }
    epwshiftr_cli_render_table(
        result$next_steps,
        "Next steps",
        c("step", "command"),
        show_types = FALSE
    )
    invisible(NULL)
}
# }}}

# Keep batch output and diagnostic identities attached to their payloads.
# Wrapped records preserve full paths and actionable messages on narrow TTYs.
# cli_shift__render_records {{{
cli_shift__render_records <- function(rows, command) {
    width <- term__width()
    id_fields <- cli_render__cols(
        "method scale reconstruction model member experiment_id period"
    )
    payload_fields <- cli_render__cols(
        if (identical(command, "outputs")) {
            "output_type weather_year export_path path"
        } else {
            "severity code message action"
        }
    )
    cli::cli_h2(term__title(command))
    for (index in seq_len(nrow(rows))) {
        row <- rows[index]
        cli::cli_verbatim(term__wrap_lines(
            cli_render__row_identity(row, id_fields),
            width
        ))
        present <- intersect(payload_fields, names(row))
        values <- stats::setNames(
            lapply(present, function(f) as.character(row[[f]])),
            term__title(present)
        )
        cli_render__emit_fields(values, width)
    }
    invisible(NULL)
}
# }}}

# }}}

# Generic CLI object renderers & terminal-primitive facades {{{

# epwshiftr_cli_render_default {{{
epwshiftr_cli_render_default <- function(result, title = NULL) {
    if (is.data.frame(result)) {
        return(epwshiftr_cli_render_table(result, title = title))
    }
    if (is.list(result)) {
        return(epwshiftr_cli_render_named_list(result, title = title))
    }
    if (!is.null(title)) {
        cli::cli_h2(title)
    }
    value <- term__format_cell(result)
    cli::cli_text("{value}")
    invisible(NULL)
}
# }}}

# epwshiftr_cli_render_named_list {{{
epwshiftr_cli_render_named_list <- function(result, title = NULL) {
    if (!is.null(title) && nzchar(trimws(title))) {
        cli::cli_h1(trimws(title))
    }
    if (!length(result)) {
        cli::cli_alert_info("No values.")
        return(invisible(NULL))
    }
    nms <- shift_stage__coalesce(names(result), rep("", length(result)))
    scalar <- vapply(result, term__is_scalar, logical(1L))
    if (any(scalar)) {
        epwshiftr_cli_render_summary(result[scalar], "Values")
    }
    for (i in which(!scalar)) {
        subtitle <- if (nzchar(nms[[i]])) term__title(nms[[i]])
        epwshiftr_cli_render_default(result[[i]], title = subtitle)
    }
    invisible(NULL)
}
# }}}

# epwshiftr_cli_render_summary {{{
epwshiftr_cli_render_summary <- function(x, title = "Summary") {
    if (is.null(x)) {
        return(invisible(NULL))
    }
    if (is.data.frame(x)) {
        if (!nrow(x)) {
            cli::cli_h2(title)
            cli::cli_alert_info("No rows.")
            return(invisible(NULL))
        }
        if (nrow(x) > 1L) {
            return(epwshiftr_cli_render_table(x, title = title))
        }
        x <- as.list(x[1L, , drop = FALSE])
    }
    if (!is.list(x)) {
        x <- list(value = x)
    }
    cli::cli_h2(title)
    for (name in names(x)) {
        label <- term__title(name)
        value <- paste(
            term__format_named_cell(x[[name]], name),
            collapse = ", "
        )
        cli::cli_text("{label}: {value}")
    }
    invisible(NULL)
}
# }}}

# Render a CLI table via the shared terminal-primitives boxed table engine.
# epwshiftr_cli_render_table {{{
epwshiftr_cli_render_table <- function(
    x,
    title = NULL,
    columns = NULL,
    max_rows = 20L,
    show_types = TRUE,
    more_hint = "use --json for full output.",
    hidden_hint = "Use --json for full output.",
    total_rows = NULL,
    column_max_widths = NULL
) {
    term__render_table(
        x,
        title = title,
        columns = columns,
        max_rows = max_rows,
        show_types = show_types,
        more_hint = more_hint,
        hidden_hint = hidden_hint,
        total_rows = total_rows,
        column_max_widths = column_max_widths
    )
}
# }}}

# Forward CLI cell/title helpers to R/terminal-primitives.R.
# epwshiftr_cli_format_named_cell {{{
epwshiftr_cli_format_named_cell <- function(x, name) {
    term__format_named_cell(x, name)
}
# }}}

# epwshiftr_cli_format_cell {{{
epwshiftr_cli_format_cell <- function(x) {
    term__format_cell(x)
}
# }}}

# epwshiftr_cli_title {{{
epwshiftr_cli_title <- function(x) {
    term__title(x)
}
# }}}

# }}}

# vim: fdm=marker :
