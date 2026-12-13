#' @include shift-stage.R shift-ui-state.R terminal-primitives.R shift-ui-views.R
NULL

# S7 console print() methods, stage receipt printers, and actionable failure
# aborts for Shift objects. Consumes R/terminal-primitives.R and
# R/shift-ui-views.R strictly downward with zero dependency on R/cli-render.R.

# Console Receipts & Stage Print Helpers {{{

# Validate optional print(..., n, width, verbose) arguments.
# shift_print__print_options {{{
shift_print__print_options <- function(dots, default_n = 10L) {
    if (is.null(names(dots))) {
        names(dots) <- rep("", length(dots))
    }
    unknown <- setdiff(names(dots), c("n", "width", "verbose"))
    unknown <- unknown[nzchar(unknown)]
    if (any(!nzchar(names(dots))) || length(unknown)) {
        sup <- c(names(dots)[!nzchar(names(dots))], unknown)
        sup[!nzchar(sup)] <- "<unnamed>"
        cli::cli_abort(
            "Unsupported print argument(s): {paste(sup, collapse = ', ')}."
        )
    }
    n <- if ("n" %in% names(dots)) dots$n else default_n
    if (is.null(n)) {
        n <- Inf
    }
    checkmate::assert_number(n, lower = 1, finite = FALSE)
    if (!is.infinite(n)) {
        n <- as.integer(n)
    }
    w <- dots$width
    checkmate::assert_integerish(w, lower = 40L, len = 1L, null.ok = TRUE)
    v <- shift_stage__coalesce(dots$verbose, FALSE)
    checkmate::assert_flag(v)
    list(n = n, width = if (is.null(w)) NULL else as.integer(w), verbose = v)
}
# }}}

# Format a scalar timestamp in the local timezone for receipt summaries.
# shift_print__print_time {{{
shift_print__print_time <- function(x) {
    if (is.null(x) || !length(x) || is.na(x[[1L]])) {
        return(NULL)
    }
    if (inherits(x[[1L]], "POSIXt")) {
        format(x[[1L]], tz = Sys.timezone(), usetz = TRUE)
    } else {
        as.character(x[[1L]])
    }
}
# }}}

# Sum a numeric column if present in a data.table, defaulting to 0.
# shift_print__col_sum {{{
shift_print__col_sum <- function(dt, col) {
    if (col %in% names(dt)) sum(dt[[col]], na.rm = TRUE) else 0
}
# }}}

# Return cached table rows when available, otherwise read lazily from store.
# shift_print__cached_or_store {{{
shift_print__cached_or_store <- function(x, cached, reader) {
    rows <- if (is.data.frame(cached)) {
        data.table::as.data.table(cached)
    } else {
        data.table::data.table()
    }
    if (nrow(rows)) {
        return(list(data = rows, error = NULL))
    }
    opened <- tryCatch(shift_inspect__store(x), error = identity)
    if (inherits(opened, "condition")) {
        return(list(
            data = data.table::data.table(),
            error = conditionMessage(opened)
        ))
    }
    on.exit(try(opened$close(), silent = TRUE), add = TRUE)
    val <- tryCatch(reader(opened), error = identity)
    if (inherits(val, "condition")) {
        return(list(
            data = data.table::data.table(),
            error = conditionMessage(val)
        ))
    }
    list(data = data.table::as.data.table(val), error = NULL)
}
# }}}

# Render a bounded section table through the shared terminal table primitive.
# shift_print__print_table {{{
shift_print__print_table <- function(
    x,
    title,
    columns,
    n = 10L,
    total_rows = NULL,
    empty = "No rows.",
    more_hint = "use the corresponding shift_*() inspector for all rows.",
    hidden_hint = "Use the corresponding shift_*() inspector for all columns."
) {
    checkmate::assert_string(title, min.chars = 1L)
    x <- data.table::as.data.table(shift_stage__coalesce(
        x,
        data.table::data.table()
    ))
    if (is.null(total_rows)) {
        total_rows <- nrow(x)
    }
    cli::cli_rule(title)
    if (!nrow(x)) {
        cli::cli_alert_info(empty)
        return(invisible(NULL))
    }
    shown <- if (is.infinite(n)) x else utils::head(x, n)
    term__render_table(
        shown,
        columns = columns,
        max_rows = if (is.infinite(n)) nrow(shown) else n,
        show_types = FALSE,
        more_hint = more_hint,
        hidden_hint = hidden_hint,
        total_rows = as.integer(total_rows)
    )
    invisible(NULL)
}
# }}}

# Print the double-rule title and leading status/fact bullets for a stage.
# shift_print__print_stage_intro {{{
shift_print__print_stage_intro <- function(x, title, facts = list()) {
    esg__print_header(title)
    esg__print_facts(c(
        list(
            "Status" = tryCatch(shift_status(x), error = function(e) "unknown")
        ),
        facts
    ))
    invisible(NULL)
}
# }}}

# Print optional verbose workflow identifiers and diagnostic counts footer.
# shift_print__print_workflow {{{
shift_print__print_workflow <- function(x, verbose = FALSE) {
    ids <- shift_inspect__ids(x)
    diags <- shift_diagnostics(x)
    if (isTRUE(verbose)) {
        cli::cli_rule("Workflow")
        esg__print_facts(list(
            "Status" = tryCatch(shift_status(x), error = function(e) "unknown"),
            "Store" = shift_print__display_path(x@store_path),
            "Query ID" = ids$query_id,
            "Run ID" = ids$run_id,
            "Step ID" = ids$step_id
        ))
    }
    if (nrow(diags)) {
        cnt <- table(diags$severity)
        cli::cli_rule("Diagnostics")
        esg__print_facts(list(
            "Counts" = paste(
                sprintf("%s %s", cnt, names(cnt)),
                collapse = " \u00b7 "
            )
        ))
    }
    invisible(NULL)
}
# }}}

# Print a warning notice when persisted store inspection fails during print().
# shift_print__print_store_notice {{{
shift_print__print_store_notice <- function(error) {
    if (!is.null(error) && nzchar(error)) {
        cli::cli_rule("Diagnostics")
        cli::cli_alert_warning("Persisted preview unavailable: {error}")
    }
    invisible(NULL)
}
# }}}

# Format an EPW path or object as basename or normalized full path.
# shift_print__format_epw {{{
shift_print__format_epw <- function(epw, full = FALSE) {
    if (is.null(epw)) {
        return(NULL)
    }
    path <- if (is.character(epw) && length(epw) == 1L) {
        epw
    } else {
        tryCatch(epw_file_coerce(epw)$path(), error = function(e) NULL)
    }
    if (is.null(path)) {
        return(class(epw)[[1L]])
    }
    if (isTRUE(full)) {
        normalizePath(path.expand(path), winslash = "/", mustWork = FALSE)
    } else {
        basename(path)
    }
}
# }}}

# Compose a standard stage receipt: header, facts, table, store notice, footer.
# shift_print__print_stage_receipt {{{
shift_print__print_stage_receipt <- function(
    x,
    title,
    facts,
    table,
    table_title,
    columns,
    n,
    empty,
    more_hint,
    error = NULL,
    verbose = FALSE,
    before_table = NULL
) {
    shift_print__print_stage_intro(x, title, facts)
    if (is.function(before_table)) {
        before_table()
    }
    shift_print__print_table(
        table,
        table_title,
        columns,
        n = n,
        empty = empty,
        more_hint = more_hint
    )
    shift_print__print_store_notice(error)
    shift_print__print_workflow(x, verbose = verbose)
    invisible(x)
}
# }}}

# Print a ShiftFiles catalog receipt with bounded file preview.
# shift_print__print_files {{{
shift_print__print_files <- function(
    x,
    n = 10L,
    width = NULL,
    verbose = FALSE
) {
    ids <- shift_inspect__ids(x)
    fields <- unique(shift_ui_state__nonempty(x@meta$result_fields))
    req <- shift_stage__root(x)
    fmt_f <- function(f, empty) {
        if (length(f)) cli::format_inline("{length(f)} | [ {f} ]") else empty
    }
    store <- tryCatch(shift_inspect__store(x), error = identity)
    unavail <- inherits(store, "condition")
    if (!unavail) {
        on.exit(try(store$close(), silent = TRUE), add = TRUE)
        sm <- shift_inspect__file_catalog_summary(store, ids$query_id)
        sm <- if (nrow(sm)) {
            sm[1L]
        } else {
            data.table::data.table(file_count = 0L, total_size = 0)
        }
        runs <- shift_inspect__query_run(store, ids$query_id)
        run <- if (nrow(runs)) runs[1L] else data.table::data.table()
        file_count <- as.integer(sm$file_count[[1L]])
        if (!length(fields)) {
            fields <- names(shift_inspect__file_catalog_preview(
                store,
                ids$query_id,
                n = 1L
            ))
        }
        facts <- list(
            "Index Node" = if (nrow(run)) run$index_node[[1L]],
            "Collected at" = if (nrow(run)) {
                shift_print__print_time(run$created_at)
            },
            "Result count" = format(
                file_count,
                big.mark = ",",
                scientific = FALSE
            ),
            "Total size" = format_size_units(sm$total_size[[1L]]),
            "Fields" = fmt_f(fields, "0")
        )
    } else {
        facts <- list(
            "Index Node" = if (!is.null(req)) {
                shift_stage__coalesce(req@meta$options$index_node, "auto")
            } else {
                "unavailable"
            },
            "Result count" = shift_stage__coalesce(
                x@meta$file_count,
                "unavailable"
            ),
            "Fields" = fmt_f(fields, "unavailable")
        )
    }
    esg__print_header("ESGF Query Result [File]")
    esg__print_facts(facts)
    if (!is.null(req)) {
        esg__print_parameters(shift_resolve__as_query(req)$state()$parameter)
    }
    if (unavail) {
        cli::cli_rule("Files")
        cli::cli_alert_info(
            "Cached File rows are not available on this handle."
        )
        shift_print__print_store_notice(conditionMessage(store))
    } else {
        preview <- if (file_count < 1L) {
            data.table::data.table()
        } else {
            shift_inspect__file_catalog_preview(store, ids$query_id, n = n)
        }
        shift_print__print_table(
            preview,
            "Files",
            columns = c(
                "source_id",
                "experiment_id",
                "variable_id",
                "variant_label",
                "grid_label",
                "table_id",
                "datetime_start",
                "datetime_end",
                "size",
                "filename",
                "data_node"
            ),
            n = n,
            total_rows = file_count,
            empty = "No matching file records. Review the ESGF query constraints and collect again.",
            more_hint = "use `shift_inspect(..., \"files\")` for all records.",
            hidden_hint = "Use `shift_inspect(..., \"files\")` for all columns."
        )
    }
    shift_print__print_workflow(x, verbose = verbose)
    invisible(x)
}
# }}}

# Print a ShiftPlan receipt with expected cases and optional discovery detail.
# shift_print__print_plan {{{
shift_print__print_plan <- function(x, n = 10L, width = NULL, verbose = FALSE) {
    f <- shift_ui_state__plan_fields(x)
    cparts <- shift_ui_state__nonempty(c(
        shift_print__display_values(f$model),
        shift_print__display_values(f$scenarios)
    ))
    cases <- data.table::copy(data.table::as.data.table(f$expected_cases))
    if ("years" %in% names(cases)) {
        data.table::set(
            cases,
            j = "years",
            value = vapply(
                cases$years,
                shift_print__format_years,
                character(1L)
            )
        )
    }
    shift_print__print_stage_receipt(
        x,
        title = "Future EPW Plan",
        facts = list(
            "Climate" = paste(cparts, collapse = " \u00b7 "),
            "Periods" = shift_print__format_periods(f$meta$periods),
            "Transform" = f$transform@label,
            "Reference" = shift_print__format_reference(
                f$meta$reference,
                f$meta$recipe
            ),
            "Observed reference" = shift_print__format_reference(
                f$meta$observed_reference
            ),
            "Selection" = shift_ui_view__format_selection(
                f$member,
                f$grid,
                f$table
            ),
            "Expected outputs" = nrow(cases),
            "Output directory" = shift_print__display_path(
                f$meta$epw$export_dir
            )
        ),
        before_table = if (isTRUE(verbose)) {
            function() {
                cli::cli_rule("Discovery")
                esg__print_facts(list(
                    "Frequency" = shift_print__format_cmip6_frequencies(
                        f$frequency
                    ),
                    "Table" = shift_print__format_cmip6_tables(f$table),
                    "Index nodes" = shift_print__display_values(
                        f$nodes,
                        max = Inf
                    ),
                    "Download" = f$control@download,
                    "Remote refresh" = f$control@refresh,
                    "Partial outputs" = f$control@allow_partial,
                    "Output layout" = f$control@output_layout
                ))
            }
        },
        table = cases,
        table_title = "Expected outputs",
        columns = c(
            "source_id",
            "experiment_id",
            "variant_label",
            "grid_label",
            "period",
            "years",
            "status",
            "missing_reason"
        ),
        n = n,
        empty = "No expected output cases.",
        more_hint = "use `shift_inspect(..., \"cases\")` for all expected cases.",
        verbose = verbose
    )
}
# }}}

# Print a ShiftDownload receipt summarizing transfer totals and task rows.
# shift_print__print_download {{{
shift_print__print_download <- function(
    x,
    n = 10L,
    width = NULL,
    verbose = FALSE
) {
    ids <- shift_inspect__ids(x)
    read <- shift_print__cached_or_store(x, x@meta$session, function(store) {
        if (is.null(ids$session_id) || is.na(ids$session_id)) {
            return(data.table::data.table())
        }
        store$download_status(session_id = ids$session_id)
    })
    tasks <- read$data
    has_st <- nrow(tasks) && "status" %in% names(tasks)
    cnts <- if (has_st) table(tasks$status) else integer()
    done <- if (has_st) {
        sum(tasks$status %in% c("done", "skipped", "verified"))
    } else {
        0L
    }
    b_done <- shift_print__col_sum(tasks, "bytes_done")
    b_tot <- shift_print__col_sum(tasks, "size")
    task_str <- if (nrow(tasks)) {
        sfx <- if (length(cnts)) {
            paste0(
                " \u00b7 ",
                paste(
                    sprintf("%s %d", names(cnts), cnts),
                    collapse = " \u00b7 "
                )
            )
        } else {
            ""
        }
        sprintf("%d/%d complete%s", done, nrow(tasks), sfx)
    } else {
        "none"
    }
    shift_print__print_stage_receipt(
        x,
        title = "CMIP6 Download",
        facts = list(
            "Session" = ids$session_id,
            "Tasks" = task_str,
            "Transfer" = if (b_tot > 0) {
                sprintf(
                    "%s / %s",
                    format_size_units(b_done),
                    format_size_units(b_tot)
                )
            }
        ),
        table = tasks,
        table_title = "Tasks",
        columns = c(
            "status",
            "filename",
            "bytes_done",
            "size",
            "speed_bps",
            "eta_seconds",
            "data_node",
            "attempts",
            "last_error"
        ),
        n = n,
        empty = "No download tasks are registered.",
        more_hint = "use `shift_data()` or the Downloader inspectors for all tasks.",
        error = read$error,
        verbose = verbose
    )
}
# }}}

# Print a ShiftClimate extraction coverage receipt.
# shift_print__print_climate {{{
shift_print__print_climate <- function(
    x,
    n = 10L,
    width = NULL,
    verbose = FALSE
) {
    read <- if (identical(x@meta$storage, "subset_blocks")) {
        cov_dt <- tryCatch(
            shift_inspect__subset_coverage(x),
            error = identity
        )
        if (inherits(cov_dt, "condition")) {
            list(
                data = data.table::data.table(),
                error = conditionMessage(cov_dt)
            )
        } else {
            list(data = cov_dt, error = NULL)
        }
    } else {
        shift_print__cached_or_store(x, x@meta$coverage, function(store) {
            store$coverage(plan_id = shift_inspect__ids(x)$plan_id)
        })
    }
    cov <- read$data
    site <- tryCatch(shift_inspect__target(x), error = function(e) NULL)
    site_display <- if (!is.null(site)) {
        shift_stage__coalesce(site@label, site@id)
    } else if (S7::S7_inherits(x@meta$site, ShiftSites)) {
        shift_print__display_values(names(x@meta$site))
    } else if (is.list(x@meta$sites) && length(x@meta$sites)) {
        shift_print__display_values(vapply(
            x@meta$sites,
            function(s) s@id,
            character(1L)
        ))
    } else {
        NULL
    }
    done <- if (nrow(cov) && "complete" %in% names(cov)) {
        sum(cov$complete %in% TRUE)
    } else {
        0L
    }
    n_rows <- shift_print__col_sum(cov, "output_rows")
    preview_cols <- if (identical(x@meta$storage, "subset_blocks")) {
        c(
            "source_id",
            "site_id",
            "complete",
            "status",
            "acquisition_method",
            "gap_kind",
            "retry_after",
            "experiment_id",
            "variable_id",
            "variant_label",
            "grid_label",
            "error"
        )
    } else {
        c(
            "complete",
            "status",
            "experiment_id",
            "variable_id",
            "variant_label",
            "grid_label",
            "time_start",
            "time_stop",
            "output_time_count",
            "output_rows",
            "last_error"
        )
    }
    shift_print__print_stage_receipt(
        x,
        title = "Extracted Climate",
        facts = list(
            "Site" = site_display,
            "Periods" = shift_print__format_periods(x@meta$periods),
            "Coverage" = sprintf("%d/%d complete", done, nrow(cov)),
            "Variables" = if ("variable_id" %in% names(cov)) {
                shift_print__display_values(unique(cov$variable_id))
            },
            "Rows" = if (n_rows > 0) {
                format(n_rows, big.mark = ",", scientific = FALSE)
            }
        ),
        table = cov,
        table_title = "Coverage",
        columns = preview_cols,
        n = n,
        empty = "No extraction coverage is available.",
        more_hint = "use `shift_inspect(..., \"coverage\")` for all extraction plans.",
        error = read$error,
        verbose = verbose
    )
}
# }}}

# Print a ShiftMorphed stage receipt with transform metadata and result rows.
# shift_print__print_morphed {{{
shift_print__print_morphed <- function(
    x,
    n = 10L,
    width = NULL,
    verbose = FALSE
) {
    recipe <- x@meta$recipe
    transform <- x@meta$transform
    read <- shift_print__cached_or_store(x, x@meta$results, function(store) {
        shift_inspect__morph_result_rows(store, shift_inspect__ids(x)$morph_id)
    })
    if (!nrow(read$data)) {
        plan <- data.table::as.data.table(shift_stage__coalesce(
            x@meta$plan,
            data.table::data.table()
        ))
        if (nrow(plan)) read$data <- plan
    }
    rows <- read$data
    t_label <- if (S7::S7_inherits(transform, WeatherTransformSpec)) {
        transform@label
    } else {
        shift_print__format_morph_method(
            shift_stage__coalesce(recipe$name, recipe$backend),
            recipe,
            missing_original_morphing_profile = "legacy"
        )
    }
    shift_print__print_stage_receipt(
        x,
        title = "Morphed EPW",
        facts = list(
            "Transform" = t_label,
            "Reference" = shift_print__format_reference(
                shift_stage__coalesce(x@meta$reference_spec, x@meta$reference),
                recipe
            ),
            "Cases" = if ("case_id" %in% names(rows)) {
                data.table::uniqueN(rows$case_id)
            } else {
                nrow(rows)
            },
            "Results" = nrow(rows)
        ),
        table = rows,
        table_title = "Morph results",
        columns = c(
            "case_id",
            "source_id",
            "experiment_id",
            "variant_label",
            "period",
            "status",
            "row_count",
            "output_path",
            "last_error"
        ),
        n = n,
        empty = "No morph results are available.",
        more_hint = "use `shift_data()` for complete morph data.",
        error = read$error,
        verbose = verbose
    )
}
# }}}

# Print a ShiftOutputs stage receipt listing exported EPW files.
# shift_print__print_outputs_stage {{{
shift_print__print_outputs_stage <- function(
    x,
    n = 10L,
    width = NULL,
    verbose = FALSE
) {
    read <- shift_print__cached_or_store(x, x@meta$outputs, function(store) {
        shift_inspect__epw_output_rows(store, shift_inspect__ids(x)$morph_id)
    })
    outs <- read$data
    pcols <- intersect(c("export_path", "path", "output_path"), names(outs))
    existing <- if (length(pcols) && nrow(outs)) {
        length(shift_ui_state__nonempty(outs[[pcols[[1L]]]]))
    } else {
        0L
    }
    shift_print__print_stage_receipt(
        x,
        title = "EPW Outputs",
        facts = list(
            "Outputs" = sprintf(
                "%d registered \u00b7 %d path%s",
                nrow(outs),
                existing,
                if (existing == 1L) "" else "s"
            ),
            "Export directory" = if (!is.null(x@meta$export_dir)) {
                shift_print__display_path(x@meta$export_dir)
            }
        ),
        table = outs,
        table_title = "Outputs",
        columns = c(
            "source_id",
            "experiment_id",
            "variant_label",
            "period",
            "path",
            "export_path",
            "created_at"
        ),
        n = n,
        empty = "No EPW outputs are registered.",
        more_hint = "use `shift_outputs()` for all output records.",
        error = read$error,
        verbose = verbose
    )
}
# }}}

# Print a ShiftCmip6Spec configuration receipt with optional verbose failover.
# shift_print__print_cmip6 {{{
shift_print__print_cmip6 <- function(
    x,
    n = 10L,
    width = NULL,
    verbose = FALSE
) {
    esg__print_header("CMIP6 Climate")
    esg__print_facts(list(
        "Model" = if (is.null(x@model)) {
            if (is.null(x@n_models)) {
                "auto (all compatible models)"
            } else {
                sprintf("auto (%d models)", x@n_models)
            }
        } else {
            shift_print__display_values(x@model)
        },
        "Scenarios" = shift_print__display_values(x@scenarios),
        "Member" = shift_print__format_auto(x@member),
        "Grid" = shift_print__format_auto(x@grid),
        "Frequency" = if (is.null(x@frequency)) {
            "inferred by weather method"
        } else {
            shift_print__format_cmip6_frequencies(x@frequency)
        },
        "Table" = shift_print__format_cmip6_tables(x@table),
        "Activity" = x@activity,
        "Index nodes" = sprintf("%d-node failover", length(x@index_nodes)),
        "Data node" = shift_print__format_auto(x@data_node)
    ))
    if (isTRUE(verbose)) {
        shift_print__print_table(
            data.table::data.table(
                priority = seq_along(x@index_nodes),
                index_node = x@index_nodes
            ),
            "Discovery",
            c("priority", "index_node"),
            n = n,
            more_hint = "increase `n` to show every index node."
        )
        if (length(x@filters)) {
            cli::cli_rule("Filters")
            esg__print_facts(list(
                "Values" = shift_print__format_options(x@filters)
            ))
        }
    }
    invisible(x)
}
# }}}

# Refresh and print a ShiftRun receipt via the shared dashboard view builder.
# shift_print__print_run {{{
shift_print__print_run <- function(x, n = 10L, width = NULL, verbose = FALSE) {
    refresh_err <- NULL
    run <- x
    if (is.null(x@store_path) || !nzchar(x@store_path)) {
        refresh_err <- "No store is associated with this cached run."
    } else {
        ref <- tryCatch(shift_inspect__refresh(x), error = identity)
        if (inherits(ref, "condition")) {
            refresh_err <- conditionMessage(ref)
        } else {
            run <- ref
        }
    }
    w <- term__width(width)
    view <- tryCatch(
        shift_ui_view__ui_run_view(
            run,
            width = w,
            detail = if (isTRUE(verbose)) "detail" else "normal",
            motion = "none"
        ),
        error = identity
    )
    cap_rows <- function(lines, label) {
        if (!length(lines) || is.infinite(n)) {
            return(lines)
        }
        pfx <- min(2L, length(lines))
        rec <- max(0L, length(lines) - pfx)
        if (rec <= n) {
            return(lines)
        }
        c(
            lines[seq_len(pfx + n)],
            cli::style_dim(term__fit(
                sprintf("  \u2026 %d more %s", rec - n, label),
                w
            ))
        )
    }
    if (inherits(view, "condition")) {
        shift_print__print_stage_intro(
            run,
            "Shift Run",
            list(
                "Run" = run@ids$run_id,
                "Stage" = run@meta$run$current_stage,
                "Snapshot" = "cached metadata only"
            )
        )
        refresh_err <- paste(
            c(refresh_err, conditionMessage(view)),
            collapse = "; "
        )
    } else {
        view$nodes <- cap_rows(view$nodes, "resolver attempt(s)")
        view$cases <- cap_rows(view$cases, "case(s)")
        term__print_view(view, include_tables = TRUE)
    }
    shift_print__print_store_notice(refresh_err)
    invisible(x)
}
# }}}

# Print a ShiftSites collection with a bounded preview table.
# shift_print__print_sites {{{
shift_print__print_sites <- function(
    x,
    n = 10L,
    width = NULL,
    verbose = FALSE
) {
    tbl <- shift_inspect__sites_as_data_table(x)
    n_sites <- nrow(tbl)
    has_epw <- !is.na(tbl$epw) & nzchar(tbl$epw)
    n_epw <- sum(has_epw)
    n_tz <- sum(is.finite(tbl$timezone))
    if (!isTRUE(verbose)) {
        epw_disp <- rep(NA_character_, n_sites)
        epw_disp[has_epw] <- basename(tbl$epw[has_epw])
        data.table::set(tbl, j = "epw", value = epw_disp)
    }
    esg__print_header("EPW Sites")
    esg__print_facts(list(
        "Sites" = n_sites,
        "With EPW" = sprintf("%d/%d", n_epw, n_sites),
        "With timezone" = sprintf("%d/%d", n_tz, n_sites)
    ))
    shift_print__print_table(
        tbl,
        "Sites",
        columns = c(
            "id",
            "label",
            "lon",
            "lat",
            "timezone",
            "elevation",
            "epw"
        ),
        n = n,
        total_rows = n_sites,
        empty = "No sites.",
        more_hint = "use `as.data.table()` or increase `n` to show all sites.",
        hidden_hint = "Use `as.data.table()` for all columns."
    )
    invisible(x)
}
# }}}

# Construct an S7 print method forwarding validated print options and width.
# shift_print__method {{{
shift_print__method <- function(printer, with_n = TRUE) {
    function(x, ...) {
        opts <- shift_print__print_options(list(...))
        term__use_width(opts$width)
        if (isTRUE(with_n)) {
            printer(x, n = opts$n, width = opts$width, verbose = opts$verbose)
        } else {
            printer(x, width = opts$width, verbose = opts$verbose)
        }
    }
}
# }}}

# S7 print methods {{{
S7::method(print, ShiftUiOptions) <- shift_print__method(
    function(x, width = NULL, verbose = FALSE) {
        esg__print_header("Shift UI")
        esg__print_facts(list(
            "Progress" = x@progress,
            "Detail" = x@detail,
            "Motion" = x@motion,
            "Refresh" = sprintf("%.2f s", x@refresh),
            "Heartbeat" = sprintf("%g s", x@heartbeat)
        ))
        invisible(x)
    },
    with_n = FALSE
)
S7::method(print, ShiftRequest) <- shift_print__method(
    function(x, width = NULL, verbose = FALSE) {
        q <- shift_resolve__as_query(x)
        node <- if (is.null(x@meta$options$index_node)) {
            "auto"
        } else {
            q$index_node()
        }
        esg__print_query(node, q$state()$parameter, title = "ESGF request")
        shift_print__print_workflow(x, verbose = verbose)
        invisible(x)
    },
    with_n = FALSE
)
S7::method(print, ShiftFiles) <- shift_print__method(shift_print__print_files)
S7::method(print, ShiftPlan) <- shift_print__method(shift_print__print_plan)
S7::method(print, ShiftRun) <- shift_print__method(shift_print__print_run)
S7::method(print, ShiftDownload) <- shift_print__method(
    shift_print__print_download
)
S7::method(print, ShiftClimate) <- shift_print__method(
    shift_print__print_climate
)
S7::method(print, ShiftMorphed) <- shift_print__method(
    shift_print__print_morphed
)
S7::method(print, ShiftOutputs) <- shift_print__method(
    shift_print__print_outputs_stage
)
S7::method(print, ShiftCmip6Spec) <- shift_print__method(
    shift_print__print_cmip6
)
S7::method(print, ShiftControl) <- shift_print__method(
    function(x, width = NULL, verbose = FALSE) {
        esg__print_header("Shift Control")
        esg__print_facts(list(
            "Strict" = x@strict,
            "Allow partial" = x@allow_partial,
            "Download" = x@download,
            "Resume" = x@resume,
            "Overwrite" = x@overwrite,
            "Remote refresh" = x@refresh,
            "Extraction" = x@extraction_method,
            "Output layout" = x@output_layout,
            "Dry run" = x@dry_run,
            "Background" = x@background
        ))
        invisible(x)
    },
    with_n = FALSE
)
S7::method(print, ShiftReferenceSpec) <- shift_print__method(
    function(x, width = NULL, verbose = FALSE) {
        esg__print_header("Climate Reference")
        esg__print_facts(list(
            "Mode" = x@mode,
            "Role" = x@role,
            "Periods" = shift_print__format_periods(x@periods),
            "Plan IDs" = shift_print__display_values(x@plan_id),
            "Experiment" = x@experiment,
            "Activity" = x@activity,
            "Match" = shift_print__display_values(x@match)
        ))
        if (isTRUE(verbose)) {
            details <- list(
                "Filters" = shift_print__format_options(x@filters),
                "Options" = shift_print__format_options(x@options),
                "Collect" = shift_print__format_options(x@collect),
                "Extract" = shift_print__format_options(x@extract)
            )
            if (
                any(vapply(
                    details,
                    function(v) !is.null(v) && nzchar(v),
                    logical(1L)
                ))
            ) {
                cli::cli_rule("Workflow options")
                esg__print_facts(details)
            }
        }
        invisible(x)
    },
    with_n = FALSE
)
S7::method(print, ShiftSite) <- shift_print__method(
    function(x, width = NULL, verbose = FALSE) {
        esg__print_header("EPW Site")
        esg__print_facts(list(
            "ID" = x@id,
            "Label" = x@label,
            "Coordinates" = sprintf("%.6f, %.6f", x@lon, x@lat),
            "EPW" = shift_print__format_epw(x@epw, full = verbose)
        ))
        if (isTRUE(verbose) && length(x@metadata)) {
            cli::cli_rule("Metadata")
            esg__print_facts(list(
                "Values" = shift_print__format_options(x@metadata)
            ))
        }
        invisible(x)
    },
    with_n = FALSE
)
# Register the bounded-width S7 print method for ShiftSites collections.
S7::method(print, ShiftSites) <- shift_print__method(shift_print__print_sites)
S7::method(print, ShiftStage) <- shift_print__method(
    function(x, width = NULL, verbose = FALSE) {
        shift_print__print_stage_intro(
            x,
            "Shift Stage",
            list("Class" = class(x)[[1L]], "Stage" = x@stage)
        )
        shift_print__print_workflow(x, verbose = verbose)
        invisible(x)
    },
    with_n = FALSE
)
# }}}

# }}}

# vim: fdm=marker :
