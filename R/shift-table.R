#' @include terminal-primitives.R
NULL

# Tabular display wrapper for everyday shift_*() inspection outputs.
# Inherits from c("data.table", "data.frame") so existing indexing, collapse
# pipelines, and downstream consumers continue to work seamlessly, while
# providing a compact width-aware console view and clean as.data.table() unwrap.

SHIFT_TABLE_VIEWS <- list(
    outputs = list(
        title = "outputs",
        columns = c(
            "site_id",
            "method",
            "model",
            "source_id",
            "experiment_id",
            "period",
            "output_type",
            "weather_year",
            "qa_status",
            "readback_verified",
            "export_path",
            "path"
        )
    ),
    outputs_aggregated = list(
        title = "aggregated outputs",
        columns = c(
            "site_id",
            "method",
            "model",
            "source_id",
            "experiment_id",
            "period",
            "metric",
            "qa_status",
            "readback_verified",
            "export_path",
            "epw",
            "path"
        )
    ),
    summary = list(
        title = "summary",
        columns = c(
            "site_id",
            "method",
            "model",
            "scenario",
            "period",
            "status",
            "cases",
            "completed_cases",
            "epw_files",
            "warnings",
            "errors"
        )
    ),
    history = list(
        title = "history",
        columns = c(
            "type",
            "id",
            "status",
            "method",
            "model",
            "updated_at"
        )
    ),
    diagnostics = list(
        title = "diagnostics",
        columns = c(
            "severity",
            "stage",
            "method",
            "model",
            "code",
            "message"
        )
    ),
    cases = list(
        title = "cases",
        columns = c(
            "site_id",
            "method",
            "model",
            "source_id",
            "experiment_id",
            "period",
            "status",
            "required"
        )
    ),
    missing = list(
        title = "missing cases",
        columns = c(
            "site_id",
            "method",
            "model",
            "source_id",
            "experiment_id",
            "period",
            "status",
            "required"
        )
    ),
    coverage = list(
        title = "coverage",
        columns = c(
            "source_id",
            "experiment_id",
            "variable_id",
            "variant_label",
            "status",
            "acquisition_method",
            "gap_kind"
        )
    ),
    explain = list(
        title = "explain",
        columns = c(
            "method",
            "model",
            "field",
            "value"
        )
    ),
    logs = list(
        title = "logs",
        columns = c(
            "job_id",
            "source",
            "line",
            "message"
        )
    ),
    data = list(
        title = "data",
        columns = c(
            "site_id",
            "method",
            "model",
            "source_id",
            "experiment_id",
            "period",
            "datetime",
            "year",
            "month",
            "day",
            "hour",
            "time",
            "variable_id",
            "value",
            "dry_bulb_temperature",
            "relative_humidity",
            "global_horizontal_radiation",
            "wind_speed"
        )
    ),
    transforms = list(
        title = "transforms",
        columns = c(
            "scale",
            "method",
            "reconstruction",
            "output_type",
            "status",
            "min_period_years",
            "label"
        )
    )
)

# Wrap a data.frame / data.table into a `shift_table` with view metadata
# without mutating cached inputs in place.
# shift_table__new {{{
shift_table__new <- function(x, view = NULL) {
    if (!is.data.frame(x)) {
        return(x)
    }
    if (!is.null(view)) {
        checkmate::assert_string(view, min.chars = 1L)
    }
    out <- data.table::copy(shift_table__unwrap(x))
    data.table::setattr(out, "shift_view", view)
    data.table::setattr(out, "shift_source_cols", names(out))
    data.table::setattr(
        out,
        "class",
        c("shift_table", "data.table", "data.frame")
    )
    out[]
}
# }}}

# Strip the `shift_table` wrapper and metadata attributes to return an ordinary
# data.table copy.
# shift_table__unwrap {{{
shift_table__unwrap <- function(x) {
    if (!inherits(x, "shift_table")) {
        return(data.table::as.data.table(x))
    }
    out <- data.table::copy(x)
    data.table::setattr(out, "shift_view", NULL)
    data.table::setattr(out, "shift_source_cols", NULL)
    data.table::setattr(out, "class", c("data.table", "data.frame"))
    out[]
}
# }}}

# Choose high-signal default columns for a `shift_table` view while omitting
# redundant all-NA or duplicate identifier columns.
# shift_table__default_columns {{{
shift_table__default_columns <- function(x, view = NULL) {
    all_cols <- names(x)
    if (is.null(view) || !view %in% names(SHIFT_TABLE_VIEWS)) {
        return(all_cols)
    }
    cols <- intersect(SHIFT_TABLE_VIEWS[[view]]$columns, all_cols)
    if (identical(view, "summary")) {
        mean_cols <- grep("^mean_", all_cols, value = TRUE)
        cols <- unique(c(cols, mean_cols))
    }
    has_nonempty <- function(col) {
        if (!col %in% cols) {
            return(FALSE)
        }
        vals <- x[[col]]
        if (is.character(vals)) {
            any(!is.na(vals) & nzchar(vals))
        } else {
            any(!is.na(vals))
        }
    }
    if ("model" %in% cols && "source_id" %in% cols && has_nonempty("model")) {
        cols <- setdiff(cols, "source_id")
    }
    if (
        "export_path" %in%
            cols &&
            "path" %in% cols &&
            has_nonempty("export_path")
    ) {
        cols <- setdiff(cols, "path")
    }
    if (identical(view, "data") && "datetime" %in% cols) {
        cols <- setdiff(cols, c("year", "month", "day", "hour"))
    }
    if (identical(view, "outputs_aggregated") && "epw" %in% cols) {
        if ("export_path" %in% cols && has_nonempty("export_path")) {
            cols <- setdiff(cols, "epw")
        } else {
            cols <- setdiff(cols, "path")
        }
    }
    if ("site_id" %in% cols && length(cols) > 1L) {
        vals <- state__chr_nonempty(x[["site_id"]])
        if (
            !length(vals) ||
                (length(unique(vals)) <= 1L &&
                    view %in%
                        c("outputs", "summary", "cases", "missing", "data"))
        ) {
            cols <- setdiff(cols, "site_id")
        }
    }
    if (!length(cols)) all_cols else cols
}
# }}}

# Format one column cleanly for boxed table display without mutating underlying
# data.table storage.
# shift_table__format_column {{{
shift_table__format_column <- function(col, name, terminal = NULL) {
    if (is.double(col) && !inherits(col, c("POSIXct", "POSIXlt", "Date"))) {
        if (grepl("bytes|size", name, ignore.case = TRUE)) {
            return(term__format_bytes(col, binary = FALSE, na = "-"))
        }
        out <- rep("-", length(col))
        ok <- !is.na(col) & is.finite(col)
        if (any(ok)) {
            out[ok] <- trimws(format(
                signif(col[ok], 5L),
                scientific = FALSE,
                drop0trailing = TRUE
            ))
        }
        nan_mask <- is.nan(col)
        inf_mask <- is.infinite(col)
        if (any(nan_mask)) {
            out[nan_mask] <- "NaN"
        }
        if (any(inf_mask)) {
            out[inf_mask] <- as.character(col[inf_mask])
        }
        return(out)
    }
    term__format_named_cell(col, name, terminal = terminal)
}
# }}}

# Fit rendered box columns strictly within max_width, narrowing the widest
# flexible columns when necessary so terminal output never wraps mid-cell.
# shift_table__fit_columns {{{
shift_table__fit_columns <- function(
    raw_cells,
    shown,
    max_width,
    chars
) {
    header <- names(shown)
    types <- term__table_types(shown)
    display <- as.data.frame(
        stats::setNames(
            lapply(names(shown), function(name) {
                term__truncate(raw_cells[[name]], term__column_max_width(name))
            }),
            names(shown)
        ),
        stringsAsFactors = FALSE
    )
    widths <- term__column_widths(display, header, types)
    sep_w <- cli::ansi_nchar(chars$vertical, type = "width")
    pad_w <- 2L * chars$margin + sep_w
    totals <- cumsum(widths) + pad_w * seq_along(widths) + sep_w
    min_cols <- max(1L, min(2L, ncol(display)))
    keep <- ncol(display)
    while (keep > min_cols && totals[[keep]] > max_width) {
        keep <- keep - 1L
    }
    kept_names <- names(display)[seq_len(keep)]
    display <- display[seq_len(keep)]
    shown <- shown[seq_len(keep)]
    header <- header[seq_len(keep)]
    types <- types[seq_len(keep)]
    widths <- widths[seq_len(keep)]

    # Shrink widest content columns if even min_cols exceed console width.
    total_w <- sum(widths) + pad_w * length(widths) + sep_w
    while (total_w > max_width) {
        min_col_w <- vapply(
            seq_along(kept_names),
            function(i) {
                max(
                    8L,
                    min(
                        widths[[i]],
                        max(
                            cli::ansi_nchar(header[[i]], type = "width"),
                            cli::ansi_nchar(types[[i]], type = "width")
                        )
                    )
                )
            },
            integer(1L)
        )
        slack <- widths - min_col_w
        if (all(slack <= 0L)) {
            break
        }
        idx <- which.max(slack)
        step <- min(slack[[idx]], total_w - max_width)
        target_w <- widths[[idx]] - step
        nm <- kept_names[[idx]]
        display[[nm]] <- term__truncate(raw_cells[[nm]], target_w)
        widths[[idx]] <- term__display_max(c(
            header[[idx]],
            types[[idx]],
            as.character(display[[nm]])
        ))
        new_total <- sum(widths) + pad_w * length(widths) + sep_w
        if (new_total >= total_w) {
            break
        }
        total_w <- new_total
    }

    list(
        display = display,
        shown = shown,
        header = header,
        types = types,
        widths = widths,
        kept_names = kept_names
    )
}
# }}}

#' Tabular inspection output wrapper
#'
#' @description
#' Tabular `shift_*()` inspection functions (`shift_outputs()`,
#' `shift_summary()`, `shift_history()`, `shift_data()`,
#' `weather_transforms()`, and tabular `shift_inspect()` views) return a
#' lightweight `shift_table` object inheriting from
#' `c("shift_table", "data.table", "data.frame")`. It supports standard
#' `data.table` and `collapse` operations directly while printing a compact,
#' width-aware summary by default.
#'
#' Call [data.table::as.data.table()] to strip the `shift_table` wrapper and
#' return a plain `data.table`, or `print(x, all = TRUE)` to print every column
#' with standard `data.table` formatting.
#'
#' @param x A `shift_table` object.
#' @param n Maximum number of rows to print. Use `Inf` or `NULL` for all rows.
#' @param width Optional console width in characters (at least `40`). Defaults
#'   to the active console width.
#' @param all Logical; if `TRUE`, delegate to plain `data.table` printing so
#'   all columns are printed without view narrowing.
#' @param keep.rownames,row.names,optional,... Passed through to
#'   [data.table::as.data.table()], [base::as.data.frame()], or
#'   [base::print()].
#' @return
#' - `print.shift_table()` invisibly returns `x`.
#' - `as.data.table.shift_table()` returns a plain `data.table`.
#' - `as.data.frame.shift_table()` returns a plain `data.frame`.
#' @name shift_table
#' @exportS3Method base::print shift_table
# print.shift_table {{{
print.shift_table <- function(x, n = 10L, width = NULL, all = FALSE, ...) {
    if (is.null(n)) {
        n <- Inf
    }
    checkmate::assert_number(n, lower = 1, finite = FALSE)
    if (!is.infinite(n)) {
        n <- as.integer(n)
    }
    checkmate::assert_integerish(width, lower = 40L, len = 1L, null.ok = TRUE)
    checkmate::assert_flag(all)

    if (isTRUE(all)) {
        plain <- as.data.table.shift_table(x)
        if (!missing(n) && is.finite(n)) {
            print(utils::head(plain, n), ...)
        } else {
            print(plain, ...)
        }
        return(invisible(x))
    }

    view <- attr(x, "shift_view", exact = TRUE)
    source_cols <- attr(x, "shift_source_cols", exact = TRUE)
    view_label <- if (!is.null(view) && view %in% names(SHIFT_TABLE_VIEWS)) {
        SHIFT_TABLE_VIEWS[[view]]$title
    } else {
        NULL
    }
    header_tag <- if (!is.null(view_label)) {
        sprintf("# <shift_table: %s> %d x %d", view_label, nrow(x), ncol(x))
    } else {
        sprintf("# <shift_table> %d x %d", nrow(x), ncol(x))
    }

    if (!nrow(x) || !ncol(x)) {
        lines <- header_tag
        if (ncol(x) > 0L) {
            preview_cols <- utils::head(names(x), 8L)
            suffix <- if (ncol(x) > 8L) {
                sprintf(", ... (+%d more)", ncol(x) - 8L)
            } else {
                ""
            }
            lines <- c(
                lines,
                sprintf(
                    "# Columns (%d): %s%s",
                    ncol(x),
                    paste(preview_cols, collapse = ", "),
                    suffix
                )
            )
        }
        cat(paste0(lines, "\n"), sep = "")
        return(invisible(x))
    }

    candidate_cols <- if (
        !is.null(view) &&
            !is.null(source_cols) &&
            all(source_cols %in% names(x))
    ) {
        base_cols <- shift_table__default_columns(x, view)
        added_cols <- setdiff(names(x), source_cols)
        if (length(added_cols)) {
            wide_tail <- intersect(
                c("label", "message", "export_path", "epw", "path"),
                base_cols
            )
            front_cols <- setdiff(base_cols, wide_tail)
            unique(c(front_cols, added_cols, wide_tail))
        } else {
            base_cols
        }
    } else {
        names(x)
    }

    plain_head <- data.table::as.data.table(
        if (is.finite(n) && nrow(x) > n) utils::head(x, n) else x
    )
    shown <- as.data.frame(
        plain_head[, candidate_cols, with = FALSE],
        stringsAsFactors = FALSE
    )
    raw_cells <- stats::setNames(
        lapply(names(shown), function(name) {
            shift_table__format_column(shown[[name]], name)
        }),
        names(shown)
    )
    chars <- term__table_border("single")
    max_width <- term__width(state__coalesce(width, getOption("width", 80L)))
    if (max_width < 40L) {
        max_width <- 80L
    }
    fitted <- shift_table__fit_columns(raw_cells, shown, max_width, chars)
    table_lines <- term__table_lines(
        fitted$display,
        header = fitted$header,
        types = fitted$types,
        widths = fitted$widths,
        chars = chars,
        align = term__table_alignments(fitted$shown),
        row_style = term__table_row_styles(fitted$shown)
    )

    footer <- character()
    extra_rows <- nrow(x) - nrow(shown)
    if (extra_rows > 0L) {
        footer <- c(
            footer,
            sprintf(
                "# i %d more row(s). Use `print(x, n = Inf)` for all rows.",
                extra_rows
            )
        )
    }
    hidden_cols <- setdiff(names(x), fitted$kept_names)
    if (length(hidden_cols)) {
        preview_hidden <- utils::head(hidden_cols, 6L)
        col_list <- paste(preview_hidden, collapse = ", ")
        if (length(hidden_cols) > 6L) {
            col_list <- sprintf(
                "%s, ... (+%d more)",
                col_list,
                length(hidden_cols) - 6L
            )
        }
        footer <- c(
            footer,
            sprintf(
                "# i %d more column(s): %s. Use `as.data.table(x)` or `print(x, all = TRUE)`.",
                length(hidden_cols),
                col_list
            )
        )
    }

    cat(paste0(c(header_tag, table_lines, footer), "\n"), sep = "")
    invisible(x)
}
# }}}

#' @rdname shift_table
#' @exportS3Method data.table::as.data.table shift_table
# as.data.table.shift_table {{{
as.data.table.shift_table <- function(x, keep.rownames = FALSE, ...) {
    out <- shift_table__unwrap(x)
    if (!isFALSE(keep.rownames)) {
        out <- data.table::as.data.table(
            out,
            keep.rownames = keep.rownames,
            ...
        )
    }
    out[]
}
# }}}

#' @rdname shift_table
#' @exportS3Method base::as.data.frame shift_table
# as.data.frame.shift_table {{{
as.data.frame.shift_table <- function(
    x,
    row.names = NULL,
    optional = FALSE,
    ...
) {
    out <- base::as.data.frame.data.frame(
        shift_table__unwrap(x),
        row.names = row.names,
        optional = optional,
        ...
    )
    attr(out, ".internal.selfref") <- NULL
    out
}
# }}}

# vim: fdm=marker :
