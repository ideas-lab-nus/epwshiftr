#' @include terminal-primitives.R shift-ui-state.R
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
            "weather_year",
            "qa_status",
            "readback_verified",
            "output_type",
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
    reanalysis = list(
        title = "reanalysis EPWs",
        columns = c(
            "site",
            "year",
            "status",
            "reused",
            "epw",
            "error"
        )
    ),
    epw_aggregate = list(
        title = "aggregated EPWs",
        columns = c(
            "site",
            "method",
            "n_years",
            "model",
            "source_id",
            "experiment_id",
            "period",
            "status",
            "reused",
            "qa_status",
            "readback_verified",
            "epw"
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
            "step",
            "detail",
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
    out <- if (inherits(x, "shift_table")) {
        shift_table__unwrap(x)
    } else if (data.table::is.data.table(x)) {
        data.table::copy(x)
    } else {
        data.table::as.data.table(x)
    }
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
        if (length(mean_cols)) {
            lead <- intersect(
                c(
                    "site_id",
                    "method",
                    "model",
                    "scenario",
                    "period",
                    "epw_files"
                ),
                cols
            )
            cols <- unique(c(lead, mean_cols, setdiff(cols, lead)))
        }
    }
    col_check <- function(col, fn) {
        if (!col %in% cols || !nrow(x)) {
            return(FALSE)
        }
        vals <- x[[col]]
        if (is.list(vals)) {
            fn(lengths(vals) > 0L)
        } else if (is.character(vals)) {
            fn(!is.na(vals) & nzchar(vals))
        } else {
            fn(!is.na(vals))
        }
    }
    has_nonempty <- function(col) col_check(col, any)
    all_nonempty <- function(col) col_check(col, all)
    if (
        identical(view, "outputs") &&
            "weather_year" %in% cols &&
            !has_nonempty("weather_year")
    ) {
        cols <- setdiff(cols, "weather_year")
    }
    if (
        identical(view, "reanalysis") &&
            "error" %in% cols &&
            !has_nonempty("error")
    ) {
        cols <- setdiff(cols, "error")
    }
    if ("model" %in% cols && "source_id" %in% cols && all_nonempty("model")) {
        cols <- setdiff(cols, "source_id")
    }
    if (
        "export_path" %in%
            cols &&
            "path" %in% cols &&
            all_nonempty("export_path")
    ) {
        cols <- setdiff(cols, "path")
    }
    if (identical(view, "data") && "datetime" %in% cols) {
        cols <- setdiff(cols, c("year", "month", "day", "hour"))
    }
    if (identical(view, "outputs_aggregated") && "epw" %in% cols) {
        if ("export_path" %in% cols && all_nonempty("export_path")) {
            cols <- setdiff(cols, "epw")
        } else if (all_nonempty("epw")) {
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

# Format one list-column element safely without calling as.character() on S7
# or compound objects.
# shift_table__format_list_elem {{{
shift_table__format_list_elem <- function(el) {
    if (is.null(el) || !length(el)) {
        return("-")
    }
    if (is.atomic(el) && !is.object(el)) {
        return(paste(term__format_cell(el), collapse = ","))
    }
    if (is.list(el) && !is.object(el)) {
        classes <- unique(vapply(
            el,
            function(item) sub("^.*::", "", class(item)[[1L]]),
            character(1L)
        ))
        has_obj <- any(vapply(el, is.object, logical(1L)))
        if (length(classes) == 1L && has_obj) {
            return(sprintf("<%d %s>", length(el), classes))
        }
        return(sprintf("<list[%d]>", length(el)))
    }
    sprintf("<%s>", sub("^.*::", "", class(el)[[1L]]))
}
# }}}

# Format one column cleanly for boxed table display without mutating underlying
# data.table storage.
# shift_table__format_column {{{
shift_table__format_column <- function(col, name, terminal = NULL) {
    out <- if (is.list(col) && !is.data.frame(col)) {
        vapply(col, shift_table__format_list_elem, character(1L))
    } else if (
        is.double(col) && !inherits(col, c("POSIXct", "POSIXlt", "Date"))
    ) {
        if (grepl("bytes|size", name, ignore.case = TRUE)) {
            term__format_bytes(col, binary = FALSE, na = "-")
        } else {
            formatted <- rep("-", length(col))
            ok <- !is.na(col) & is.finite(col)
            if (any(ok)) {
                formatted[ok] <- trimws(format(
                    signif(col[ok], 5L),
                    scientific = FALSE,
                    drop0trailing = TRUE
                ))
            }
            nan_mask <- is.nan(col)
            inf_mask <- is.infinite(col)
            if (any(nan_mask)) {
                formatted[nan_mask] <- "NaN"
            }
            if (any(inf_mask)) {
                formatted[inf_mask] <- as.character(col[inf_mask])
            }
            formatted
        }
    } else if (
        is.character(col) &&
            name %in% c("epw", "export_path", "path", "receipt", "qa_json")
    ) {
        formatted <- rep("-", length(col))
        ok <- !is.na(col) & nzchar(col)
        if (any(ok)) {
            formatted[ok] <- vapply(
                col[ok],
                function(p) {
                    state__coalesce(shift_print__display_path(p), p)
                },
                character(1L),
                USE.NAMES = FALSE
            )
        }
        formatted
    } else {
        term__format_named_cell(col, name, terminal = terminal)
    }
    gsub("[\r\n\t]+", " ", out)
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
    n_cols <- ncol(shown)
    n_rows <- nrow(shown)
    display <- structure(
        stats::setNames(
            lapply(seq_len(n_cols), function(i) {
                term__truncate(
                    raw_cells[[i]],
                    term__column_max_width(header[[i]])
                )
            }),
            header
        ),
        row.names = .set_row_names(n_rows),
        class = "data.frame"
    )
    widths <- term__column_widths(display, header, types)
    sep_w <- cli::ansi_nchar(chars$vertical, type = "width")
    pad_w <- 2L * chars$margin + sep_w
    totals <- cumsum(widths) + pad_w * seq_along(widths) + sep_w
    min_col_floor <- function(i) {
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
    }
    min_cols <- max(1L, min(2L, n_cols))
    keep <- n_cols
    while (keep > min_cols && totals[[keep]] > max_width) {
        # Shrink the rightmost flexible column to fit the remaining width when
        # enough room remains, avoiding hiding key trailing message/detail cols.
        prev_total <- totals[[keep - 1L]]
        avail <- max_width - prev_total - pad_w
        if (prev_total <= max_width && avail >= min_col_floor(keep)) {
            display[[keep]] <- term__truncate(raw_cells[[keep]], avail)
            widths[[keep]] <- term__display_max(c(
                header[[keep]],
                types[[keep]],
                as.character(display[[keep]])
            ))
            totals <- cumsum(widths) + pad_w * seq_along(widths) + sep_w
            if (totals[[keep]] <= max_width) {
                break
            }
        }
        keep <- keep - 1L
    }
    if (keep == 2L && totals[[2L]] > max_width) {
        floor_2 <- sum(vapply(seq_len(2L), min_col_floor, integer(1L))) +
            2L * pad_w +
            sep_w
        if (floor_2 > max_width) {
            keep <- 1L
        }
    }
    kept_names <- header[seq_len(keep)]
    display <- display[seq_len(keep)]
    shown <- shown[seq_len(keep)]
    header <- header[seq_len(keep)]
    types <- types[seq_len(keep)]
    widths <- widths[seq_len(keep)]

    # Shrink widest content columns if selected columns still exceed console width.
    min_col_w <- vapply(
        seq_len(keep),
        min_col_floor,
        integer(1L)
    )
    total_w <- sum(widths) + pad_w * length(widths) + sep_w
    while (total_w > max_width) {
        slack <- widths - min_col_w
        if (all(slack <= 0L)) {
            break
        }
        idx <- which.max(slack)
        step <- min(slack[[idx]], total_w - max_width)
        target_w <- widths[[idx]] - step
        display[[idx]] <- term__truncate(raw_cells[[idx]], target_w)
        widths[[idx]] <- term__display_max(c(
            header[[idx]],
            types[[idx]],
            as.character(display[[idx]])
        ))
        new_total <- sum(widths) + pad_w * length(widths) + sep_w
        if (new_total >= total_w) {
            break
        }
        total_w <- new_total
    }
    if (keep == 1L && total_w > max_width) {
        avail_1 <- max(8L, max_width - pad_w - sep_w)
        header[[1L]] <- term__truncate(header[[1L]], avail_1)
        display[[1L]] <- term__truncate(raw_cells[[1L]], avail_1)
        widths[[1L]] <- term__display_max(c(
            header[[1L]],
            types[[1L]],
            as.character(display[[1L]])
        ))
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

# Wrap a printed footer notice within the active console width, hard-wrapping
# oversized tokens so rendered tables never overflow or soft-wrap mid-word.
# shift_table__wrap_footer {{{
shift_table__wrap_footer <- function(text, width) {
    wrapped <- term__wrap_lines(text, width = max(1L, width - 4L))
    if (!length(wrapped)) {
        return(character())
    }
    prefixes <- c("# i ", rep("#   ", length(wrapped) - 1L))
    paste0(prefixes, wrapped)
}
# }}}

#' Tabular inspection output wrapper
#'
#' @description
#' Tabular `shift_*()` inspection and EPW-generation functions
#' (`shift_outputs()`, `shift_summary()`, `shift_history()`, `shift_data()`,
#' `shift_check()`, `shift_epw_reanalysis()`, `shift_epw_aggregate()`,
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
#' @export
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
        dots <- list(...)
        target <- if (!missing(n) && is.finite(n)) {
            utils::head(plain, n)
        } else {
            plain
        }
        if (!missing(n) && !"nrows" %in% names(dots)) {
            print(target, nrows = if (is.infinite(n)) Inf else n, ...)
        } else {
            print(target, ...)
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
    shown_dt <- if (identical(candidate_cols, names(plain_head))) {
        plain_head
    } else {
        plain_head[, candidate_cols, with = FALSE]
    }
    shown <- structure(
        stats::setNames(as.list(shown_dt), names(shown_dt)),
        row.names = .set_row_names(nrow(shown_dt)),
        class = "data.frame"
    )
    raw_cells <- lapply(seq_len(ncol(shown)), function(i) {
        shift_table__format_column(shown[[i]], names(shown)[[i]])
    })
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
            shift_table__wrap_footer(
                sprintf(
                    "%d more row(s). Use `print(x, n = Inf)` for all rows.",
                    extra_rows
                ),
                width = max_width
            )
        )
    }
    hidden_cols <- if (identical(candidate_cols, names(x))) {
        if (length(fitted$kept_names) < ncol(x)) {
            names(x)[seq.int(length(fitted$kept_names) + 1L, ncol(x))]
        } else {
            character()
        }
    } else {
        setdiff(names(x), fitted$kept_names)
    }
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
            shift_table__wrap_footer(
                sprintf(
                    "%d more column(s): %s. Use `data.table::as.data.table(x)` or `print(x, all = TRUE)`.",
                    length(hidden_cols),
                    col_list
                ),
                width = max_width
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
    if (!isFALSE(keep.rownames) || ...length() > 0L) {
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
#' @export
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
    for (attr_name in c(".internal.selfref", "sorted", "index")) {
        attr(out, attr_name) <- NULL
    }
    out
}
# }}}

# vim: fdm=marker :
