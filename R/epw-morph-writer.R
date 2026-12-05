#' @include state-primitives.R epw-file.R epw-morph-store.R
NULL

# Pure EPW materialization helpers (`epw_template + hourly_dt + header_options
# -> EpwFile`) and output target path derivation, separated from EsgStore
# manifest and artifact persistence.

# Extract normalized case metadata from a plan case row and morphed hourly table.
# morph_writer__case_metadata_from_case {{{
morph_writer__case_metadata_from_case <- function(case, data) {
    pick <- function(case_name, data_name = case_name) {
        if (case_name %in% names(case)) {
            return(state__chr1(case[[case_name]][[1L]]))
        }
        if (data_name %in% names(data) && length(data[[data_name]])) {
            return(state__chr1(as.character(data[[data_name]][[1L]])))
        }
        NA_character_
    }
    list(
        source_id = pick("source_id"),
        experiment_id = pick("experiment_id"),
        variant_label = pick("variant_label", "member_id"),
        period = pick("period", "interval"),
        site_id = pick("site_id"),
        frequency = pick("frequency"),
        table_id = pick("table_id")
    )
}
# }}}

# Extract the four case identity metadata fields from a result table or
# output manifest row.
# morph_writer__case_metadata_from_result {{{
morph_writer__case_metadata_from_result <- function(dt) {
    fields <- c(
        "source_id",
        "experiment_id",
        "variant_label",
        "period"
    )
    stats::setNames(
        lapply(fields, function(name) {
            if (name %in% names(dt)) {
                state__chr1(dt[[name]][[1L]])
            } else {
                NA_character_
            }
        }),
        fields
    )
}
# }}}

# Build sequence-member metadata tokens for non-representative-year outputs.
# morph_writer__sequence_meta {{{
morph_writer__sequence_meta <- function(result) {
    if (identical(result$output_type[[1L]], "representative_year")) {
        return(list())
    }
    list(
        sequence_id = result$sequence_id[[1L]],
        weather_year = result$weather_year[[1L]]
    )
}
# }}}

# Compute deterministic display label, case comment label, filename, and output
# path for one morphed EPW member without touching any store state.
# morph_writer__target {{{
morph_writer__target <- function(
    meta,
    sequence_meta,
    epw_stem,
    root,
    separate = TRUE
) {
    display_meta <- c(
        meta[c("experiment_id", "variant_label", "period")],
        sequence_meta
    )
    display_label <- paste(
        unlist(display_meta, use.names = FALSE),
        collapse = " | "
    )
    path_meta <- c(meta, sequence_meta)
    path_values <- unlist(path_meta, use.names = FALSE)
    safe_values <- morpher__safe_path(path_values)
    label <- paste(safe_values, collapse = ".")
    case_label <- paste(path_values, collapse = "-")
    filename <- paste(epw_stem, label, "epw", sep = ".")
    output_path <- if (isTRUE(separate)) {
        file.path(root, do.call(file.path, as.list(safe_values)), filename)
    } else {
        file.path(root, filename)
    }
    list(
        display_label = display_label,
        path_meta = path_meta,
        label = label,
        case_label = case_label,
        filename = filename,
        output_path = output_path
    )
}
# }}}

# Extract template column names and row count once so batch EPW materialization
# avoids repeatedly cloning the template solely for schema checks.
# morph_writer__template_spec {{{
morph_writer__template_spec <- function(epw_template) {
    checkmate::assert_r6(epw_template, "EpwFile")
    base_epw <- epw_template$clone()
    suppressMessages(base_epw$drop_unit())
    base_data <- base_epw$data()
    list(
        cols = names(base_data),
        n_rows = nrow(base_data)
    )
}
# }}}

# Materialize one future EpwFile in memory from a baseline EpwFile template,
# hourly morphed weather table, and recipe header options. Performs zero
# filesystem or store I/O.
# morph_writer__materialize_epw {{{
morph_writer__materialize_epw <- function(
    epw_template,
    hourly_dt,
    header_options = list(),
    case_label = NULL,
    template_spec = NULL,
    sequence_id = NA_character_,
    weather_year = NA_integer_,
    copy_data = TRUE
) {
    checkmate::assert_r6(epw_template, "EpwFile")
    checkmate::assert_data_frame(hourly_dt)
    if (is.null(template_spec)) {
        template_spec <- morph_writer__template_spec(epw_template)
    }
    base_cols <- template_spec$cols
    base_n_rows <- template_spec$n_rows

    dt <- if (isTRUE(copy_data)) {
        data.table::as.data.table(data.table::copy(hourly_dt))
    } else {
        data.table::as.data.table(hourly_dt)
    }
    extra_cols <- setdiff(names(dt), base_cols)
    if (length(extra_cols)) {
        data.table::set(dt, j = extra_cols, value = NULL)
    }
    missing_cols <- setdiff(base_cols, names(dt))
    if (length(missing_cols)) {
        cli::cli_abort(
            "Future-weather member is missing EPW template column(s): {.val {missing_cols}}."
        )
    }
    if (nrow(dt) != base_n_rows) {
        cli::cli_abort(c(
            "Future-weather member cannot be written with the selected EPW template.",
            "x" = "Member {.val {sequence_id}} year {.val {weather_year}} has {nrow(dt)} rows; the template has {base_n_rows}.",
            "i" = "Map the member to the template calendar before the output stage."
        ))
    }
    data.table::setcolorder(dt, base_cols)

    new_epw <- epw_template$clone()
    suppressMessages(new_epw$drop_unit())
    suppressMessages(new_epw$set(dt))
    # Header policies are evaluated from the hourly weather table supplied
    # here, keeping fresh and resumed EPW writes scientifically identical.
    epw_file__apply_morph_headers(new_epw, dt, header_options)
    if (!is.null(case_label) && !is.na(case_label) && nzchar(case_label)) {
        new_epw$comment1(disclaimer_comment(case_label))
    }
    new_epw$fill_abnormal(
        missing = TRUE,
        out_of_range = TRUE,
        special = TRUE
    )
    new_epw
}
# }}}

# Save a materialized EpwFile to disk after creating its parent directory.
# morph_writer__save_epw {{{
morph_writer__save_epw <- function(epw, output_path, overwrite = FALSE) {
    checkmate::assert_r6(epw, "EpwFile")
    checkmate::assert_string(output_path, min.chars = 1L)
    checkmate::assert_flag(overwrite)
    dir.create(dirname(output_path), recursive = TRUE, showWarnings = FALSE)
    epw$save(output_path, overwrite = overwrite)
    invisible(output_path)
}
# }}}

# vim: fdm=marker :
