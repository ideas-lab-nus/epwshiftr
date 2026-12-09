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

# Key meteorological EPW fields tracked in the lightweight write-time QA summary.
MORPH_WRITER_QA_FIELDS <- c(
    "dry_bulb_temperature",
    "dew_point_temperature",
    "relative_humidity",
    "atmospheric_pressure",
    "wind_speed",
    "global_horizontal_radiation",
    "direct_normal_radiation",
    "diffuse_horizontal_radiation",
    "horizontal_infrared_radiation_intensity_from_sky",
    "total_sky_cover",
    "opaque_sky_cover",
    "liquid_precip_depth"
)

# Extract template column names, row count, and raw baseline weather columns
# once so batch EPW materialization avoids repeatedly cloning the template
# solely for schema checks and baseline missing-sentinel comparisons.
# morph_writer__template_spec {{{
morph_writer__template_spec <- function(epw_template) {
    checkmate::assert_r6(epw_template, "EpwFile")
    base_epw <- epw_template$clone()
    suppressMessages(base_epw$drop_unit())
    base_data <- base_epw$data()
    list(
        cols = names(base_data),
        n_rows = nrow(base_data),
        baseline_weather = base_data[, EPW_FILE_COLUMNS, with = FALSE]
    )
}
# }}}

# Validate EPW row-count consistency (8760 standard or 8784 leap year) and exact
# hourly calendar continuity. Strictly aborts on any broken timeline so calendar
# errors cannot be published as valid weather files.
# morph_writer__validate_timeline {{{
morph_writer__validate_timeline <- function(weather) {
    checkmate::assert_data_frame(weather)
    required <- c("year", "month", "day", "hour", "minute")
    missing_cols <- setdiff(required, names(weather))
    if (length(missing_cols)) {
        cli::cli_abort(
            "EPW timeline validation failed: missing column(s) {.field {missing_cols}}."
        )
    }
    n <- as.integer(nrow(weather))
    if (!n %in% c(8760L, 8784L)) {
        cli::cli_abort(
            "EPW timeline validation failed: row count must be 8760 (standard year) or 8784 (leap year), not {n}."
        )
    }
    as_strict_int <- function(col_name) {
        raw <- suppressWarnings(as.numeric(weather[[col_name]]))
        if (any(!is.finite(raw)) || any(raw != floor(raw))) {
            cli::cli_abort(
                "EPW timeline validation failed: {.field {col_name}} contains missing, non-finite, or non-integer values."
            )
        }
        as.integer(raw)
    }
    yr <- as_strict_int("year")
    mo <- as_strict_int("month")
    dy <- as_strict_int("day")
    hr <- as_strict_int("hour")
    mn <- as_strict_int("minute")

    if (any(yr < 1L | yr > 9999L)) {
        cli::cli_abort(
            "EPW timeline validation failed: {.field year} values must lie within [1, 9999]."
        )
    }
    if (any(mn < 0L | mn > 60L)) {
        cli::cli_abort(
            "EPW timeline validation failed: {.field minute} values must lie within [0, 60]."
        )
    }

    is_leap <- identical(n, 8784L)
    month_days <- c(
        31L,
        if (is_leap) 29L else 28L,
        31L,
        30L,
        31L,
        30L,
        31L,
        31L,
        30L,
        31L,
        30L,
        31L
    )
    total_days <- sum(month_days)
    expected_month <- rep.int(seq_len(12L), month_days * 24L)
    expected_day <- rep.int(
        unlist(lapply(month_days, seq_len), use.names = FALSE),
        rep.int(24L, total_days)
    )
    expected_hour <- rep.int(seq_len(24L), total_days)

    bad <- which(
        mo != expected_month | dy != expected_day | hr != expected_hour
    )
    if (length(bad)) {
        idx <- bad[[1L]]
        cli::cli_abort(c(
            "EPW timeline validation failed: hourly calendar is discontinuous or out of order.",
            "x" = "First mismatch at row {idx}: found month={mo[[idx]]}, day={dy[[idx]]}, hour={hr[[idx]]}; expected month={expected_month[[idx]]}, day={expected_day[[idx]]}, hour={expected_hour[[idx]]}."
        ))
    }
    list(
        row_count = n,
        is_leap_year = is_leap,
        timeline_valid = TRUE
    )
}
# }}}

# Compute a vectorized lightweight final QA summary over a finalized EPW object
# or hourly weather table, combining timeline checks, key-field health metrics,
# abnormal-replacement audit counts, and basic physical plausibility counts.
# Under loose-audit policy, only timeline/row-count corruption aborts here;
# missing sentinels, replacement counts, and physical warnings are returned
# in the structured summary.
# morph_writer__qa_epw {{{
morph_writer__qa_epw <- function(
    epw,
    fill_audit = NULL,
    readback_verified = FALSE
) {
    checkmate::assert_flag(readback_verified)
    if (inherits(epw, "EpwFile")) {
        dt <- epw$data()
        if (is.null(fill_audit)) {
            fill_audit <- epw$fill_audit()
        }
    } else {
        checkmate::assert_data_frame(epw)
        dt <- data.table::as.data.table(epw)
    }
    timeline <- morph_writer__validate_timeline(dt)
    n_rows <- timeline$row_count

    audit_dt <- if (!is.null(fill_audit)) {
        data.table::as.data.table(fill_audit)
    } else {
        NULL
    }
    audit_index <- if (!is.null(audit_dt) && nrow(audit_dt)) {
        stats::setNames(seq_len(nrow(audit_dt)), audit_dt[["epw_field"]])
    } else {
        integer()
    }

    # Build vectorized valid-observation cache and per-field health summaries
    # across the 12 key meteorological fields in one pass per column.
    field_summaries <- stats::setNames(
        vector("list", length(MORPH_WRITER_QA_FIELDS)),
        MORPH_WRITER_QA_FIELDS
    )
    valid_vectors <- stats::setNames(
        vector("list", length(MORPH_WRITER_QA_FIELDS)),
        MORPH_WRITER_QA_FIELDS
    )
    inherent_missing_key_total <- 0L

    for (field in MORPH_WRITER_QA_FIELDS) {
        spec <- EPW_FILE_FIELD_SPECS[[field]]
        val <- suppressWarnings(as.numeric(dt[[field]]))
        is_sentinel <- epw_file__is_missing_sentinel(val, spec)
        is_nonfinite <- !is.finite(val)
        is_valid <- !is_sentinel & !is_nonfinite

        valid_num <- val
        valid_num[!is_valid] <- NA_real_
        valid_vectors[[field]] <- valid_num

        missing_sentinel_hours <- as.integer(sum(is_sentinel))
        valid_hours <- as.integer(sum(is_valid))
        valid_rate <- if (n_rows > 0L) round(valid_hours / n_rows, 6L) else 0

        a_pos <- unname(audit_index[field])
        if (length(a_pos) == 1L && !is.na(a_pos)) {
            inherent_hrs <- as.integer(audit_dt[["inherent_missing"]][[a_pos]])
            repl_nf_hrs <- as.integer(audit_dt[["replaced_nonfinite"]][[a_pos]])
            repl_oor_hrs <- as.integer(
                audit_dt[["replaced_out_of_range"]][[a_pos]]
            )
            repl_sent_hrs <- if ("replaced_sentinel" %in% names(audit_dt)) {
                as.integer(audit_dt[["replaced_sentinel"]][[a_pos]])
            } else {
                0L
            }
            repl_tot_hrs <- as.integer(audit_dt[["replaced_total"]][[a_pos]])
        } else {
            inherent_hrs <- missing_sentinel_hours
            repl_nf_hrs <- 0L
            repl_oor_hrs <- 0L
            repl_sent_hrs <- 0L
            repl_tot_hrs <- 0L
        }
        inherent_missing_key_total <- inherent_missing_key_total + inherent_hrs

        field_summaries[[field]] <- list(
            total_hours = n_rows,
            valid_hours = valid_hours,
            valid_rate = valid_rate,
            missing_sentinel_hours = missing_sentinel_hours,
            inherent_missing_hours = inherent_hrs,
            replaced_nonfinite_hours = repl_nf_hrs,
            replaced_out_of_range_hours = repl_oor_hrs,
            replaced_sentinel_hours = repl_sent_hrs,
            replaced_total_hours = repl_tot_hrs
        )
    }

    # Capture every EPW field with newly replaced abnormal values (including
    # non-key EPW columns) so no write-time replacement is ever silently dropped.
    abnormal_replacement <- stats::setNames(list(), character())
    abnormal_replaced_nonfinite_total <- 0L
    abnormal_replaced_out_of_range_total <- 0L
    abnormal_replaced_sentinel_total <- 0L
    abnormal_replaced_total <- 0L
    if (!is.null(audit_dt) && nrow(audit_dt)) {
        has_sent_col <- "replaced_sentinel" %in% names(audit_dt)
        abnormal_replaced_nonfinite_total <- as.integer(sum(
            audit_dt[["replaced_nonfinite"]]
        ))
        abnormal_replaced_out_of_range_total <- as.integer(sum(
            audit_dt[["replaced_out_of_range"]]
        ))
        abnormal_replaced_sentinel_total <- if (isTRUE(has_sent_col)) {
            as.integer(sum(audit_dt[["replaced_sentinel"]]))
        } else {
            0L
        }
        abnormal_replaced_total <- as.integer(sum(audit_dt[["replaced_total"]]))
        triggered_idx <- which(audit_dt[["replaced_total"]] > 0L)
        if (length(triggered_idx)) {
            triggered_fields <- audit_dt[["epw_field"]][triggered_idx]
            abnormal_replacement <- stats::setNames(
                lapply(triggered_idx, function(idx) {
                    list(
                        inherent_missing_hours = as.integer(
                            audit_dt[["inherent_missing"]][[idx]]
                        ),
                        replaced_nonfinite_hours = as.integer(
                            audit_dt[["replaced_nonfinite"]][[idx]]
                        ),
                        replaced_out_of_range_hours = as.integer(
                            audit_dt[["replaced_out_of_range"]][[idx]]
                        ),
                        replaced_sentinel_hours = if (isTRUE(has_sent_col)) {
                            as.integer(audit_dt[["replaced_sentinel"]][[idx]])
                        } else {
                            0L
                        },
                        replaced_total_hours = as.integer(
                            audit_dt[["replaced_total"]][[idx]]
                        )
                    )
                }),
                triggered_fields
            )
        }
    }

    tdb <- valid_vectors[["dry_bulb_temperature"]]
    tdp <- valid_vectors[["dew_point_temperature"]]
    rh <- valid_vectors[["relative_humidity"]]
    pres <- valid_vectors[["atmospheric_pressure"]]
    ws <- valid_vectors[["wind_speed"]]
    ghi <- valid_vectors[["global_horizontal_radiation"]]
    dni <- valid_vectors[["direct_normal_radiation"]]
    dhi <- valid_vectors[["diffuse_horizontal_radiation"]]
    hir <- valid_vectors[["horizontal_infrared_radiation_intensity_from_sky"]]
    tsc <- valid_vectors[["total_sky_cover"]]
    osc <- valid_vectors[["opaque_sky_cover"]]
    pr <- valid_vectors[["liquid_precip_depth"]]

    # Evaluate physical plausibility solely on valid (non-sentinel) values so
    # baseline EPW missing codes never raise false physical warnings.
    physical_checks <- list(
        dew_point_exceeds_dry_bulb = as.integer(sum(
            !is.na(tdp) & !is.na(tdb) & (tdp > tdb + 1e-6)
        )),
        relative_humidity_out_of_range = as.integer(sum(
            !is.na(rh) & (rh < 0 | rh > 100)
        )),
        negative_global_horizontal_radiation = as.integer(sum(
            !is.na(ghi) & ghi < 0
        )),
        negative_direct_normal_radiation = as.integer(sum(
            !is.na(dni) & dni < 0
        )),
        negative_diffuse_horizontal_radiation = as.integer(sum(
            !is.na(dhi) & dhi < 0
        )),
        negative_horizontal_infrared_radiation = as.integer(sum(
            !is.na(hir) & hir < 0
        )),
        negative_wind_speed = as.integer(sum(!is.na(ws) & ws < 0)),
        negative_liquid_precip_depth = as.integer(sum(!is.na(pr) & pr < 0)),
        sky_cover_out_of_range = as.integer(sum(
            (!is.na(tsc) & (tsc < 0 | tsc > 10)) |
                (!is.na(osc) & (osc < 0 | osc > 10))
        )),
        atmospheric_pressure_out_of_range = as.integer(sum(
            !is.na(pres) & (pres < 31000 | pres > 120000)
        ))
    )
    physical_anomaly_total <- as.integer(sum(unlist(
        physical_checks,
        use.names = FALSE
    )))

    # Collect concise warning tokens for every newly triggered replacement
    # field and every non-zero physical anomaly check.
    warnings <- character()
    if (length(abnormal_replacement)) {
        warnings <- c(
            warnings,
            vapply(
                names(abnormal_replacement),
                function(field) {
                    sprintf(
                        "abnormal_replacement:%s (%dh)",
                        field,
                        abnormal_replacement[[field]]$replaced_total_hours
                    )
                },
                character(1L)
            )
        )
    }
    bad_phys <- names(physical_checks)[
        vapply(physical_checks, function(x) x > 0L, logical(1L))
    ]
    if (length(bad_phys)) {
        warnings <- c(
            warnings,
            vapply(
                bad_phys,
                function(check) {
                    sprintf(
                        "physical_check:%s (%dh)",
                        check,
                        physical_checks[[check]]
                    )
                },
                character(1L)
            )
        )
    }
    warning_count <- as.integer(length(warnings))
    qa_status <- if (warning_count > 0L) "warning" else "ok"

    list(
        schema_version = 1L,
        qa_status = qa_status,
        readback_verified = isTRUE(readback_verified),
        row_count = timeline$row_count,
        is_leap_year = timeline$is_leap_year,
        timeline_valid = timeline$timeline_valid,
        summary = list(
            warning_count = warning_count,
            abnormal_replaced_total = abnormal_replaced_total,
            abnormal_replaced_nonfinite_total = abnormal_replaced_nonfinite_total,
            abnormal_replaced_out_of_range_total = abnormal_replaced_out_of_range_total,
            abnormal_replaced_sentinel_total = abnormal_replaced_sentinel_total,
            inherent_missing_total = inherent_missing_key_total,
            physical_anomaly_total = physical_anomaly_total
        ),
        warnings = warnings,
        fields = field_summaries,
        abnormal_replacement = abnormal_replacement,
        physical_checks = physical_checks
    )
}
# }}}

# Serialize a lightweight QA summary list into deterministic compact JSON,
# preserving JSON array semantics for `warnings` and object semantics for
# `abnormal_replacement` even when empty or length 1.
# morph_writer__qa_json {{{
morph_writer__qa_json <- function(qa) {
    checkmate::assert_list(qa)
    payload <- qa
    payload$warnings <- I(as.character(qa$warnings))
    if (!length(payload$abnormal_replacement)) {
        payload$abnormal_replacement <- stats::setNames(list(), character())
    }
    as.character(jsonlite::toJSON(
        payload,
        auto_unbox = TRUE,
        null = "null",
        digits = 6L
    ))
}
# }}}

# Unpack scalar QA summary counts from persisted qa_json strings (aligned with
# morph_writer__qa_epw()) without failing on legacy NA or malformed records.
# morph_writer__qa_scalars {{{
morph_writer__qa_scalars <- function(qa_json) {
    n <- length(qa_json)
    warning_count <- rep.int(NA_integer_, n)
    abnormal_replaced <- rep.int(NA_integer_, n)
    physical_issues <- rep.int(NA_integer_, n)
    if (!n) {
        return(list(
            qa_warning_count = warning_count,
            qa_abnormal_replaced = abnormal_replaced,
            qa_physical_issues = physical_issues
        ))
    }
    valid_idx <- which(!is.na(qa_json) & nzchar(qa_json))
    for (i in valid_idx) {
        parsed <- tryCatch(
            jsonlite::fromJSON(qa_json[[i]], simplifyVector = TRUE),
            error = function(e) NULL
        )
        if (!is.list(parsed) || !is.list(parsed$summary)) {
            next
        }
        sm <- parsed$summary
        if (!is.null(sm$warning_count) && length(sm$warning_count)) {
            warning_count[[i]] <- suppressWarnings(as.integer(
                sm$warning_count[[1L]]
            ))
        }
        if (
            !is.null(sm$abnormal_replaced_total) &&
                length(sm$abnormal_replaced_total)
        ) {
            abnormal_replaced[[i]] <- suppressWarnings(as.integer(
                sm$abnormal_replaced_total[[1L]]
            ))
        }
        if (
            !is.null(sm$physical_anomaly_total) &&
                length(sm$physical_anomaly_total)
        ) {
            physical_issues[[i]] <- suppressWarnings(as.integer(
                sm$physical_anomaly_total[[1L]]
            ))
        }
    }
    list(
        qa_warning_count = warning_count,
        qa_abnormal_replaced = abnormal_replaced,
        qa_physical_issues = physical_issues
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

    # Audit and replace abnormal values on the raw numeric table BEFORE
    # EpwFile$set() normalizes integer columns with as.integer(), which would
    # otherwise collapse NaN/Inf in integer fields into plain NA_integer_ and
    # misclassify them as baseline-inherent missingness on missing baseline rows.
    filled <- epw_file_fill_abnormal(
        dt,
        missing = TRUE,
        out_of_range = TRUE,
        special = TRUE,
        copy = FALSE,
        baseline = template_spec$baseline_weather,
        audit = TRUE
    )

    new_epw <- epw_template$clone()
    suppressMessages(new_epw$drop_unit())
    suppressMessages(new_epw$set(filled$weather, fill_audit = filled$audit))
    # Header policies are evaluated from the hourly weather table supplied
    # here, keeping fresh and resumed EPW writes scientifically identical.
    epw_file__apply_morph_headers(new_epw, filled$weather, header_options)
    if (!is.null(case_label) && !is.na(case_label) && nzchar(case_label)) {
        new_epw$comment1(disclaimer_comment(case_label))
    }
    new_epw
}
# }}}

# Validate timeline integrity, save a materialized EpwFile via temporary-file
# readback verification before atomic publish, and produce the lightweight QA
# summary. Strictly aborts on timeline/row-count corruption or readback failure;
# abnormal replacements and physical warnings are audited without blocking.
# morph_writer__save_epw {{{
morph_writer__save_epw <- function(
    epw,
    output_path,
    overwrite = FALSE,
    return_qa = FALSE
) {
    checkmate::assert_r6(epw, "EpwFile")
    checkmate::assert_string(output_path, min.chars = 1L)
    checkmate::assert_flag(overwrite)
    checkmate::assert_flag(return_qa)
    # Fail fast before touching disk if row count or hourly calendar is broken.
    morph_writer__validate_timeline(epw$data())
    dir.create(dirname(output_path), recursive = TRUE, showWarnings = FALSE)
    epw$save(output_path, overwrite = overwrite, verify_readback = TRUE)
    if (!isTRUE(return_qa)) {
        return(invisible(output_path))
    }
    qa <- morph_writer__qa_epw(
        epw,
        fill_audit = epw$fill_audit(),
        readback_verified = TRUE
    )
    list(
        path = output_path,
        qa = qa,
        qa_json = morph_writer__qa_json(qa)
    )
}
# }}}

# vim: fdm=marker :
