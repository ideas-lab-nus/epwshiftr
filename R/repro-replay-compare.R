# Pure 3-tier numeric comparison, output pairing, and evidence-only drift
# attribution engine for `shift_replay()`.
#
# All functions in this module are pure over their inputs (no global state, no
# caller mutation) and operate strictly on file artifacts and validated Lock
# metadata without performing network requests or pipeline re-execution.

# Per-field physical default tolerances for EPW weather comparisons (matching
# all 28 numeric/integer weather fields in `EPW_FILE_FIELD_SPECS`), plus
# `.default` fallback for any additional numeric field.
REPRO_REPLAY_EPW_TOLERANCES <- c(
    dry_bulb_temperature = 0.01,
    dew_point_temperature = 0.01,
    relative_humidity = 0.1,
    atmospheric_pressure = 1.0,
    extraterrestrial_horizontal_radiation = 0.5,
    extraterrestrial_direct_normal_radiation = 0.5,
    horizontal_infrared_radiation_intensity_from_sky = 0.5,
    global_horizontal_radiation = 0.5,
    direct_normal_radiation = 0.5,
    diffuse_horizontal_radiation = 0.5,
    global_horizontal_illuminance = 10,
    direct_normal_illuminance = 10,
    diffuse_horizontal_illuminance = 10,
    zenith_luminance = 1,
    wind_direction = 0.5,
    wind_speed = 0.05,
    total_sky_cover = 0,
    opaque_sky_cover = 0,
    visibility = 0.1,
    ceiling_height = 1,
    present_weather_observation = 0,
    precipitable_water = 0.1,
    aerosol_optical_depth = 0.001,
    snow_depth = 0.1,
    days_since_last_snow = 0,
    albedo = 0.01,
    liquid_precip_depth = 0.05,
    liquid_precip_rate = 0.1,
    .default = 1e-4
)

REPRO_REPLAY_PARQUET_TOLERANCES <- c(.default = 1e-6)

# Dimension keys defining logical output identity across all native pipelines
# when exact `product_id` differs (e.g., upgraded inputs or recipes).
REPRO_REPLAY_LOGICAL_DIM_KEYS <- c(
    "source_id",
    "experiment_id",
    "variant_label",
    "grid_label",
    "period",
    "method",
    "transform_method",
    "scale",
    "reconstruction",
    "output_type",
    "sequence_id",
    "weather_year",
    "variable_id",
    "table_id",
    "frequency",
    "year",
    "aggregate_method",
    "product",
    "id"
)

# Resolve per-field numeric comparison tolerances for EPW or Parquet artifacts,
# validating optional scalar or named numeric overrides.
# repro_replay__default_tolerances {{{
repro_replay__default_tolerances <- function(
    artifact_type = c("epw", "parquet"),
    overrides = NULL
) {
    artifact_type <- match.arg(artifact_type)
    base <- if (identical(artifact_type, "epw")) {
        REPRO_REPLAY_EPW_TOLERANCES
    } else {
        REPRO_REPLAY_PARQUET_TOLERANCES
    }

    if (is.null(overrides)) {
        return(base)
    }

    if (!is.numeric(overrides)) {
        cli::cli_abort(
            "{.arg tolerances} must be NULL, a non-negative finite numeric scalar, or a named numeric vector."
        )
    }
    if (!length(overrides)) {
        return(base)
    }
    if (anyNA(overrides) || any(!is.finite(overrides)) || any(overrides < 0)) {
        cli::cli_abort(
            "{.arg tolerances} values must all be finite numbers >= 0."
        )
    }

    nms <- names(overrides)
    is_scalar_unnamed <- length(overrides) == 1L &&
        (is.null(nms) || is.na(nms[[1L]]) || !nzchar(nms[[1L]]))
    if (is_scalar_unnamed) {
        val <- as.numeric(overrides[[1L]])
        if (val == 0) {
            val <- 0
        }
        out <- base
        out[] <- val
        return(out)
    }

    if (is.null(nms) || anyNA(nms) || any(!nzchar(nms))) {
        cli::cli_abort(
            "{.arg tolerances} vector overrides must have non-empty names."
        )
    }
    if (anyDuplicated(nms) > 0L) {
        dup <- unique(nms[duplicated(nms)])
        cli::cli_abort(
            "{.arg tolerances} contains duplicate field name(s): {.field {dup}}."
        )
    }

    out <- base
    for (i in seq_along(overrides)) {
        val <- as.numeric(overrides[[i]])
        if (val == 0) {
            val <- 0
        }
        out[[nms[[i]]]] <- val
    }
    out
}
# }}}

# Look up the numeric tolerance for a single field/column with `.default`
# fallback.
# repro_replay__field_tolerance {{{
repro_replay__field_tolerance <- function(field, tols) {
    if (field %in% names(tols)) {
        return(as.numeric(tols[[field]]))
    }
    if (".default" %in% names(tols)) {
        return(as.numeric(tols[[".default"]]))
    }
    0
}
# }}}

# Compare two EPW files across hourly timeline alignment, missing-sentinel
# masks, and per-field numeric tolerances, ignoring header comments, timestamps,
# and platform line endings.
# repro_replay__compare_epw {{{
repro_replay__compare_epw <- function(
    orig_path,
    new_path,
    tolerances = NULL
) {
    checkmate::assert_string(orig_path, min.chars = 1L)
    checkmate::assert_string(new_path, min.chars = 1L)
    tols <- repro_replay__default_tolerances("epw", overrides = tolerances)

    orig_epw <- tryCatch(
        suppressWarnings(EpwFile$new(orig_path)),
        error = function(e) e
    )
    if (inherits(orig_epw, "error")) {
        return(list(
            equivalent = FALSE,
            max_abs_diff = NA_real_,
            max_abs_diff_field = NA_character_,
            message = sprintf(
                "Failed to parse original EPW '%s': %s",
                orig_path,
                conditionMessage(orig_epw)
            )
        ))
    }

    new_epw <- tryCatch(
        suppressWarnings(EpwFile$new(new_path)),
        error = function(e) e
    )
    if (inherits(new_epw, "error")) {
        return(list(
            equivalent = FALSE,
            max_abs_diff = NA_real_,
            max_abs_diff_field = NA_character_,
            message = sprintf(
                "Failed to parse replayed EPW '%s': %s",
                new_path,
                conditionMessage(new_epw)
            )
        ))
    }

    orig_dt <- orig_epw$data()
    new_dt <- new_epw$data()

    if (nrow(orig_dt) != nrow(new_dt)) {
        return(list(
            equivalent = FALSE,
            max_abs_diff = Inf,
            max_abs_diff_field = "timeline",
            message = sprintf(
                "EPW row count mismatch (original: %d, replay: %d).",
                nrow(orig_dt),
                nrow(new_dt)
            )
        ))
    }

    timeline_cols <- c("month", "day", "hour", "minute")
    for (col in timeline_cols) {
        if (
            !col %in% names(orig_dt) ||
                !col %in% names(new_dt) ||
                !identical(
                    as.integer(orig_dt[[col]]),
                    as.integer(new_dt[[col]])
                )
        ) {
            return(list(
                equivalent = FALSE,
                max_abs_diff = Inf,
                max_abs_diff_field = "timeline",
                message = sprintf(
                    "EPW timeline mismatch in column '%s'.",
                    col
                )
            ))
        }
    }

    fields <- names(EPW_FILE_FIELD_SPECS)
    overall_max_diff <- 0
    overall_max_field <- NA_character_
    overall_max_tol <- NA_real_

    n_viol <- 0L
    worst_viol_diff <- -1
    worst_viol_field <- NA_character_
    worst_viol_tol <- NA_real_

    for (field in fields) {
        if (!field %in% names(orig_dt) || !field %in% names(new_dt)) {
            return(list(
                equivalent = FALSE,
                max_abs_diff = Inf,
                max_abs_diff_field = field,
                message = sprintf("EPW weather field '%s' is missing.", field)
            ))
        }

        spec <- EPW_FILE_FIELD_SPECS[[field]]
        v_orig <- suppressWarnings(as.numeric(orig_dt[[field]]))
        v_new <- suppressWarnings(as.numeric(new_dt[[field]]))

        m_orig <- !is.finite(v_orig) |
            epw_file__is_missing_sentinel(v_orig, spec)
        m_new <- !is.finite(v_new) |
            epw_file__is_missing_sentinel(v_new, spec)

        if (!identical(m_orig, m_new)) {
            n_flip <- as.integer(sum(m_orig != m_new))
            return(list(
                equivalent = FALSE,
                max_abs_diff = Inf,
                max_abs_diff_field = field,
                message = sprintf(
                    "EPW missing-sentinel mask mismatch in field '%s' (%d hour(s) differ).",
                    field,
                    n_flip
                )
            ))
        }

        valid_idx <- which(!m_orig)
        diff_val <- if (!length(valid_idx)) {
            0
        } else {
            diffs <- abs(v_new[valid_idx] - v_orig[valid_idx])
            if (collapse::allNA(diffs)) {
                0
            } else {
                collapse::fmax(diffs, na.rm = TRUE)
            }
        }

        tol <- repro_replay__field_tolerance(field, tols)
        if (diff_val > overall_max_diff) {
            overall_max_diff <- diff_val
            overall_max_field <- field
            overall_max_tol <- tol
        }

        if (diff_val > tol) {
            n_viol <- n_viol + 1L
            if (diff_val > worst_viol_diff) {
                worst_viol_diff <- diff_val
                worst_viol_field <- field
                worst_viol_tol <- tol
            }
        }
    }

    if (n_viol > 0L) {
        return(list(
            equivalent = FALSE,
            max_abs_diff = worst_viol_diff,
            max_abs_diff_field = worst_viol_field,
            message = sprintf(
                "EPW field '%s' exceeded tolerance (max_abs_diff = %.6g > tol = %.6g; %d field(s) exceeded tolerance).",
                worst_viol_field,
                worst_viol_diff,
                worst_viol_tol,
                n_viol
            )
        ))
    }

    msg <- if (overall_max_diff == 0) {
        "EPW weather fields are numerically identical (header/formatting differences only)."
    } else {
        sprintf(
            "EPW weather fields are within tolerance (max_abs_diff = %.6g in '%s' <= tol = %.6g).",
            overall_max_diff,
            overall_max_field,
            overall_max_tol
        )
    }

    list(
        equivalent = TRUE,
        max_abs_diff = overall_max_diff,
        max_abs_diff_field = overall_max_field,
        message = msg
    )
}
# }}}

# Predicate identifying numeric value columns (excluding temporal classes that
# use double storage internally in R).
# repro_replay__is_numeric_col {{{
repro_replay__is_numeric_col <- function(v) {
    is.numeric(v) && !inherits(v, c("Date", "POSIXt", "difftime"))
}
# }}}

# Compare two non-numeric Parquet key columns for exact alignment (including NA
# masks and UTC epoch seconds for POSIXt).
# repro_replay__key_cols_equal {{{
repro_replay__key_cols_equal <- function(v_orig, v_new) {
    na_orig <- is.na(v_orig)
    na_new <- is.na(v_new)
    if (!identical(na_orig, na_new)) {
        return(FALSE)
    }
    valid <- which(!na_orig)
    if (!length(valid)) {
        return(TRUE)
    }
    a <- v_orig[valid]
    b <- v_new[valid]
    if (inherits(a, "POSIXt") && inherits(b, "POSIXt")) {
        return(identical(as.numeric(a), as.numeric(b)))
    }
    if (inherits(a, "Date") && inherits(b, "Date")) {
        return(identical(as.numeric(a), as.numeric(b)))
    }
    if (is.character(a) || is.factor(a) || is.character(b) || is.factor(b)) {
        return(identical(as.character(a), as.character(b)))
    }
    if (is.logical(a) && is.logical(b)) {
        return(identical(a, b))
    }
    identical(a, b)
}
# }}}

# Compare two Parquet artifacts via DuckDB `read_parquet()`, deterministically
# sorting by non-numeric and integer key columns, verifying schema, key, and NA
# mask equality, and evaluating numeric column differences against tolerance.
# repro_replay__compare_parquet {{{
repro_replay__compare_parquet <- function(
    orig_path,
    new_path,
    tolerances = NULL,
    conn = NULL
) {
    checkmate::assert_string(orig_path, min.chars = 1L)
    checkmate::assert_string(new_path, min.chars = 1L)
    tols <- repro_replay__default_tolerances("parquet", overrides = tolerances)

    own_conn <- is.null(conn)
    if (own_conn) {
        conn <- ddb_connect(":memory:")
        on.exit(
            if (ddb_is_valid(conn)) {
                ddb_disconnect(conn, shutdown = TRUE)
            },
            add = TRUE
        )
    }

    read_one <- function(p, label) {
        tryCatch(
            data.table::as.data.table(ddb_query(
                conn,
                sprintf(
                    "SELECT * FROM read_parquet(%s)",
                    ddb_literal(conn, store_normalize_path(p))
                )
            )),
            error = function(e) {
                structure(
                    list(
                        message = sprintf(
                            "Failed to read %s Parquet '%s': %s",
                            label,
                            p,
                            conditionMessage(e)
                        )
                    ),
                    class = "repro_replay_read_err"
                )
            }
        )
    }

    orig_dt <- read_one(orig_path, "original")
    if (inherits(orig_dt, "repro_replay_read_err")) {
        return(list(
            equivalent = FALSE,
            max_abs_diff = NA_real_,
            max_abs_diff_field = NA_character_,
            message = orig_dt$message
        ))
    }

    new_dt <- read_one(new_path, "replayed")
    if (inherits(new_dt, "repro_replay_read_err")) {
        return(list(
            equivalent = FALSE,
            max_abs_diff = NA_real_,
            max_abs_diff_field = NA_character_,
            message = new_dt$message
        ))
    }

    orig_cols <- names(orig_dt)
    new_cols <- names(new_dt)
    if (!identical(sort(orig_cols), sort(new_cols))) {
        missing_cols <- setdiff(orig_cols, new_cols)
        extra_cols <- setdiff(new_cols, orig_cols)
        return(list(
            equivalent = FALSE,
            max_abs_diff = Inf,
            max_abs_diff_field = "schema",
            message = sprintf(
                "Parquet column schema mismatch (missing: [%s], extra: [%s]).",
                paste(missing_cols, collapse = ", "),
                paste(extra_cols, collapse = ", ")
            )
        ))
    }

    if (nrow(orig_dt) != nrow(new_dt)) {
        return(list(
            equivalent = FALSE,
            max_abs_diff = Inf,
            max_abs_diff_field = "row_count",
            message = sprintf(
                "Parquet row count mismatch (original: %d, replay: %d).",
                nrow(orig_dt),
                nrow(new_dt)
            )
        ))
    }

    if (!nrow(orig_dt)) {
        return(list(
            equivalent = TRUE,
            max_abs_diff = 0,
            max_abs_diff_field = NA_character_,
            message = "Both Parquet files have 0 rows and identical schemas."
        ))
    }

    cols <- orig_cols
    is_num_orig <- vapply(
        cols,
        function(col) repro_replay__is_numeric_col(orig_dt[[col]]),
        logical(1L)
    )
    is_num_new <- vapply(
        cols,
        function(col) repro_replay__is_numeric_col(new_dt[[col]]),
        logical(1L)
    )
    type_mismatch <- which(is_num_orig != is_num_new)
    if (length(type_mismatch)) {
        bad_col <- cols[[type_mismatch[[1L]]]]
        return(list(
            equivalent = FALSE,
            max_abs_diff = Inf,
            max_abs_diff_field = bad_col,
            message = sprintf(
                "Parquet column '%s' type mismatch between original and replay.",
                bad_col
            )
        ))
    }

    key_cols <- cols[!is_num_orig]
    num_cols <- cols[is_num_orig]
    int_cols <- num_cols[vapply(
        num_cols,
        function(col) is.integer(orig_dt[[col]]) && is.integer(new_dt[[col]]),
        logical(1L)
    )]

    # Sort deterministically by non-numeric key columns followed by exact
    # integer coordinate/index columns (excluding list columns).
    sort_candidates <- c(key_cols, int_cols)
    sort_cols <- sort_candidates[vapply(
        sort_candidates,
        function(col) !is.list(orig_dt[[col]]) && !is.list(new_dt[[col]]),
        logical(1L)
    )]
    if (length(sort_cols)) {
        data.table::setorderv(orig_dt, sort_cols)
        data.table::setorderv(new_dt, sort_cols)
    }

    for (col in key_cols) {
        if (!repro_replay__key_cols_equal(orig_dt[[col]], new_dt[[col]])) {
            return(list(
                equivalent = FALSE,
                max_abs_diff = Inf,
                max_abs_diff_field = col,
                message = sprintf(
                    "Parquet key column '%s' values or missing masks differ.",
                    col
                )
            ))
        }
    }

    overall_max_diff <- 0
    overall_max_field <- NA_character_
    overall_max_tol <- NA_real_

    n_viol <- 0L
    worst_viol_diff <- -1
    worst_viol_field <- NA_character_
    worst_viol_tol <- NA_real_

    for (col in num_cols) {
        v_orig <- as.numeric(orig_dt[[col]])
        v_new <- as.numeric(new_dt[[col]])

        na_orig <- is.na(v_orig)
        na_new <- is.na(v_new)
        if (!identical(na_orig, na_new)) {
            return(list(
                equivalent = FALSE,
                max_abs_diff = Inf,
                max_abs_diff_field = col,
                message = sprintf(
                    "Parquet missing-value mask mismatch in column '%s'.",
                    col
                )
            ))
        }

        inf_orig <- is.infinite(v_orig)
        inf_new <- is.infinite(v_new)
        if (
            !identical(inf_orig, inf_new) ||
                (any(inf_orig) && !identical(v_orig[inf_orig], v_new[inf_new]))
        ) {
            return(list(
                equivalent = FALSE,
                max_abs_diff = Inf,
                max_abs_diff_field = col,
                message = sprintf(
                    "Parquet non-finite value mismatch in column '%s'.",
                    col
                )
            ))
        }

        fin_idx <- which(is.finite(v_orig) & is.finite(v_new))
        diff_val <- if (!length(fin_idx)) {
            0
        } else {
            diffs <- abs(v_new[fin_idx] - v_orig[fin_idx])
            if (collapse::allNA(diffs)) {
                0
            } else {
                collapse::fmax(diffs, na.rm = TRUE)
            }
        }

        tol <- repro_replay__field_tolerance(col, tols)
        if (diff_val > overall_max_diff) {
            overall_max_diff <- diff_val
            overall_max_field <- col
            overall_max_tol <- tol
        }

        if (diff_val > tol) {
            n_viol <- n_viol + 1L
            if (diff_val > worst_viol_diff) {
                worst_viol_diff <- diff_val
                worst_viol_field <- col
                worst_viol_tol <- tol
            }
        }
    }

    if (n_viol > 0L) {
        return(list(
            equivalent = FALSE,
            max_abs_diff = worst_viol_diff,
            max_abs_diff_field = worst_viol_field,
            message = sprintf(
                "Parquet column '%s' exceeded tolerance (max_abs_diff = %.6g > tol = %.6g; %d column(s) exceeded tolerance).",
                worst_viol_field,
                worst_viol_diff,
                worst_viol_tol,
                n_viol
            )
        ))
    }

    msg <- if (overall_max_diff == 0) {
        "Parquet tables are numerically identical (row order/encoding differences only)."
    } else {
        sprintf(
            "Parquet numeric columns are within tolerance (max_abs_diff = %.6g in '%s' <= tol = %.6g).",
            overall_max_diff,
            overall_max_field,
            overall_max_tol
        )
    }

    list(
        equivalent = TRUE,
        max_abs_diff = overall_max_diff,
        max_abs_diff_field = overall_max_field,
        message = msg
    )
}
# }}}

# Compute canonical logical output identity key from top-level identity and
# standardized dimension keys (ignoring NULL/NA/empty entries so omitted keys
# and JSON nulls compare identically).
# repro_replay__logical_output_key {{{
repro_replay__logical_output_key <- function(item) {
    dims_raw <- if (is.list(item$dimensions)) item$dimensions else list()
    dim_vals <- vector("list", length(REPRO_REPLAY_LOGICAL_DIM_KEYS))
    names(dim_vals) <- REPRO_REPLAY_LOGICAL_DIM_KEYS
    keep <- logical(length(REPRO_REPLAY_LOGICAL_DIM_KEYS))

    for (i in seq_along(REPRO_REPLAY_LOGICAL_DIM_KEYS)) {
        k <- REPRO_REPLAY_LOGICAL_DIM_KEYS[[i]]
        v <- dims_raw[[k]]
        if (is.null(v) || !length(v)) {
            next
        }
        if (is.numeric(v)) {
            num <- suppressWarnings(as.numeric(v[[1L]]))
            if (is.finite(num)) {
                if (num == 0) {
                    num <- 0
                }
                dim_vals[[i]] <- num
                keep[[i]] <- TRUE
            }
        } else {
            chr <- state__nonempty_chr1(v, default = NULL)
            if (!is.null(chr)) {
                dim_vals[[i]] <- chr
                keep[[i]] <- TRUE
            }
        }
    }

    payload <- list(
        pipeline = state__nonempty_chr1(item$pipeline, default = NULL),
        artifact_type = state__nonempty_chr1(
            item$artifact_type,
            default = NULL
        ),
        site_id = state__nonempty_chr1(item$site_id, default = NULL),
        dimensions = if (any(keep)) {
            dim_vals[keep]
        } else {
            stats::setNames(list(), character())
        }
    )
    product_id__canonical_json(payload)
}
# }}}

# Pair original lock outputs against newly produced lock outputs: first by exact
# `product_id`, then by logical output identity, and finally emitting any
# unmatched newly produced outputs (with `orig_item = NULL`).
# repro_replay__match_outputs {{{
repro_replay__match_outputs <- function(orig_lock, new_lock = NULL) {
    orig_outputs <- if (is.list(orig_lock) && is.list(orig_lock$outputs)) {
        orig_lock$outputs
    } else {
        list()
    }
    new_outputs <- if (is.list(new_lock) && is.list(new_lock$outputs)) {
        new_lock$outputs
    } else {
        list()
    }

    n_orig <- length(orig_outputs)
    n_new <- length(new_outputs)

    if (!n_orig && !n_new) {
        return(list())
    }

    orig_to_new <- integer(n_orig)
    match_types <- rep.int("missing", n_orig)
    matched_new <- logical(n_new)

    new_pids <- character(n_new)
    for (j in seq_len(n_new)) {
        new_pids[[j]] <- state__chr1(new_outputs[[j]]$product_id)
    }

    # Pass 1: exact `product_id` matching.
    for (i in seq_len(n_orig)) {
        pid <- state__chr1(orig_outputs[[i]]$product_id)
        if (is.na(pid)) {
            next
        }
        hits <- which(!matched_new & new_pids == pid)
        if (length(hits)) {
            j <- hits[[1L]]
            orig_to_new[[i]] <- j
            matched_new[[j]] <- TRUE
            match_types[[i]] <- "product_id"
        }
    }

    # Pass 2: logical output identity matching for remaining unmatched outputs.
    unmatched_orig <- which(orig_to_new == 0L)
    unmatched_new_idx <- which(!matched_new)
    if (length(unmatched_orig) && length(unmatched_new_idx)) {
        new_keys <- character(n_new)
        for (j in unmatched_new_idx) {
            new_keys[[j]] <- repro_replay__logical_output_key(new_outputs[[j]])
        }
        for (i in unmatched_orig) {
            okey <- repro_replay__logical_output_key(orig_outputs[[i]])
            hits <- which(!matched_new & new_keys == okey)
            if (length(hits)) {
                j <- hits[[1L]]
                orig_to_new[[i]] <- j
                matched_new[[j]] <- TRUE
                match_types[[i]] <- "logical"
            }
        }
    }

    extra_new <- which(!matched_new)
    n_total <- n_orig + length(extra_new)
    pairs <- vector("list", n_total)

    for (i in seq_len(n_orig)) {
        j <- orig_to_new[[i]]
        pairs[[i]] <- list(
            orig_item = orig_outputs[[i]],
            new_item = if (j > 0L) new_outputs[[j]] else NULL,
            match_type = match_types[[i]]
        )
    }

    for (k in seq_along(extra_new)) {
        j <- extra_new[[k]]
        pairs[[n_orig + k]] <- list(
            orig_item = NULL,
            new_item = new_outputs[[j]],
            match_type = "new"
        )
    }

    pairs
}
# }}}

# Return canonical lowercase string or NULL for drift-comparison signatures.
# repro_replay__norm_lower {{{
repro_replay__norm_lower <- function(x) {
    val <- state__nonempty_chr1(x, default = NULL)
    if (is.null(val)) NULL else tolower(val)
}
# }}}

# Filter `inputs$cmip6_files` to the files relevant to a specific output item
# and build a sorted vector of content-identity signatures (ignoring replica
# node metadata so cross-node replica failover does not fabricate drift).
# repro_replay__cmip6_signatures {{{
repro_replay__cmip6_signatures <- function(
    files,
    pipeline = NULL,
    dims = NULL
) {
    if (!is.list(files) || !length(files)) {
        return(character())
    }
    dims <- if (is.list(dims)) dims else list()
    d_src <- state__nonempty_chr1(dims$source_id, default = NULL)
    d_exp <- state__nonempty_chr1(dims$experiment_id, default = NULL)
    d_var_lbl <- state__nonempty_chr1(dims$variant_label, default = NULL)
    d_grid <- state__nonempty_chr1(dims$grid_label, default = NULL)
    d_var <- state__nonempty_chr1(dims$variable_id, default = NULL)
    d_tbl <- state__nonempty_chr1(dims$table_id, default = NULL)
    d_freq <- state__nonempty_chr1(dims$frequency, default = NULL)
    is_extract <- identical(pipeline, "extract_cmip6")

    sigs <- character(length(files))
    n_keep <- 0L
    for (i in seq_along(files)) {
        f <- files[[i]]
        if (!is.list(f)) {
            next
        }
        f_src <- state__nonempty_chr1(f$source_id, default = NULL)
        f_exp <- state__nonempty_chr1(f$experiment_id, default = NULL)
        f_var_lbl <- state__nonempty_chr1(f$variant_label, default = NULL)
        f_grid <- state__nonempty_chr1(f$grid_label, default = NULL)
        f_var <- state__nonempty_chr1(f$variable_id, default = NULL)
        f_tbl <- state__nonempty_chr1(f$table_id, default = NULL)
        f_freq <- state__nonempty_chr1(f$frequency, default = NULL)

        if (!is.null(d_src) && !is.null(f_src) && !identical(d_src, f_src)) {
            next
        }
        if (
            !is.null(d_var_lbl) &&
                !is.null(f_var_lbl) &&
                !identical(d_var_lbl, f_var_lbl)
        ) {
            next
        }
        if (
            !is.null(d_grid) && !is.null(f_grid) && !identical(d_grid, f_grid)
        ) {
            next
        }
        if (!is.null(d_exp) && !is.null(f_exp)) {
            # Future EPW transforms also depend on the model's historical
            # reference files alongside the target scenario files.
            exp_ok <- identical(d_exp, f_exp) ||
                (!is_extract && identical(f_exp, "historical"))
            if (!exp_ok) {
                next
            }
        }
        if (is_extract) {
            if (
                !is.null(d_var) && !is.null(f_var) && !identical(d_var, f_var)
            ) {
                next
            }
            if (
                !is.null(d_tbl) && !is.null(f_tbl) && !identical(d_tbl, f_tbl)
            ) {
                next
            }
            if (
                !is.null(d_freq) &&
                    !is.null(f_freq) &&
                    !identical(d_freq, f_freq)
            ) {
                next
            }
        }

        f_ds <- state__nonempty_chr1(f[["dataset_id"]], default = NULL)
        if (!is.null(f_ds)) {
            f_ds <- state__nonempty_chr1(
                repro_replay__strip_node_suffix(f_ds),
                default = NULL
            )
        }
        f_inst <- state__nonempty_chr1(f[["instance_id"]], default = NULL)
        if (!is.null(f_inst)) {
            f_inst <- state__nonempty_chr1(
                repro_replay__strip_node_suffix(f_inst),
                default = NULL
            )
        }
        f_ver <- state__nonempty_chr1(f[["version"]], default = NULL)
        if (!is.null(f_ver)) {
            f_ver <- state__nonempty_chr1(
                repro_replay__norm_version(f_ver),
                default = NULL
            )
        }
        f_track <- state__nonempty_chr1(f[["tracking_id"]], default = NULL)
        f_csum <- repro_replay__norm_lower(f[["checksum"]])
        # Runtime `file_key` is store/mode dependent (e.g., `subset_blocks` vs
        # full-file download across fresh stores); exclude it whenever any
        # scientific or content identity is present, using it only as fallback.
        has_sci_id <- !is.null(f_track) ||
            !is.null(f_csum) ||
            !is.null(f_inst) ||
            !is.null(f_ds)
        f_key <- if (has_sci_id) {
            NULL
        } else {
            state__nonempty_chr1(f[["file_key"]], default = NULL)
        }

        n_keep <- n_keep + 1L
        sigs[[n_keep]] <- product_id__canonical_json(list(
            file_key = f_key,
            dataset_id = f_ds,
            instance_id = f_inst,
            version = f_ver,
            tracking_id = f_track,
            checksum = f_csum,
            checksum_type = repro_replay__norm_lower(f[["checksum_type"]]),
            size = repro__int_or_null(f[["size"]], lower = 0L),
            variable_id = f_var,
            source_id = f_src,
            experiment_id = f_exp,
            variant_label = f_var_lbl,
            grid_label = f_grid
        ))
    }

    if (!n_keep) {
        return(character())
    }
    sigs <- sigs[seq_len(n_keep)]
    sigs[order(sigs, method = "radix")]
}
# }}}

# Resolve the baseline EPW SHA-256 fingerprint for a site from an output item
# or `lock$inputs$baseline_epws` (or across all sites when `site_id` is NULL).
# repro_replay__baseline_signature {{{
repro_replay__baseline_signature <- function(
    lock,
    item = NULL,
    site_id = NULL
) {
    if (!is.null(site_id)) {
        item_sha <- if (is.list(item)) {
            repro__sha256_or_null(item$baseline_epw_sha256)
        } else {
            NULL
        }
        if (!is.null(item_sha)) {
            return(item_sha)
        }
        baselines <- if (
            is.list(lock$inputs) && is.list(lock$inputs$baseline_epws)
        ) {
            lock$inputs$baseline_epws
        } else {
            list()
        }
        for (b in baselines) {
            if (
                is.list(b) &&
                    identical(
                        state__nonempty_chr1(b$site_id, default = NULL),
                        site_id
                    )
            ) {
                return(repro__sha256_or_null(b$sha256))
            }
        }
        return(NULL)
    }

    baselines <- if (
        is.list(lock$inputs) && is.list(lock$inputs$baseline_epws)
    ) {
        lock$inputs$baseline_epws
    } else {
        list()
    }
    if (!length(baselines)) {
        return(NULL)
    }
    sigs <- character(length(baselines))
    n_keep <- 0L
    for (b in baselines) {
        if (!is.list(b)) {
            next
        }
        n_keep <- n_keep + 1L
        sigs[[n_keep]] <- product_id__canonical_json(list(
            site_id = state__nonempty_chr1(b$site_id, default = NULL),
            sha256 = repro__sha256_or_null(b$sha256)
        ))
    }
    if (!n_keep) {
        return(NULL)
    }
    sigs <- sigs[seq_len(n_keep)]
    sigs[order(sigs, method = "radix")]
}
# }}}

# Build a sorted signature vector of `(site_id, year, sha256)` entries from
# `lock$inputs$input_epws` (optionally scoped to `site_id`).
# repro_replay__input_epws_signatures {{{
repro_replay__input_epws_signatures <- function(lock, site_id = NULL) {
    entries <- if (is.list(lock$inputs) && is.list(lock$inputs$input_epws)) {
        lock$inputs$input_epws
    } else {
        list()
    }
    if (!length(entries)) {
        return(character())
    }
    sigs <- character(length(entries))
    n_keep <- 0L
    for (entry in entries) {
        if (!is.list(entry)) {
            next
        }
        e_sid <- state__nonempty_chr1(entry$site_id, default = NULL)
        if (
            !is.null(site_id) && !is.null(e_sid) && !identical(e_sid, site_id)
        ) {
            next
        }
        n_keep <- n_keep + 1L
        sigs[[n_keep]] <- product_id__canonical_json(list(
            site_id = e_sid,
            year = repro__int_or_null(entry$year),
            sha256 = repro__sha256_or_null(entry$sha256)
        ))
    }
    if (!n_keep) {
        return(character())
    }
    sigs <- sigs[seq_len(n_keep)]
    sigs[order(sigs, method = "radix")]
}
# }}}

# Build a canonical signature of `lock$inputs$reanalysis` (scoped to `site_id`
# when per-site records are present, ignoring local `filename_hint`).
# repro_replay__reanalysis_signature {{{
repro_replay__reanalysis_signature <- function(lock, site_id = NULL) {
    re <- if (is.list(lock$inputs) && is.list(lock$inputs$reanalysis)) {
        lock$inputs$reanalysis
    } else {
        NULL
    }
    if (is.null(re)) {
        return(NULL)
    }

    site_sig <- NULL
    if (is.list(re$sites) && length(re$sites)) {
        site_buf <- character(length(re$sites))
        n_s <- 0L
        for (s in re$sites) {
            if (!is.list(s)) {
                next
            }
            s_id <- state__nonempty_chr1(s$site_id, default = NULL)
            if (!is.null(site_id) && !identical(s_id, site_id)) {
                next
            }
            n_s <- n_s + 1L
            site_buf[[n_s]] <- product_id__canonical_json(list(
                site_id = s_id,
                elevation_source = state__nonempty_chr1(
                    s$elevation_source,
                    default = NULL
                ),
                elevation_m = repro__num_or_null(s$elevation_m),
                geopotential_asset_sha256 = repro__sha256_or_null(
                    s$geopotential_asset_sha256
                ),
                spatial = s$spatial
            ))
        }
        if (n_s > 0L) {
            site_sig <- site_buf[seq_len(n_s)]
            site_sig <- site_sig[order(site_sig, method = "radix")]
        }
    }

    asset_sig <- character()
    if (is.list(re$assets) && length(re$assets)) {
        a_buf <- character(length(re$assets))
        n_a <- 0L
        for (a in re$assets) {
            if (!is.list(a)) {
                next
            }
            n_a <- n_a + 1L
            a_buf[[n_a]] <- product_id__canonical_json(list(
                role = state__nonempty_chr1(a$role, default = NULL),
                sha256 = repro__sha256_or_null(a$sha256)
            ))
        }
        if (n_a > 0L) {
            asset_sig <- a_buf[seq_len(n_a)]
            asset_sig <- asset_sig[order(asset_sig, method = "radix")]
        }
    }

    product_id__canonical_json(list(
        product = state__nonempty_chr1(re$product, default = NULL),
        access = state__nonempty_chr1(re$access, default = NULL),
        dataset_id = state__nonempty_chr1(re$dataset_id, default = NULL),
        extraction_method = state__nonempty_chr1(
            re$extraction_method,
            default = NULL
        ),
        elevation_source = state__nonempty_chr1(
            re$elevation_source,
            default = NULL
        ),
        elevation_m = repro__num_or_null(re$elevation_m),
        geopotential_asset_sha256 = repro__sha256_or_null(
            re$geopotential_asset_sha256
        ),
        spatial = re$spatial,
        sites = site_sig,
        assets = asset_sig
    ))
}
# }}}

# Build a canonical signature for package & recipe state (package version/commit,
# resolved transform recipe/config/options, reanalysis implementation/options,
# and aggregate fn_hash/options — intentionally excluding data-dependent
# `selected_years` / `selected_months`).
# repro_replay__package_recipe_signature {{{
repro_replay__package_recipe_signature <- function(lock, item_method = NULL) {
    env <- if (is.list(lock$environment)) lock$environment else list()
    rex <- if (is.list(lock$resolved_execution)) {
        lock$resolved_execution
    } else {
        list()
    }

    tr_list <- if (is.list(rex$transforms)) rex$transforms else list()
    if (!is.null(item_method) && length(tr_list) > 1L) {
        matched <- vapply(
            tr_list,
            function(tr) {
                is.list(tr) &&
                    identical(
                        state__nonempty_chr1(tr$name, default = NULL),
                        item_method
                    )
            },
            logical(1L)
        )
        if (any(matched)) {
            tr_list <- tr_list[matched]
        }
    }
    tr_sigs <- character(length(tr_list))
    n_tr <- 0L
    for (tr in tr_list) {
        if (!is.list(tr)) {
            next
        }
        n_tr <- n_tr + 1L
        tr_sigs[[n_tr]] <- product_id__canonical_json(list(
            name = state__nonempty_chr1(tr$name, default = NULL),
            backend = state__nonempty_chr1(tr$backend, default = NULL),
            profile = state__nonempty_chr1(tr$profile, default = NULL),
            recipe_version = state__nonempty_chr1(
                tr$recipe_version,
                default = NULL
            ),
            config_hash = state__nonempty_chr1(
                tr$config_hash,
                default = NULL
            ),
            options = tr$options,
            methods = tr$methods,
            stochastic_seeds = tr$stochastic_seeds
        ))
    }
    tr_sigs <- if (n_tr > 0L) {
        s <- tr_sigs[seq_len(n_tr)]
        s[order(s, method = "radix")]
    } else {
        character()
    }

    re_opts <- if (is.list(rex$reanalysis_options)) {
        list(
            leap_day = state__nonempty_chr1(
                rex$reanalysis_options$leap_day,
                default = NULL
            ),
            start_day = state__nonempty_chr1(
                rex$reanalysis_options$start_day,
                default = NULL
            ),
            precipitation = state__nonempty_chr1(
                rex$reanalysis_options$precipitation,
                default = NULL
            ),
            extraction_method = state__nonempty_chr1(
                rex$reanalysis_options$extraction_method,
                default = NULL
            ),
            implementation_sha256 = repro__sha256_or_null(
                rex$reanalysis_options$implementation_sha256
            )
        )
    } else {
        NULL
    }

    agg_opts <- if (is.list(rex$aggregate)) {
        list(
            method = state__nonempty_chr1(rex$aggregate$method, default = NULL),
            id = state__nonempty_chr1(rex$aggregate$id, default = NULL),
            fn_hash = state__nonempty_chr1(
                rex$aggregate$fn_hash,
                default = NULL
            ),
            selection_mode = state__nonempty_chr1(
                rex$aggregate$selection_mode,
                default = NULL
            ),
            weights = rex$aggregate$weights,
            requested_weights = rex$aggregate$requested_weights,
            boundary_smoothing_hours = repro__int_or_null(
                rex$aggregate$boundary_smoothing_hours,
                lower = 0L
            ),
            options = rex$aggregate$options
        )
    } else {
        NULL
    }

    product_id__canonical_json(list(
        epwshiftr_version = state__nonempty_chr1(
            env$epwshiftr_version,
            default = NULL
        ),
        source_commit = state__nonempty_chr1(
            env$source_commit,
            default = NULL
        ),
        transforms = tr_sigs,
        reanalysis_options = re_opts,
        aggregate = agg_opts
    ))
}
# }}}

# Build a canonical signature for runtime environment metadata (R version,
# platform, OS, architecture, and dependency versions — excluding
# `epwshiftr_version` and `source_commit`, which belong to `package_or_recipe`).
# repro_replay__environment_signature {{{
repro_replay__environment_signature <- function(lock) {
    env <- if (is.list(lock$environment)) lock$environment else list()
    product_id__canonical_json(list(
        r_version = state__nonempty_chr1(env$r_version, default = NULL),
        platform = state__nonempty_chr1(env$platform, default = NULL),
        os = state__nonempty_chr1(env$os, default = NULL),
        arch = state__nonempty_chr1(env$arch, default = NULL),
        dependencies = env$dependencies
    ))
}
# }}}

# Compute evidence-only drift causes between `orig_lock` and `new_lock` for a
# specific output pair. Never fabricates or speculates causes: returns empty
# `character()` when no recorded input, recipe, environment, or spec change is
# detected.
# repro_replay__attribute_drift {{{
repro_replay__attribute_drift <- function(
    orig_lock,
    new_lock,
    orig_item = NULL,
    new_item = NULL
) {
    if (!is.list(orig_lock) || !is.list(new_lock)) {
        return(character())
    }

    pipeline <- state__nonempty_chr1(
        state__coalesce(
            if (is.list(new_item)) new_item$pipeline else NULL,
            state__coalesce(
                if (is.list(orig_item)) orig_item$pipeline else NULL,
                state__coalesce(new_lock$pipeline, orig_lock$pipeline)
            )
        ),
        default = NULL
    )
    site_id <- state__nonempty_chr1(
        state__coalesce(
            if (is.list(new_item)) new_item$site_id else NULL,
            if (is.list(orig_item)) orig_item$site_id else NULL
        ),
        default = NULL
    )
    dims <- state__coalesce(
        if (is.list(new_item) && is.list(new_item$dimensions)) {
            new_item$dimensions
        } else {
            NULL
        },
        if (is.list(orig_item) && is.list(orig_item$dimensions)) {
            orig_item$dimensions
        } else {
            NULL
        }
    )
    item_method <- if (is.list(dims)) {
        state__nonempty_chr1(
            state__coalesce(dims$method, dims$transform_method),
            default = NULL
        )
    } else {
        NULL
    }

    causes <- character(7L)
    n_causes <- 0L

    # 1. upstream_climate_file
    orig_cmip <- repro_replay__cmip6_signatures(
        if (is.list(orig_lock$inputs)) orig_lock$inputs$cmip6_files else NULL,
        pipeline = pipeline,
        dims = dims
    )
    new_cmip <- repro_replay__cmip6_signatures(
        if (is.list(new_lock$inputs)) new_lock$inputs$cmip6_files else NULL,
        pipeline = pipeline,
        dims = dims
    )
    if (!identical(orig_cmip, new_cmip)) {
        n_causes <- n_causes + 1L
        causes[[n_causes]] <- "upstream_climate_file"
    }

    # 2. baseline_epw
    orig_base <- repro_replay__baseline_signature(
        orig_lock,
        item = orig_item,
        site_id = site_id
    )
    new_base <- repro_replay__baseline_signature(
        new_lock,
        item = new_item,
        site_id = site_id
    )
    if (
        (!is.null(orig_base) || !is.null(new_base)) &&
            !identical(orig_base, new_base)
    ) {
        n_causes <- n_causes + 1L
        causes[[n_causes]] <- "baseline_epw"
    }

    # 3. input_epws
    orig_in_epw <- repro_replay__input_epws_signatures(
        orig_lock,
        site_id = site_id
    )
    new_in_epw <- repro_replay__input_epws_signatures(
        new_lock,
        site_id = site_id
    )
    if (!identical(orig_in_epw, new_in_epw)) {
        n_causes <- n_causes + 1L
        causes[[n_causes]] <- "input_epws"
    }

    # 4. reanalysis_input
    orig_re <- repro_replay__reanalysis_signature(orig_lock, site_id = site_id)
    new_re <- repro_replay__reanalysis_signature(new_lock, site_id = site_id)
    if (!identical(orig_re, new_re)) {
        n_causes <- n_causes + 1L
        causes[[n_causes]] <- "reanalysis_input"
    }

    # 5. package_or_recipe
    orig_pkg <- repro_replay__package_recipe_signature(
        orig_lock,
        item_method = item_method
    )
    new_pkg <- repro_replay__package_recipe_signature(
        new_lock,
        item_method = item_method
    )
    if (!identical(orig_pkg, new_pkg)) {
        n_causes <- n_causes + 1L
        causes[[n_causes]] <- "package_or_recipe"
    }

    # 6. environment
    orig_env <- repro_replay__environment_signature(orig_lock)
    new_env <- repro_replay__environment_signature(new_lock)
    if (!identical(orig_env, new_env)) {
        n_causes <- n_causes + 1L
        causes[[n_causes]] <- "environment"
    }

    # 7. spec_modified
    orig_spec_sha <- repro__sha256_or_null(orig_lock$spec_sha256)
    new_spec_sha <- repro__sha256_or_null(new_lock$spec_sha256)
    if (
        !is.null(orig_spec_sha) &&
            !is.null(new_spec_sha) &&
            !identical(orig_spec_sha, new_spec_sha)
    ) {
        n_causes <- n_causes + 1L
        causes[[n_causes]] <- "spec_modified"
    }

    if (!n_causes) {
        return(character())
    }
    causes[seq_len(n_causes)]
}
# }}}

# Construct an empty, fully typed 13-column `shift_replay_result` data.table.
# repro_replay__empty_result {{{
repro_replay__empty_result <- function() {
    data.table::data.table(
        product_id = character(),
        original_product_id = character(),
        pipeline = character(),
        site_id = character(),
        classification = character(),
        expected_sha256 = character(),
        actual_sha256 = character(),
        max_abs_diff = numeric(),
        max_abs_diff_field = character(),
        drift_causes = list(),
        qa_status = character(),
        path = character(),
        message = character()
    )
}
# }}}

# Single canonical row constructor for `shift_replay_result` tables. Wraps
# `drift_causes` in a length-1 list so `data.table::rbindlist()` preserves the
# list-column of character vectors cleanly.
# repro_replay__row {{{
repro_replay__row <- function(
    product_id = NA_character_,
    original_product_id = NA_character_,
    pipeline = NA_character_,
    site_id = NA_character_,
    classification,
    expected_sha256 = NA_character_,
    actual_sha256 = NA_character_,
    max_abs_diff = NA_real_,
    max_abs_diff_field = NA_character_,
    drift_causes = character(),
    qa_status = NA_character_,
    path = NA_character_,
    message = NA_character_
) {
    causes_vec <- if (is.null(drift_causes) || !length(drift_causes)) {
        character()
    } else {
        as.character(unlist(drift_causes, use.names = FALSE))
    }
    list(
        product_id = state__chr1(product_id),
        original_product_id = state__chr1(original_product_id),
        pipeline = state__chr1(pipeline),
        site_id = state__chr1(site_id),
        classification = state__chr1(classification),
        expected_sha256 = state__chr1(expected_sha256),
        actual_sha256 = state__chr1(actual_sha256),
        max_abs_diff = as.numeric(max_abs_diff)[[1L]],
        max_abs_diff_field = state__chr1(max_abs_diff_field),
        drift_causes = list(causes_vec),
        qa_status = state__chr1(qa_status),
        path = state__chr1(path),
        message = state__chr1(message)
    )
}
# }}}

# Build the complete, 0-row-safe `shift_replay_result` data.table with exact
# 13-column schema and 9 attributes by pairing original and replayed lock
# outputs, evaluating 3-tier classification (`bit_exact`,
# `numerically_equivalent`, `materially_drifted`, `missing`), and attaching
# evidence-only drift attribution.
# repro_replay__build_result {{{
repro_replay__build_result <- function(
    orig_lock,
    new_lock = NULL,
    mode = "strict",
    original_lock_sha256,
    new_lock_sha256 = NA_character_,
    spec_sha256,
    new_lock_path = NA_character_,
    new_dir = NULL,
    reference_dir = NULL,
    files = NULL,
    tolerances = NULL
) {
    checkmate::assert_string(mode, min.chars = 1L)
    checkmate::assert_string(original_lock_sha256, min.chars = 1L)
    checkmate::assert_string(spec_sha256, min.chars = 1L)
    checkmate::assert_string(new_dir, min.chars = 1L, null.ok = TRUE)
    checkmate::assert_string(reference_dir, min.chars = 1L, null.ok = TRUE)
    files <- repro_verify__validate_files(files)
    if (!is.null(tolerances)) {
        repro_replay__default_tolerances("epw", overrides = tolerances)
    }

    pipeline <- state__chr1(state__coalesce(
        if (is.list(orig_lock)) orig_lock$pipeline else NULL,
        if (is.list(new_lock)) new_lock$pipeline else NULL
    ))

    pairs <- repro_replay__match_outputs(orig_lock, new_lock)

    ddb_conn <- NULL
    on.exit(
        if (!is.null(ddb_conn) && ddb_is_valid(ddb_conn)) {
            ddb_disconnect(ddb_conn, shutdown = TRUE)
        },
        add = TRUE
    )
    get_ddb_conn <- function() {
        if (is.null(ddb_conn)) {
            ddb_conn <<- ddb_connect(":memory:")
        }
        ddb_conn
    }

    n_pairs <- length(pairs)
    pair_rows <- vector("list", n_pairs)

    for (i in seq_len(n_pairs)) {
        pr <- pairs[[i]]
        orig_item <- pr$orig_item
        new_item <- pr$new_item

        causes <- repro_replay__attribute_drift(
            orig_lock = orig_lock,
            new_lock = new_lock,
            orig_item = orig_item,
            new_item = new_item
        )

        row_pipe <- state__chr1(state__coalesce(
            if (is.list(new_item)) new_item$pipeline else NULL,
            state__coalesce(
                if (is.list(orig_item)) orig_item$pipeline else NULL,
                pipeline
            )
        ))
        row_site <- state__chr1(state__coalesce(
            if (is.list(new_item)) new_item$site_id else NULL,
            if (is.list(orig_item)) orig_item$site_id else NULL
        ))
        orig_pid <- if (is.list(orig_item)) {
            state__chr1(orig_item$product_id)
        } else {
            NA_character_
        }
        new_pid <- if (is.list(new_item)) {
            state__chr1(new_item$product_id)
        } else {
            NA_character_
        }
        exp_sha <- if (is.list(orig_item)) {
            tolower(state__chr1(orig_item$sha256))
        } else {
            NA_character_
        }
        act_sha <- if (is.list(new_item)) {
            tolower(state__chr1(new_item$sha256))
        } else {
            NA_character_
        }
        qa_status <- if (is.list(new_item) && is.list(new_item$qa)) {
            state__chr1(new_item$qa$status)
        } else {
            NA_character_
        }

        if (is.null(new_item)) {
            pair_rows[[i]] <- repro_replay__row(
                product_id = NA_character_,
                original_product_id = orig_pid,
                pipeline = row_pipe,
                site_id = row_site,
                classification = "missing",
                expected_sha256 = exp_sha,
                actual_sha256 = NA_character_,
                max_abs_diff = NA_real_,
                max_abs_diff_field = NA_character_,
                drift_causes = causes,
                qa_status = NA_character_,
                path = NA_character_,
                message = sprintf(
                    "Expected output '%s' was not produced during replay.",
                    orig_pid
                )
            )
            next
        }

        new_path <- if (!is.null(new_dir)) {
            repro_verify__resolve_path(
                new_item,
                base_dir = new_dir,
                files = NULL
            )
        } else {
            NA_character_
        }

        if (is.null(orig_item)) {
            pair_rows[[i]] <- repro_replay__row(
                product_id = new_pid,
                original_product_id = NA_character_,
                pipeline = row_pipe,
                site_id = row_site,
                classification = "materially_drifted",
                expected_sha256 = NA_character_,
                actual_sha256 = act_sha,
                max_abs_diff = NA_real_,
                max_abs_diff_field = NA_character_,
                drift_causes = causes,
                qa_status = qa_status,
                path = new_path,
                message = sprintf(
                    "Newly produced output '%s' has no matching entry in original lock.",
                    new_pid
                )
            )
            next
        }

        if (!is.na(exp_sha) && !is.na(act_sha) && identical(act_sha, exp_sha)) {
            pair_rows[[i]] <- repro_replay__row(
                product_id = new_pid,
                original_product_id = orig_pid,
                pipeline = row_pipe,
                site_id = row_site,
                classification = "bit_exact",
                expected_sha256 = exp_sha,
                actual_sha256 = act_sha,
                max_abs_diff = 0,
                max_abs_diff_field = NA_character_,
                drift_causes = causes,
                qa_status = qa_status,
                path = new_path,
                message = NA_character_
            )
            next
        }

        # SHA-256 differs: attempt numeric comparison against the original
        # artifact on disk when available.
        orig_path <- if (
            !is.null(reference_dir) ||
                (!is.null(files) &&
                    length(files) > 0L &&
                    !is.na(orig_pid) &&
                    orig_pid %in% names(files))
        ) {
            repro_verify__resolve_path(
                orig_item,
                base_dir = reference_dir,
                files = files
            )
        } else {
            NA_character_
        }
        orig_ok <- !is.na(orig_path) &&
            file.exists(orig_path) &&
            !dir.exists(orig_path)
        new_ok <- !is.na(new_path) &&
            file.exists(new_path) &&
            !dir.exists(new_path)

        atype <- state__chr1(state__coalesce(
            new_item$artifact_type,
            orig_item$artifact_type
        ))

        if (!orig_ok) {
            pair_rows[[i]] <- repro_replay__row(
                product_id = new_pid,
                original_product_id = orig_pid,
                pipeline = row_pipe,
                site_id = row_site,
                classification = "materially_drifted",
                expected_sha256 = exp_sha,
                actual_sha256 = act_sha,
                max_abs_diff = NA_real_,
                max_abs_diff_field = NA_character_,
                drift_causes = causes,
                qa_status = qa_status,
                path = new_path,
                message = "SHA-256 differs and original artifact is unavailable on disk for numeric comparison."
            )
            next
        }

        if (!new_ok) {
            pair_rows[[i]] <- repro_replay__row(
                product_id = new_pid,
                original_product_id = orig_pid,
                pipeline = row_pipe,
                site_id = row_site,
                classification = "materially_drifted",
                expected_sha256 = exp_sha,
                actual_sha256 = act_sha,
                max_abs_diff = NA_real_,
                max_abs_diff_field = NA_character_,
                drift_causes = causes,
                qa_status = qa_status,
                path = new_path,
                message = "SHA-256 differs and replayed artifact is unavailable on disk for numeric comparison."
            )
            next
        }

        cmp <- if (identical(atype, "epw")) {
            repro_replay__compare_epw(
                orig_path = orig_path,
                new_path = new_path,
                tolerances = tolerances
            )
        } else if (identical(atype, "parquet")) {
            repro_replay__compare_parquet(
                orig_path = orig_path,
                new_path = new_path,
                tolerances = tolerances,
                conn = get_ddb_conn()
            )
        } else {
            list(
                equivalent = FALSE,
                max_abs_diff = NA_real_,
                max_abs_diff_field = NA_character_,
                message = sprintf(
                    "SHA-256 differs and numeric comparison is unsupported for artifact_type '%s'.",
                    atype
                )
            )
        }

        cls <- if (isTRUE(cmp$equivalent)) {
            "numerically_equivalent"
        } else {
            "materially_drifted"
        }

        pair_rows[[i]] <- repro_replay__row(
            product_id = new_pid,
            original_product_id = orig_pid,
            pipeline = row_pipe,
            site_id = row_site,
            classification = cls,
            expected_sha256 = exp_sha,
            actual_sha256 = act_sha,
            max_abs_diff = cmp$max_abs_diff,
            max_abs_diff_field = cmp$max_abs_diff_field,
            drift_causes = causes,
            qa_status = qa_status,
            path = new_path,
            message = cmp$message
        )
    }

    res <- if (n_pairs > 0L) {
        data.table::rbindlist(pair_rows, use.names = TRUE)
    } else {
        repro_replay__empty_result()
    }

    all_bit_exact <- all(res[["classification"]] == "bit_exact")
    all_equivalent <- all(
        res[["classification"]] %in% c("bit_exact", "numerically_equivalent")
    )

    data.table::setattr(
        res,
        "class",
        c("shift_replay_result", "data.table", "data.frame")
    )
    data.table::setattr(res, "mode", mode)
    data.table::setattr(res, "pipeline", pipeline)
    data.table::setattr(res, "original_lock_sha256", original_lock_sha256)
    data.table::setattr(res, "new_lock_sha256", state__chr1(new_lock_sha256))
    data.table::setattr(res, "spec_sha256", spec_sha256)
    data.table::setattr(res, "new_lock", new_lock)
    data.table::setattr(res, "new_lock_path", state__chr1(new_lock_path))
    data.table::setattr(res, "all_bit_exact", all_bit_exact)
    data.table::setattr(res, "all_equivalent", all_equivalent)

    res
}
# }}}

# vim: fdm=marker :
