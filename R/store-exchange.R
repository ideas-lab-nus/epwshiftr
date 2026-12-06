# Exchange completed extraction metadata without copying weather files or opening
# another coordinator's live DuckDB manifest. File workers use independent child
# stores under the annual owner's store root. Receivers supply local paths to
# already synchronized, immutable Parquet artifacts inside that same root.

STORE_EXCHANGE_PLAN_COLS <- STATE_STORE_EXCHANGE_PLAN_COLS
STORE_EXCHANGE_FILE_COLS <- STATE_STORE_EXCHANGE_FILE_COLS

store_exchange__write_receipt <- function(receipt, path, label) {
    # Never replace a prior receipt; its SHA is a durable transfer identity.
    if (file.exists(path)) {
        cli::cli_abort("{label} receipt already exists.")
    }
    state__write_json_atomic(
        receipt,
        path,
        auto_unbox = FALSE,
        digits = NA,
        null = "null",
        na = "null",
        allow_copy = FALSE,
        error_message = sprintf("Cannot publish %s receipt.", tolower(label))
    )
    list(
        path = normalizePath(path, winslash = "/"),
        checksum = state__checksum_file(path, "sha256")
    )
}

store_exchange__read_receipt <- function(
    conn,
    path,
    checksum,
    schema,
    tables,
    label,
    combined = FALSE
) {
    checkmate::assert_string(checksum, pattern = "^[a-f0-9]{64}$")
    if (!identical(store_hash_file(path, "sha256"), checksum)) {
        cli::cli_abort("{label} receipt checksum mismatch.")
    }
    receipt <- jsonlite::read_json(path, simplifyVector = FALSE)
    bad_schema <- !identical(receipt$schema, list(schema)) ||
        !identical(receipt$store_schema, list(STORE_SCHEMA_VERSION))
    bad_tables <- !identical(names(receipt$tables), tables)
    if (isTRUE(combined) && (bad_schema || bad_tables)) {
        cli::cli_abort("Unsupported {tolower(label)} receipt schema or tables.")
    }
    if (bad_schema) {
        cli::cli_abort("Unsupported {tolower(label)} receipt schema.")
    }
    if (bad_tables) {
        cli::cli_abort("Invalid {tolower(label)} receipt tables.")
    }
    data <- stats::setNames(
        lapply(tables, function(table) {
            store_exchange__decode(
                receipt$tables[[table]],
                ddb_query(conn, paste0("SELECT * FROM ", table, " WHERE FALSE"))
            )
        }),
        tables
    )
    list(receipt = receipt, data = data)
}

store_exchange__assert_no_local_cache <- function(dt, message) {
    has_path <- any(!is.na(dt$local_path) & nzchar(dt$local_path))
    has_art <- any(!is.na(dt$local_artifact_id) & nzchar(dt$local_artifact_id))
    if (has_path || has_art) {
        cli::cli_abort(message)
    }
    invisible(NULL)
}

# Select exact identifiers through bound SQL literals, preserving empty schemas.
store_exchange__rows <- function(conn, table, column, ids) {
    q_table <- ddb_ident(conn, table)
    q_col <- ddb_ident(conn, column)
    ids <- collapse::funique(ids[!is.na(ids)], sort = FALSE)
    n <- length(ids)
    if (!n) {
        return(data.table::as.data.table(ddb_query(
            conn,
            paste0("SELECT * FROM ", q_table, " WHERE FALSE")
        )))
    }
    chunk_size <- 2000L
    if (n <= chunk_size) {
        return(data.table::as.data.table(ddb_query(
            conn,
            paste0(
                "SELECT * FROM ",
                q_table,
                " WHERE ",
                q_col,
                " IN (",
                paste(ddb_literal(conn, ids), collapse = ","),
                ")"
            )
        )))
    }
    starts <- seq.int(1L, n, by = chunk_size)
    chunks <- lapply(starts, function(s) {
        e <- min(s + chunk_size - 1L, n)
        ddb_query(
            conn,
            paste0(
                "SELECT * FROM ",
                q_table,
                " WHERE ",
                q_col,
                " IN (",
                paste(ddb_literal(conn, ids[s:e]), collapse = ","),
                ")"
            )
        )
    })
    data.table::rbindlist(chunks, use.names = TRUE)
}

# Encode timestamps as numeric seconds explicitly. The destination's own schema,
# rather than classes supplied by a receipt, controls safe reconstruction.
store_exchange__encode <- function(rows) {
    lapply(rows, function(column) {
        if (inherits(column, c("POSIXct", "Date")) || is.double(column)) {
            # JSON numeric output may keep only 15 significant digits. Explicit
            # decimal strings preserve all IEEE double bits across both nodes.
            value <- sprintf("%.17g", as.double(column))
            value[is.na(column)] <- NA_character_
            value
        } else {
            column
        }
    })
}

# Parse a complete numeric column with the JSON C parser. Some R decimal-string
# conversions round long epoch/coordinate literals one ULP incorrectly; batching
# preserves the original 17-digit wire format without loosening identity checks.
store_exchange__numeric_values <- function(column) {
    literals <- vapply(
        column,
        function(value) {
            if (is.null(value)) {
                return("null")
            }
            checkmate::assert_atomic(value, len = 1L)
            if (is.numeric(value)) {
                if (is.na(value)) {
                    return("null")
                }
                if (!is.finite(value)) {
                    cli::cli_abort(
                        "Extraction receipt contains a non-finite value."
                    )
                }
                value <- sprintf("%.17g", as.double(value))
            }
            if (
                !is.character(value) ||
                    !grepl(
                        "^-?(0|[1-9][0-9]*)([.][0-9]+)?([eE][+-]?[0-9]+)?$",
                        value
                    )
            ) {
                cli::cli_abort(
                    "Extraction receipt contains an invalid typed value."
                )
            }
            # Force the double parser for signed zero instead of the integer callback.
            if (identical(value, "-0")) "-0.0" else value
        },
        character(1L),
        USE.NAMES = FALSE
    )
    values <- as.double(jsonlite::fromJSON(paste0(
        "[",
        paste(literals, collapse = ","),
        "]"
    )))
    if (any(!is.finite(values) & !is.na(values))) {
        cli::cli_abort("Extraction receipt contains a non-finite value.")
    }
    values
}

# Restore only primitive manifest columns; no R objects or executable serialized
# state are accepted. JSON nulls retain typed missing values in the local schema.
store_exchange__decode <- function(columns, template) {
    if (!identical(names(columns), names(template))) {
        cli::cli_abort(
            "Extraction receipt columns do not match the local schema."
        )
    }
    lengths <- lengths(columns)
    if (length(unique(lengths)) > 1L) {
        cli::cli_abort("Extraction receipt columns have unequal lengths.")
    }
    for (name in names(template)) {
        target <- template[[name]]
        numeric_type <- inherits(target, c("POSIXct", "Date")) ||
            is.numeric(target)
        prototype <- if (numeric_type) {
            NA_real_
        } else if (is.logical(target)) {
            NA
        } else {
            NA_character_
        }
        values <- if (numeric_type) {
            store_exchange__numeric_values(columns[[name]])
        } else {
            vapply(
                columns[[name]],
                function(value) {
                    if (is.null(value)) {
                        return(prototype)
                    }
                    checkmate::assert_atomic(value, len = 1L)
                    if (
                        (is.logical(target) && !is.logical(value)) ||
                            (is.character(target) && !is.character(value))
                    ) {
                        cli::cli_abort(
                            "Extraction receipt contains an invalid typed value."
                        )
                    }
                    value
                },
                prototype,
                USE.NAMES = FALSE
            )
        }
        converted <- if (inherits(target, "POSIXct")) {
            as.POSIXct(as.double(values), origin = "1970-01-01", tz = "UTC")
        } else if (inherits(target, "Date")) {
            as.Date(as.double(values), origin = "1970-01-01")
        } else {
            switch(
                typeof(target),
                character = values,
                integer = as.integer(values),
                double = as.double(values),
                logical = as.logical(values),
                cli::cli_abort("Unsupported extraction receipt column type.")
            )
        }
        if (any(is.na(converted) & !is.na(values))) {
            cli::cli_abort(
                "Extraction receipt contains an invalid typed value."
            )
        }
        if (is.integer(target) && any(converted != values, na.rm = TRUE)) {
            cli::cli_abort("Extraction receipt contains a non-integer count.")
        }
        # Build columns together below: set() cannot extend a zero-row table.
        columns[[name]] <- converted
    }
    data.table::as.data.table(columns)
}

# Publish only terminal plans and their exact manifest rows. Export performs full
# artifact checks but contains metadata only, never weather arrays or native nc.
store_exchange__export <- function(store, private, plan_id, path) {
    checkmate::assert_character(plan_id, any.missing = FALSE, unique = TRUE)
    checkmate::assert_string(path, min.chars = 1L)
    private$with_store_lock({
        fetch <- function(tbl, col, ids) {
            store_exchange__rows(private$conn, tbl, col, ids)
        }
        plans <- fetch("extraction_plan", "plan_id", plan_id)
        if (
            !setequal(plans$plan_id, plan_id) ||
                !all(plans$status %in% c("done", "empty"))
        ) {
            cli::cli_abort(
                "Only existing completed or empty extraction plans can be exported."
            )
        }
        plans <- plans[match(plan_id, plans$plan_id)]
        results <- fetch("extraction_result", "plan_id", plan_id)
        grid <- fetch("extraction_grid_source", "plan_id", plan_id)
        files <- fetch("file_catalog", "file_key", unique(plans$file_key))
        artifacts <- fetch(
            "artifact",
            "artifact_id",
            unique(results$artifact_id)
        )
        done <- plans$plan_id[plans$status == "done"]
        empty <- plans$plan_id[plans$status == "empty"]
        if (
            !setequal(results$plan_id, done) ||
                any(grid$plan_id %in% empty) ||
                !all(artifacts$kind == "extract") ||
                !all(artifacts$status == "available") ||
                !all(plans$available_time_count[plans$status == "empty"] == 0L)
        ) {
            cli::cli_abort("Completed extraction metadata is inconsistent.")
        }
        validation <- store$validate(artifacts$artifact_id)
        if (
            !all(
                validation$exists & validation$size_ok & validation$checksum_ok
            )
        ) {
            cli::cli_abort(
                "Extraction artifacts failed validation before export."
            )
        }
        receipt <- list(
            schema = STATE_EXTRACTION_RECEIPT_SCHEMA,
            store_schema = STATE_STORE_SCHEMA_VERSION,
            tables = lapply(
                list(
                    extraction_plan = plans,
                    file_catalog = files,
                    extraction_result = results,
                    extraction_grid_source = grid,
                    artifact = artifacts
                ),
                store_exchange__encode
            )
        )
        c(
            store_exchange__write_receipt(receipt, path, "Extraction"),
            list(
                artifact_paths = stats::setNames(
                    store$artifact_path(artifacts$artifact_id),
                    artifacts$artifact_id
                )
            )
        )
    })
}

# Compare original plan coordinates/periods and full physical file identities.
# A matching filename or short pool key alone cannot authorize cross-store reuse.
store_exchange__identity <- function(imported, local, columns, key) {
    if (
        anyDuplicated(imported[[key]]) ||
            !all(imported[[key]] %in% local[[key]])
    ) {
        cli::cli_abort(
            "Extraction receipt references unknown or duplicate identities."
        )
    }
    local <- local[match(imported[[key]], local[[key]])]
    for (name in columns) {
        if (
            !isTRUE(all.equal(
                imported[[name]],
                local[[name]],
                check.attributes = TRUE,
                tolerance = 0
            ))
        ) {
            cli::cli_abort(
                "Extraction receipt identity mismatch in {.val {name}}."
            )
        }
    }
    invisible(TRUE)
}

# Adopt verified Parquet references atomically through the sole store writer.
# Existing completed results are validated and reused, never replaced or copied.
# Callers must separately apply their annual CF-clock/scientific completeness gate.
store_exchange__import <- function(
    store,
    private,
    path,
    checksum,
    artifact_paths
) {
    tables <- c(
        "extraction_plan",
        "file_catalog",
        "extraction_result",
        "extraction_grid_source",
        "artifact"
    )
    private$with_store_lock({
        data <- store_exchange__read_receipt(
            private$conn,
            path,
            checksum,
            STATE_EXTRACTION_RECEIPT_SCHEMA,
            tables,
            "Extraction"
        )$data
        plans <- data$extraction_plan
        results <- data$extraction_result
        artifacts <- data$artifact
        local <- store_exchange__rows(
            private$conn,
            "extraction_plan",
            "plan_id",
            plans$plan_id
        )
        store_exchange__identity(
            plans,
            local,
            STORE_EXCHANGE_PLAN_COLS,
            "plan_id"
        )
        files <- data$file_catalog
        local_files <- store_exchange__rows(
            private$conn,
            "file_catalog",
            "file_key",
            files$file_key
        )
        store_exchange__identity(
            files,
            local_files,
            c("query_id", STORE_EXCHANGE_FILE_COLS),
            "file_key"
        )
        done_plan_ids <- plans$plan_id[plans$status == "done"]
        if (
            !setequal(plans$file_key, files$file_key) ||
                !all(plans$status %in% c("done", "empty")) ||
                !setequal(results$plan_id, done_plan_ids) ||
                !setequal(results$artifact_id, artifacts$artifact_id) ||
                anyDuplicated(artifacts$artifact_id) ||
                !all(artifacts$kind == "extract") ||
                !all(artifacts$status == "available") ||
                !all(plans$available_time_count[plans$status == "empty"] == 0L)
        ) {
            cli::cli_abort("Extraction receipt relationships are inconsistent.")
        }
        checkmate::assert_character(artifact_paths, any.missing = FALSE)
        if (anyDuplicated(names(artifact_paths))) {
            cli::cli_abort("Duplicate extraction artifact paths.")
        }
        if (!setequal(names(artifact_paths), artifacts$artifact_id)) {
            cli::cli_abort(
                "Supply exactly one local path for every extraction artifact."
            )
        }
        artifact_paths <- artifact_paths[artifacts$artifact_id]
        n_art <- nrow(artifacts)
        # Validate every byte before starting the manifest transaction. Failed or
        # lagging Drive transfers leave the destination entirely untouched.
        if (n_art > 0L) {
            res_grp <- collapse::GRP(results$artifact_id, sort = FALSE)
            res_splits <- collapse::gsplit(
                seq_len(nrow(results)),
                res_grp,
                use.g.names = FALSE
            )
            art_res_pos <- collapse::fmatch(
                artifacts$artifact_id,
                res_grp$groups[[1L]]
            )
            plan_pos <- collapse::fmatch(results$plan_id, plans$plan_id)

            rel_paths <- vapply(
                artifact_paths,
                store_rel_path,
                character(1L),
                root = private$store_path,
                USE.NAMES = FALSE
            )
            art_exists <- file.exists(artifact_paths)
            art_sizes <- rep(NA_real_, n_art)
            if (any(art_exists)) {
                art_sizes[art_exists] <- as.numeric(
                    file.info(
                        artifact_paths[art_exists],
                        extra_cols = FALSE
                    )$size
                )
            }

            linked_indices <- integer(n_art)
            for (i in seq_len(n_art)) {
                if (
                    !art_exists[[i]] ||
                        is.na(art_sizes[[i]]) ||
                        art_sizes[[i]] != as.numeric(artifacts$size[[i]]) ||
                        store_hash_file(
                            artifact_paths[[i]],
                            artifacts$checksum_type[[i]]
                        ) !=
                            artifacts$checksum[[i]]
                ) {
                    cli::cli_abort(
                        "An extraction artifact is missing or has changed.",
                        class = "epwshiftr_store_receipt_bytes_unavailable"
                    )
                }
                ap <- art_res_pos[[i]]
                linked_idx <- if (is.na(ap)) integer() else res_splits[[ap]]
                if (length(linked_idx) != 1L) {
                    cli::cli_abort(
                        "An extraction artifact must belong to exactly one result."
                    )
                }
                linked_indices[[i]] <- linked_idx
            }

            # Batch Parquet coverage verification across unique artifact paths
            # using DuckDB filename = true, falling back if any Parquet already
            # declares a user column named `filename`.
            unique_paths <- collapse::funique(
                unname(artifact_paths),
                sort = FALSE
            )
            scan_parquet_batch <- function(paths_chunk) {
                path_lits <- paste(
                    ddb_literal(private$conn, paths_chunk),
                    collapse = ","
                )
                has_filename_col <- tryCatch(
                    {
                        sc <- ddb_query(
                            private$conn,
                            sprintf(
                                "SELECT name FROM parquet_schema([%s]) WHERE name = 'filename' LIMIT 1",
                                path_lits
                            )
                        )
                        nrow(sc) > 0L
                    },
                    error = function(e) TRUE
                )
                if (has_filename_col) {
                    parts <- lapply(paths_chunk, function(p) {
                        df <- ddb_query(
                            private$conn,
                            paste0(
                                "SELECT plan_id,file_key,query_id,site_id,variable_id,",
                                "COUNT(*) AS row_count,",
                                "COUNT(DISTINCT time) AS unique_time_count,",
                                "MIN(time) AS time_min,",
                                "MAX(time) AS time_max,",
                                "MIN(year) AS first_year,",
                                "MAX(year) AS last_year ",
                                "FROM read_parquet(",
                                ddb_literal(private$conn, p),
                                ") GROUP BY plan_id,file_key,query_id,site_id,variable_id"
                            )
                        )
                        df[["__source_file"]] <- rep(p, nrow(df))
                        df
                    })
                    return(data.table::rbindlist(
                        parts,
                        use.names = TRUE,
                        fill = TRUE
                    ))
                }
                data.table::as.data.table(ddb_query(
                    private$conn,
                    paste0(
                        "SELECT filename AS __source_file,",
                        "plan_id,file_key,query_id,site_id,variable_id,",
                        "COUNT(*) AS row_count,",
                        "COUNT(DISTINCT time) AS unique_time_count,",
                        "MIN(time) AS time_min,",
                        "MAX(time) AS time_max,",
                        "MIN(year) AS first_year,",
                        "MAX(year) AS last_year ",
                        "FROM read_parquet([",
                        path_lits,
                        "], filename = true, union_by_name = true) ",
                        "GROUP BY filename,plan_id,file_key,query_id,site_id,variable_id"
                    )
                ))
            }
            n_up <- length(unique_paths)
            summaries <- if (n_up <= 1000L) {
                scan_parquet_batch(unique_paths)
            } else {
                data.table::rbindlist(
                    lapply(seq.int(1L, n_up, by = 1000L), function(s) {
                        scan_parquet_batch(unique_paths[
                            s:min(s + 999L, n_up)
                        ])
                    }),
                    use.names = TRUE,
                    fill = TRUE
                )
            }
            sum_splits <- list()
            sum_pos <- rep(NA_integer_, n_art)
            if (nrow(summaries)) {
                g_sum <- collapse::GRP(
                    summaries[["__source_file"]],
                    sort = FALSE
                )
                sum_splits <- collapse::gsplit(
                    seq_len(nrow(summaries)),
                    g_sum,
                    use.g.names = FALSE
                )
                sum_pos <- collapse::fmatch(
                    unname(artifact_paths),
                    g_sum$groups[[1L]]
                )
            }

            id_cols <- c(
                "plan_id",
                "file_key",
                "query_id",
                "site_id",
                "variable_id"
            )
            for (i in seq_len(n_art)) {
                linked_idx <- linked_indices[[i]]
                sp <- sum_pos[[i]]
                summary <- if (is.na(sp)) {
                    summaries[0L]
                } else {
                    collapse::ss(summaries, sum_splits[[sp]], check = FALSE)
                }
                expected <- plans[plan_pos[[linked_idx]]]
                store_exchange__identity(
                    collapse::ss(summary, j = id_cols, check = FALSE),
                    expected,
                    id_cols,
                    "plan_id"
                )
                if (
                    nrow(summary) != 1L ||
                        summary$row_count != results$row_count[[linked_idx]] ||
                        summary$unique_time_count !=
                            results$unique_time_count[[linked_idx]] ||
                        !identical(
                            as.double(summary$time_min),
                            as.double(results$time_min[[linked_idx]])
                        ) ||
                        !identical(
                            as.double(summary$time_max),
                            as.double(results$time_max[[linked_idx]])
                        ) ||
                        summary$first_year != results$year[[linked_idx]] ||
                        summary$last_year != results$year[[linked_idx]]
                ) {
                    cli::cli_abort(
                        "Extraction Parquet coverage disagrees with its receipt."
                    )
                }
            }
        } else {
            rel_paths <- character()
        }
        # Exact result coverage above already restricts results to done plans.
        # Grid sources are optional, but every supplied row must belong to one.
        grid_sources <- data$extraction_grid_source
        if (!all(grid_sources$plan_id %in% done_plan_ids)) {
            cli::cli_abort("Extraction result or grid lineage is inconsistent.")
        }
        for (table in list(results, grid_sources)) {
            expected <- plans[match(table$plan_id, plans$plan_id)]
            if (
                !identical(table$file_key, expected$file_key) ||
                    !identical(table$query_id, expected$query_id) ||
                    ("variable_id" %in%
                        names(table) &&
                        !identical(
                            table$variable_id,
                            expected$variable_id
                        )) ||
                    ("method" %in%
                        names(table) &&
                        !identical(table$method, expected$method))
            ) {
                cli::cli_abort(
                    "Extraction result or grid lineage is inconsistent."
                )
            }
        }
        fetch <- function(tbl, col, ids) {
            store_exchange__rows(private$conn, tbl, col, ids)
        }
        reused <- local$plan_id[local$status %in% c("done", "empty")]
        if (length(reused)) {
            old_results_all <- fetch("extraction_result", "plan_id", reused)
            old_art_ids_unique <- if (nrow(old_results_all)) {
                collapse::funique(old_results_all$artifact_id, sort = FALSE)
            } else {
                character()
            }
            old_artifacts_all <- fetch(
                "artifact",
                "artifact_id",
                old_art_ids_unique
            )
            valid_all <- if (nrow(old_artifacts_all)) {
                store$validate(collapse::funique(
                    old_artifacts_all$artifact_id,
                    sort = FALSE
                ))
            } else {
                data.table::data.table(
                    artifact_id = character(),
                    exists = logical(),
                    size_ok = logical(),
                    checksum_ok = logical()
                )
            }
            old_res_splits <- list()
            old_res_keys <- character()
            if (nrow(old_results_all)) {
                g_old <- collapse::GRP(old_results_all$plan_id, sort = FALSE)
                old_res_splits <- collapse::gsplit(
                    seq_len(nrow(old_results_all)),
                    g_old,
                    use.g.names = FALSE
                )
                old_res_keys <- g_old$groups[[1L]]
            }
            inc_res_splits <- list()
            inc_res_keys <- character()
            if (nrow(results)) {
                g_inc <- collapse::GRP(results$plan_id, sort = FALSE)
                inc_res_splits <- collapse::gsplit(
                    seq_len(nrow(results)),
                    g_inc,
                    use.g.names = FALSE
                )
                inc_res_keys <- g_inc$groups[[1L]]
            }
            reused_old_pos <- collapse::fmatch(reused, old_res_keys)
            reused_inc_pos <- collapse::fmatch(reused, inc_res_keys)
            reused_loc_pos <- collapse::fmatch(reused, local$plan_id)
            reused_pln_pos <- collapse::fmatch(reused, plans$plan_id)
            inc_art_pos <- collapse::fmatch(
                results$artifact_id,
                artifacts$artifact_id
            )
            old_art_tbl_pos <- collapse::fmatch(
                old_artifacts_all$artifact_id,
                valid_all$artifact_id
            )
            old_art_ok <- valid_all$exists[old_art_tbl_pos] &
                valid_all$size_ok[old_art_tbl_pos] &
                valid_all$checksum_ok[old_art_tbl_pos]

            for (k in seq_along(reused)) {
                op <- reused_old_pos[[k]]
                old_idx <- if (is.na(op)) integer() else old_res_splits[[op]]
                ip <- reused_inc_pos[[k]]
                inc_idx <- if (is.na(ip)) integer() else inc_res_splits[[ip]]
                old_art_ids <- collapse::funique(
                    old_results_all$artifact_id[old_idx],
                    sort = FALSE
                )
                oa_idx <- collapse::na_rm(collapse::fmatch(
                    old_art_ids,
                    old_artifacts_all$artifact_id
                ))
                expected_hash <- artifacts$checksum[inc_art_pos[inc_idx]]
                if (
                    !identical(
                        local$status[reused_loc_pos[[k]]],
                        plans$status[reused_pln_pos[[k]]]
                    ) ||
                        !identical(
                            sort(old_artifacts_all$checksum[oa_idx]),
                            sort(expected_hash)
                        )
                ) {
                    cli::cli_abort(
                        "Existing completed extraction conflicts with the receipt.",
                        class = "epwshiftr_store_extract_conflict"
                    )
                }
                if (length(oa_idx) && !all(old_art_ok[oa_idx])) {
                    cli::cli_abort("Existing extraction is no longer valid.")
                }
            }
        }
        pending <- setdiff(plans$plan_id, reused)
        result <- data.table::data.table(
            plan_id = plans$plan_id,
            status = plans$status,
            reused = plans$plan_id %in% reused
        )
        if (!length(pending)) {
            return(result)
        }
        if (
            nrow(fetch("extraction_result", "plan_id", pending)) ||
                nrow(fetch("extraction_grid_source", "plan_id", pending))
        ) {
            cli::cli_abort(
                "Unsealed local extraction fragments must be recovered before import.",
                class = "epwshiftr_store_extract_conflict"
            )
        }
        ins_idx <- results$plan_id %iin% pending
        inserted <- if (length(ins_idx)) {
            data.table::as.data.table(data.table::copy(
                collapse::ss(results, ins_idx, check = FALSE)
            ))
        } else {
            results[0L]
        }
        grid <- data$extraction_grid_source
        grid_idx <- grid$plan_id %iin% pending
        grid_pending <- if (length(grid_idx)) {
            collapse::ss(grid, grid_idx, check = FALSE)
        } else {
            grid[0L]
        }
        pend_loc <- collapse::fmatch(pending, local$plan_id)
        pend_pln <- collapse::fmatch(pending, plans$plan_id)
        incoming <- collapse::ss(plans, pend_pln, check = FALSE)
        private$publish_extract(
            collapse::ss(local, pend_loc, check = FALSE),
            status = incoming$status,
            available_time_count = incoming$available_time_count,
            prepare = {
                # Batch artifact registration in one replace_rows call inside
                # the active publication transaction.
                reg_idx <- collapse::whichv(
                    artifacts$artifact_id %in% inserted$artifact_id,
                    TRUE
                )
                new_ids <- character(nrow(artifacts))
                if (length(reg_idx)) {
                    now_reg <- state__now_utc()
                    art_rel <- rel_paths[reg_idx]
                    art_csum <- artifacts$checksum[reg_idx]
                    art_fk <- artifacts$file_key[reg_idx]
                    art_orig <- artifacts$artifact_id[reg_idx]
                    new_art_ids <- vapply(
                        seq_along(reg_idx),
                        function(j) {
                            state__hash(
                                "extract",
                                art_rel[[j]],
                                art_csum[[j]],
                                art_fk[[j]],
                                NULL,
                                NULL
                            )
                        },
                        character(1L)
                    )
                    new_ids[reg_idx] <- new_art_ids
                    meta_jsons <- vapply(
                        art_orig,
                        function(oid) {
                            as.character(jsonlite::toJSON(
                                list(
                                    extraction_receipt_sha256 = checksum,
                                    original_artifact_id = oid
                                ),
                                auto_unbox = TRUE,
                                null = "null"
                            ))
                        },
                        character(1L)
                    )
                    artifact_df <- data.frame(
                        artifact_id = new_art_ids,
                        kind = rep("extract", length(reg_idx)),
                        role = as.character(artifacts$role[reg_idx]),
                        project = as.character(artifacts$project[reg_idx]),
                        relative_path = art_rel,
                        checksum = as.character(art_csum),
                        checksum_type = as.character(
                            artifacts$checksum_type[reg_idx]
                        ),
                        size = as.numeric(artifacts$size[reg_idx]),
                        status = rep("available", length(reg_idx)),
                        query_id = as.character(artifacts$query_id[reg_idx]),
                        file_key = as.character(art_fk),
                        dict_id = rep(NA_character_, length(reg_idx)),
                        source_url = rep(NA_character_, length(reg_idx)),
                        source_repo = rep(NA_character_, length(reg_idx)),
                        source_tag = rep(NA_character_, length(reg_idx)),
                        source_commit = rep(NA_character_, length(reg_idx)),
                        metadata_json = meta_jsons,
                        created_at = rep(now_reg, length(reg_idx)),
                        updated_at = rep(now_reg, length(reg_idx)),
                        stringsAsFactors = FALSE
                    )
                    artifact_df <- artifact_df[
                        !duplicated(artifact_df$artifact_id, fromLast = TRUE),
                        ,
                        drop = FALSE
                    ]
                    private$replace_rows("artifact", artifact_df, "artifact_id")
                }
                index <- collapse::fmatch(
                    inserted$artifact_id,
                    artifacts$artifact_id
                )
                data.table::set(
                    inserted,
                    j = "artifact_id",
                    value = new_ids[index]
                )
                data.table::set(
                    inserted,
                    j = "output_path",
                    value = rel_paths[index]
                )
                list(
                    results = inserted,
                    grid_sources = grid_pending
                )
            }
        )
        result
    })
}

# Export executable plan metadata separately from completed result receipts. The
# original IDs and typed manifest values survive lossy catalogue JSON formatting.
store_exchange__export_plans <- function(private, plan_id, path) {
    checkmate::assert_character(
        plan_id,
        min.len = 1L,
        any.missing = FALSE,
        unique = TRUE
    )
    checkmate::assert_string(path, min.chars = 1L)
    private$with_store_lock({
        plans <- store_exchange__rows(
            private$conn,
            "extraction_plan",
            "plan_id",
            plan_id
        )
        if (
            !setequal(plans$plan_id, plan_id) ||
                !all(plans$status %in% c("pending", "failed"))
        ) {
            cli::cli_abort(
                "Only existing pending or failed plans can be exported for execution."
            )
        }
        plans <- plans[match(plan_id, plans$plan_id)]
        files <- store_exchange__rows(
            private$conn,
            "file_catalog",
            "file_key",
            unique(plans$file_key)
        )
        cache_msg <- "Plans with registered local file caches must stay in their original store."
        store_exchange__assert_no_local_cache(files, cache_msg)
        queries <- store_exchange__rows(
            private$conn,
            "query_run",
            "query_id",
            unique(plans$query_id)
        )
        links <- store_exchange__rows(
            private$conn,
            "esg_query_file",
            "file_key",
            files$file_key
        )
        links <- links[links$query_id %in% queries$query_id]
        metadata <- list(
            query_run = queries,
            esg_file = store_exchange__rows(
                private$conn,
                "esg_file",
                "file_key",
                files$file_key
            ),
            esg_query_file = links,
            file_catalog = files,
            extraction_plan = plans
        )
        store_exchange__assert_no_local_cache(metadata$esg_file, cache_msg)
        query_paths <- stats::setNames(
            vapply(
                queries$query_file,
                function(f) {
                    result <- store_abs_path(f, private$store_path)
                    store_rel_path(result, private$store_path)
                    result
                },
                character(1L)
            ),
            queries$query_id
        )
        query_sha <- vapply(
            query_paths,
            store_hash_file,
            character(1L),
            "sha256"
        )
        receipt <- list(
            schema = STATE_PLAN_RECEIPT_SCHEMA,
            store_schema = STATE_STORE_SCHEMA_VERSION,
            tables = lapply(metadata, store_exchange__encode),
            query_checksums = as.list(query_sha)
        )
        c(
            store_exchange__write_receipt(receipt, path, "Plan"),
            list(query_paths = query_paths, plan_id = plan_id)
        )
    })
}

# Validate intrinsic plan IDs independently of receipt transport. Original query
# IDs remain fixed; no JSON reload or new catalogue query silently remakes them.
store_exchange__validate_plans <- function(plans, files, queries, links) {
    if (
        !nrow(plans) ||
            anyNA(plans$plan_id) ||
            anyDuplicated(plans$plan_id) ||
            anyDuplicated(files$file_key) ||
            anyDuplicated(queries$query_id) ||
            anyDuplicated(links$link_id) ||
            !all(plans$status %in% c("pending", "failed")) ||
            !setequal(plans$file_key, files$file_key) ||
            !setequal(plans$query_id, queries$query_id) ||
            !all(links$query_id %in% queries$query_id) ||
            !setequal(links$file_key, files$file_key) ||
            anyNA(plans$time_start) ||
            anyNA(plans$time_stop) ||
            any(plans$time_start > plans$time_stop) ||
            any(!is.finite(plans$lon) | plans$lon < -180 | plans$lon > 360) ||
            any(!is.finite(plans$lat) | plans$lat < -90 | plans$lat > 90) ||
            !all(plans$method %in% ESG_GRID_METHOD_CHOICES)
    ) {
        cli::cli_abort("Plan receipt relationships or coordinates are invalid.")
    }
    p_qid <- plans$query_id
    p_fkey <- plans$file_key
    p_site <- plans$site_id
    p_var <- plans$variable_id
    p_lon <- plans$lon
    p_lat <- plans$lat
    p_meth <- plans$method
    p_t0 <- plans$time_start
    p_t1 <- plans$time_stop
    ids <- vapply(
        seq_len(nrow(plans)),
        function(i) {
            state__hash(
                p_qid[[i]],
                p_fkey[[i]],
                p_site[[i]],
                p_var[[i]],
                p_lon[[i]],
                p_lat[[i]],
                p_meth[[i]],
                p_t0[[i]],
                p_t1[[i]]
            )
        },
        character(1L)
    )
    if (!identical(ids, plans$plan_id)) {
        cli::cli_abort(
            "Plan receipt identity mismatch: original plan IDs cannot be changed."
        )
    }
    selected <- files[match(plans$file_key, files$file_key)]
    if (
        !identical(selected$query_id, plans$query_id) ||
            !identical(selected$variable_id, plans$variable_id)
    ) {
        cli::cli_abort("Plan receipt file lineage is invalid.")
    }
    invisible(NULL)
}

# Install only original pending plan/catalogue metadata under this store's sole
# writer. Existing rows, retry history and completed outputs are never replaced.
# Only small query JSON controls are copied; no native nc or Parquet is copied.
store_exchange__import_plans <- function(
    private,
    path,
    checksum,
    query_paths
) {
    checkmate::assert_character(query_paths, any.missing = FALSE, unique = TRUE)
    tables <- c(
        "query_run",
        "esg_file",
        "esg_query_file",
        "file_catalog",
        "extraction_plan"
    )
    private$with_store_lock({
        loaded <- store_exchange__read_receipt(
            private$conn,
            path,
            checksum,
            STATE_PLAN_RECEIPT_SCHEMA,
            tables,
            "Plan",
            combined = TRUE
        )
        receipt <- loaded$receipt
        data <- loaded$data
        plans <- data$extraction_plan
        queries <- data$query_run
        files <- data$file_catalog
        store_exchange__validate_plans(
            plans,
            files,
            queries,
            data$esg_query_file
        )
        if (
            !setequal(names(query_paths), queries$query_id) ||
                anyDuplicated(names(query_paths)) ||
                !setequal(names(receipt$query_checksums), queries$query_id)
        ) {
            cli::cli_abort(
                "Plan receipt query controls or cache references are invalid."
            )
        }
        store_exchange__assert_no_local_cache(
            files,
            "Plan receipt query controls or cache references are invalid."
        )
        # Check every incoming/existing identity before creating files or a DB
        # transaction. Mutable status/timestamps/locations remain local state.
        keys <- c(
            query_run = "query_id",
            esg_file = "file_key",
            esg_query_file = "link_id",
            file_catalog = "file_key",
            extraction_plan = "plan_id"
        )
        columns <- list(
            query_run = STATE_STORE_EXCHANGE_QUERY_RUN_COLS,
            esg_file = STATE_STORE_EXCHANGE_FILE_COLS,
            esg_query_file = STATE_STORE_EXCHANGE_QUERY_FILE_COLS,
            file_catalog = STATE_STORE_EXCHANGE_FILE_CATALOG_COLS,
            extraction_plan = STATE_STORE_EXCHANGE_PLAN_COLS
        )
        if (!setequal(files$file_key, data$esg_file$file_key)) {
            cli::cli_abort("Plan receipt file registry is inconsistent.")
        }
        store_exchange__identity(
            files,
            data$esg_file,
            columns$esg_file,
            "file_key"
        )
        store_exchange__assert_no_local_cache(
            data$esg_file,
            "Plan receipt must not carry another store's cache paths."
        )
        existing <- list()
        for (table in tables) {
            key <- keys[[table]]
            incoming <- data[[table]]
            existing[[table]] <- store_exchange__rows(
                private$conn,
                table,
                key,
                incoming[[key]]
            )
            same_idx <- incoming[[key]] %iin% existing[[table]][[key]]
            if (length(same_idx)) {
                store_exchange__identity(
                    collapse::ss(incoming, same_idx, check = FALSE),
                    existing[[table]],
                    columns[[table]],
                    key
                )
            }
        }
        for (id in queries$query_id) {
            expected <- unlist(receipt$query_checksums[[id]], use.names = FALSE)
            if (
                length(expected) != 1L ||
                    !grepl("^[a-f0-9]{64}$", expected) ||
                    !file.exists(query_paths[[id]]) ||
                    store_hash_file(query_paths[[id]], "sha256") != expected
            ) {
                cli::cli_abort(
                    "Plan query metadata is missing or has changed.",
                    class = "epwshiftr_store_receipt_bytes_unavailable"
                )
            }
            # Parse JSON controls only, without loading an R object or executing
            # a producer. Original typed catalogue rows are authoritative.
            jsonlite::read_json(query_paths[[id]], simplifyVector = FALSE)
        }
        copied <- character()
        committed <- FALSE
        on.exit(
            if (!committed) {
                for (f in names(copied)) {
                    if (
                        file.exists(f) &&
                            store_hash_file(f, "sha256") == copied[[f]]
                    ) {
                        unlink(f)
                    }
                }
            },
            add = TRUE
        )
        prior_pos <- collapse::fmatch(
            queries$query_id,
            existing$query_run$query_id
        )
        rel_query_files <- character(nrow(queries))
        for (i in seq_len(nrow(queries))) {
            id <- queries$query_id[[i]]
            pp <- prior_pos[[i]]
            has_prior <- !is.na(pp)
            dest <- if (has_prior) {
                store_abs_path(
                    existing$query_run$query_file[[pp]],
                    private$store_path
                )
            } else {
                file.path(private$query_dir, paste0("plans-", id, ".json"))
            }
            expected <- unlist(receipt$query_checksums[[id]], use.names = FALSE)
            if (file.exists(dest)) {
                if (store_hash_file(dest, "sha256") != expected) {
                    cli::cli_abort(
                        "Existing query metadata conflicts with plan receipt."
                    )
                }
            } else {
                if (has_prior) {
                    cli::cli_abort("Existing query metadata is missing.")
                }
                if (!file.copy(query_paths[[id]], dest)) {
                    cli::cli_abort("Cannot copy plan query metadata.")
                }
                copied[[dest]] <- expected
                if (store_hash_file(dest, "sha256") != expected) {
                    cli::cli_abort("Copied query metadata checksum mismatch.")
                }
            }
            rel_query_files[[i]] <- store_rel_path(dest, private$store_path)
        }
        data.table::set(
            data$query_run,
            j = "query_file",
            value = rel_query_files
        )
        ddb_exec(private$conn, "BEGIN TRANSACTION")
        on.exit(if (!committed) ddb_exec(private$conn, "ROLLBACK"), add = TRUE)
        for (table in tables) {
            incoming <- data[[table]]
            fresh_idx <- incoming[[keys[[table]]]] %!iin%
                existing[[table]][[keys[[table]]]]
            if (length(fresh_idx)) {
                ddb_append_table(
                    private$conn,
                    table,
                    collapse::ss(incoming, fresh_idx, check = FALSE)
                )
            }
        }
        ddb_exec(private$conn, "COMMIT")
        committed <- TRUE
        data.table::data.table(
            plan_id = plans$plan_id,
            reused = plans$plan_id %in% existing$extraction_plan$plan_id
        )
    })
}
# vim: fdm=marker :
