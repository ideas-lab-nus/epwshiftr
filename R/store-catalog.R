#' @include data-node-ranking.R
NULL

# Schema initialization, artifact registry, query registry/graph/updates, and
# file catalog storage helpers for EsgStore.

# Build one initialization-local DDL executor from the current catalog. Keep the
# CREATE/ALTER statements as the sole schema definition: skipping a known target
# avoids DuckDB prepare/execute work without caching database state across opens.
# store_catalog__schema_executor {{{
store_catalog__schema_executor <- function(conn, tables) {
    columns <- if (length(tables)) {
        ddb_query(
            conn,
            paste(
                "SELECT table_name, column_name FROM information_schema.columns",
                "WHERE table_catalog = current_database()",
                "AND table_schema = current_schema()"
            )
        )
    } else {
        data.frame(table_name = character(), column_name = character())
    }
    column_keys <- paste(columns$table_name, columns$column_name, sep = ".")
    # Statements that still need to run are queued and sent to DuckDB as one
    # multi-statement call by flush(). DuckDB stops at the first failing
    # statement and keeps the earlier ones, which is the state sequential
    # execution would leave. Callers flush before any read that depends on the
    # queued DDL.
    pending <- character()
    exec <- function(sql) {
        # Only recognize the package's unquoted, idempotent schema declarations;
        # any other SQL still executes normally instead of being guessed at.
        create <- regmatches(
            sql,
            regexec(
                "^[[:space:]]*CREATE TABLE IF NOT EXISTS ([[:alnum:]_]+)[[:space:]]*[(]",
                sql
            )
        )[[1L]]
        if (length(create) && create[[2L]] %in% tables) {
            return(invisible(NULL))
        }
        alter <- regmatches(
            sql,
            regexec(
                paste0(
                    "^[[:space:]]*ALTER TABLE ([[:alnum:]_]+)",
                    " ADD COLUMN IF NOT EXISTS ([[:alnum:]_]+) "
                ),
                sql
            )
        )[[1L]]
        if (
            length(alter) &&
                paste(alter[[2L]], alter[[3L]], sep = ".") %in% column_keys
        ) {
            return(invisible(NULL))
        }
        # Drop the statement's own terminator so joining never doubles it.
        pending <<- c(pending, sub("[[:space:];]+$", "", sql))
        invisible(NULL)
    }
    flush <- function() {
        if (!length(pending)) {
            return(invisible(NULL))
        }
        batch <- pending
        # Clear first so a failed batch is not replayed by a later flush.
        pending <<- character()
        ddb_exec(conn, paste(batch, collapse = ";\n"))
        invisible(NULL)
    }
    list(exec = exec, flush = flush)
}
# }}}

# store_catalog__add_columns {{{
store_catalog__add_columns <- function(exec, specs) {
    for (table in names(specs)) {
        for (col in specs[[table]]) {
            exec(sprintf(
                "ALTER TABLE %s ADD COLUMN IF NOT EXISTS %s",
                table,
                col
            ))
        }
    }
    invisible(NULL)
}
# }}}

# Shared storage-state schema columns added across artifact and output tables.
STORE_CATALOG_STORAGE_COLS <- c(
    "storage_state VARCHAR DEFAULT 'internal'",
    "pruned_at TIMESTAMP"
)

# Inspect persisted declarations on every open so external repairs or
# damage are visible without repeating already satisfied DDL.
# store_catalog__init_schema {{{
store_catalog__init_schema <- function(self, private) {
    # Capture whether this is a genuinely empty manifest before
    # creating the metadata table. Existing manifests are never
    # upgraded implicitly because workflow state must remain coherent.
    existing_tables <- ddb_list_tables(private$conn)
    schema <- store_catalog__schema_executor(private$conn, existing_tables)
    exec <- schema$exec
    exec(
        "CREATE TABLE IF NOT EXISTS store_meta (
            key VARCHAR PRIMARY KEY, value VARCHAR, updated_at TIMESTAMP
        )"
    )
    # The version check below reads store_meta, so it must exist first.
    schema$flush()
    current_version <- store_catalog__assert_schema_version(
        private,
        existing_tables
    )
    exec(
        "CREATE TABLE IF NOT EXISTS artifact (
            artifact_id VARCHAR PRIMARY KEY, kind VARCHAR, role VARCHAR, project VARCHAR,
            relative_path VARCHAR, checksum VARCHAR, checksum_type VARCHAR, size DOUBLE,
            status VARCHAR, query_id VARCHAR, file_key VARCHAR, dict_id VARCHAR,
            source_url VARCHAR, source_repo VARCHAR, source_tag VARCHAR, source_commit VARCHAR,
            metadata_json VARCHAR, storage_state VARCHAR DEFAULT 'internal',
            pruned_at TIMESTAMP, created_at TIMESTAMP, updated_at TIMESTAMP
        )"
    )
    exec(
        "CREATE TABLE IF NOT EXISTS query_run (
            query_id VARCHAR PRIMARY KEY, label VARCHAR, result_type VARCHAR, query_file VARCHAR,
            index_node VARCHAR, time_filter_start TIMESTAMP, time_filter_stop TIMESTAMP,
            time_filter_method VARCHAR, created_at TIMESTAMP, package_version VARCHAR
        )"
    )
    exec(
        "CREATE TABLE IF NOT EXISTS esg_query (
            query_id VARCHAR PRIMARY KEY, label VARCHAR, index_node VARCHAR, query_file VARCHAR,
            parameter_json VARCHAR, tracked BOOLEAN, created_at TIMESTAMP, updated_at TIMESTAMP,
            last_checked_at TIMESTAMP, package_version VARCHAR
        )"
    )
    exec(
        "CREATE TABLE IF NOT EXISTS esg_file (
            file_key VARCHAR PRIMARY KEY, esgf_id VARCHAR, dataset_id VARCHAR, master_id VARCHAR,
            instance_id VARCHAR, tracking_id VARCHAR, version VARCHAR, title VARCHAR,
            filename VARCHAR, checksum VARCHAR, checksum_type VARCHAR, size DOUBLE,
            latest BOOLEAN, replica BOOLEAN, retracted BOOLEAN, deprecated BOOLEAN,
            data_node VARCHAR, activity_id VARCHAR, institution_id VARCHAR, source_id VARCHAR,
            experiment_id VARCHAR, variant_label VARCHAR, frequency VARCHAR, table_id VARCHAR,
            variable_id VARCHAR, grid_label VARCHAR, datetime_start TIMESTAMP, datetime_end TIMESTAMP,
            url_opendap VARCHAR, url_download VARCHAR, local_path VARCHAR, local_artifact_id VARCHAR,
            created_at TIMESTAMP, updated_at TIMESTAMP
        )"
    )
    exec(
        "CREATE TABLE IF NOT EXISTS esg_query_file (
            link_id VARCHAR PRIMARY KEY, query_id VARCHAR, file_key VARCHAR,
            status VARCHAR, first_seen_at TIMESTAMP, last_seen_at TIMESTAMP
        )"
    )
    exec(
        "CREATE TABLE IF NOT EXISTS esg_query_update (
            update_id VARCHAR PRIMARY KEY, query_id VARCHAR, status VARCHAR,
            started_at TIMESTAMP, completed_at TIMESTAMP, fields VARCHAR,
            all_files BOOLEAN, limit_files BOOLEAN, file_total INTEGER,
            current_count INTEGER, new_count INTEGER, stale_count INTEGER,
            changed_count INTEGER, deprecated_count INTEGER, retracted_count INTEGER,
            version_changed_count INTEGER, download_session_id VARCHAR, last_error VARCHAR
        )"
    )
    exec(
        "CREATE TABLE IF NOT EXISTS esg_query_update_file (
            update_file_id VARCHAR PRIMARY KEY, update_id VARCHAR, query_id VARCHAR, file_key VARCHAR,
            change_type VARCHAR, previous_status VARCHAR, current_status VARCHAR,
            previous_version VARCHAR, current_version VARCHAR, previous_checksum VARCHAR,
            current_checksum VARCHAR, previous_size DOUBLE, current_size DOUBLE,
            version_changed BOOLEAN, checksum_changed BOOLEAN, size_changed BOOLEAN,
            url_changed BOOLEAN, data_node_changed BOOLEAN, deprecated BOOLEAN,
            retracted BOOLEAN, created_at TIMESTAMP
        )"
    )
    exec(
        "CREATE TABLE IF NOT EXISTS esg_query_tag (
            tag_id VARCHAR PRIMARY KEY, query_id VARCHAR, tag VARCHAR, created_at TIMESTAMP
        )"
    )
    exec(
        "CREATE TABLE IF NOT EXISTS esg_query_dependency (
            dependency_id VARCHAR PRIMARY KEY, query_id VARCHAR, parent_query_id VARCHAR, created_at TIMESTAMP
        )"
    )
    exec(
        "CREATE TABLE IF NOT EXISTS file_catalog (
            file_key VARCHAR PRIMARY KEY, query_id VARCHAR, esgf_id VARCHAR, dataset_id VARCHAR,
            master_id VARCHAR, instance_id VARCHAR, version VARCHAR, title VARCHAR,
            filename VARCHAR, tracking_id VARCHAR, checksum VARCHAR, checksum_type VARCHAR,
            size DOUBLE, latest BOOLEAN, replica BOOLEAN, retracted BOOLEAN, deprecated BOOLEAN,
            data_node VARCHAR, activity_id VARCHAR, institution_id VARCHAR, source_id VARCHAR,
            experiment_id VARCHAR, variant_label VARCHAR, frequency VARCHAR, table_id VARCHAR,
            variable_id VARCHAR, grid_label VARCHAR, datetime_start TIMESTAMP, datetime_end TIMESTAMP,
            actual_time_start TIMESTAMP, actual_time_end TIMESTAMP, url_opendap VARCHAR,
            url_download VARCHAR, local_path VARCHAR, local_artifact_id VARCHAR, created_at TIMESTAMP
        )"
    )
    exec(
        "CREATE TABLE IF NOT EXISTS extraction_plan (
            plan_id VARCHAR PRIMARY KEY, query_id VARCHAR, file_key VARCHAR, site_id VARCHAR,
            variable_id VARCHAR, lon DOUBLE, lat DOUBLE, method VARCHAR,
            time_start TIMESTAMP, time_stop TIMESTAMP, status VARCHAR, available_time_count INTEGER,
            attempt_count INTEGER, last_error VARCHAR, calendar VARCHAR,
            created_at TIMESTAMP, updated_at TIMESTAMP
        )"
    )
    exec(
        "CREATE TABLE IF NOT EXISTS extraction_grid_source (
            source_row_id VARCHAR PRIMARY KEY, plan_id VARCHAR, file_key VARCHAR, query_id VARCHAR,
            variable_id VARCHAR, method VARCHAR, source_index INTEGER, role VARCHAR,
            grid_lon DOUBLE, grid_lat DOUBLE, grid_elevation_m DOUBLE, grid_dist_km DOUBLE,
            weight DOUBLE, created_at TIMESTAMP
        )"
    )
    exec(
        "CREATE TABLE IF NOT EXISTS extraction_result (
            result_id VARCHAR PRIMARY KEY, plan_id VARCHAR, file_key VARCHAR, query_id VARCHAR,
            artifact_id VARCHAR, output_path VARCHAR, year INTEGER, row_count INTEGER,
            unique_time_count INTEGER, time_min TIMESTAMP, time_max TIMESTAMP,
            lon_actual DOUBLE, lat_actual DOUBLE,
            storage_state VARCHAR DEFAULT 'internal', pruned_at TIMESTAMP,
            completed_at TIMESTAMP
        )"
    )
    store_catalog__add_columns(
        exec,
        list(
            artifact = STORE_CATALOG_STORAGE_COLS,
            esg_file = "deprecated BOOLEAN",
            file_catalog = c(
                "latest BOOLEAN",
                "replica BOOLEAN",
                "retracted BOOLEAN",
                "deprecated BOOLEAN"
            ),
            extraction_plan = "calendar VARCHAR",
            extraction_grid_source = "grid_elevation_m DOUBLE",
            extraction_result = STORE_CATALOG_STORAGE_COLS
        )
    )
    store_catalog__init_epw_morph_schema(exec)
    store_catalog__init_shift_run_schema(exec)
    # Create every queued table and column before the version row is
    # written and before any caller can read them.
    schema$flush()
    if (is.na(current_version)) {
        private$replace_rows(
            "store_meta",
            data.frame(
                key = "schema_version",
                value = STORE_SCHEMA_VERSION,
                updated_at = state__now_utc(),
                stringsAsFactors = FALSE
            ),
            "key"
        )
    }
    invisible(NULL)
}
# }}}

# Reject old manifests before any current-schema tables are created.
# This deliberately replaces the former best-effort migration path.
# store_catalog__assert_schema_version {{{
store_catalog__assert_schema_version <- function(private, existing_tables) {
    # A manifest with no tables was just created, so its store_meta is
    # empty and holds no version; there is nothing to read or reject.
    if (!length(existing_tables)) {
        return(invisible(NA_character_))
    }
    row <- tryCatch(
        store_catalog__read_where(
            private$conn,
            "store_meta",
            list(key = "schema_version")
        ),
        error = function(e) data.table::data.table()
    )
    current <- if (nrow(row)) {
        v <- as.character(row$value[[1L]])
        if (is.na(v) || !nzchar(v)) NA_character_ else v
    } else {
        NA_character_
    }
    if (is.na(current) || !identical(current, STORE_SCHEMA_VERSION)) {
        shown <- if (is.na(current)) "missing" else current
        reset_command <- store__reset_command(private$store_path)
        private$disconnect()
        cli::cli_abort(c(
            "Store schema version {.val {shown}} does not match the required version {.val {STORE_SCHEMA_VERSION}}.",
            "i" = "Use a different {.arg store} path, or rebuild this one with {.code {reset_command}}.",
            "i" = "The reset helper preserves the previous store as a backup by default."
        ))
    }
    # Return the version read here so init_schema() need not read it again.
    invisible(current)
}
# }}}

# store_catalog__init_epw_morph_schema {{{
store_catalog__init_epw_morph_schema <- function(exec) {
    exec(
        "CREATE TABLE IF NOT EXISTS epw_source (
            epw_id VARCHAR PRIMARY KEY, artifact_id VARCHAR, label VARCHAR, site_id VARCHAR,
            path VARCHAR, checksum VARCHAR, created_at TIMESTAMP, updated_at TIMESTAMP
        )"
    )
    exec(
        "CREATE TABLE IF NOT EXISTS epw_baseline_summary (
            baseline_row_id VARCHAR PRIMARY KEY, baseline_id VARCHAR, epw_id VARCHAR,
            epw_field VARCHAR, month INTEGER, stat VARCHAR, value DOUBLE,
            units VARCHAR, created_at TIMESTAMP
        )"
    )
    exec(
        "CREATE TABLE IF NOT EXISTS epw_climate_summary (
            summary_row_id VARCHAR PRIMARY KEY, summary_id VARCHAR, plan_id VARCHAR,
            site_id VARCHAR, source_id VARCHAR, experiment_id VARCHAR, variant_label VARCHAR,
            frequency VARCHAR, table_id VARCHAR, variable_id VARCHAR, period VARCHAR,
            month INTEGER, stat VARCHAR, value DOUBLE, units VARCHAR, lon DOUBLE, lat DOUBLE,
            years_json VARCHAR, coverage DOUBLE, n_records INTEGER, n_valid INTEGER,
            created_at TIMESTAMP
        )"
    )
    # A summary can combine several extraction files. Keep their plan
    # lineage normalized so source fragments do not divide statistics.
    exec(
        "CREATE TABLE IF NOT EXISTS epw_climate_summary_plan (
            summary_plan_id VARCHAR PRIMARY KEY, summary_id VARCHAR, plan_id VARCHAR, created_at TIMESTAMP
        )"
    )
    exec(
        "CREATE TABLE IF NOT EXISTS epw_morph_plan (
            morph_id VARCHAR PRIMARY KEY, epw_id VARCHAR, summary_id VARCHAR,
            reference_summary_id VARCHAR, baseline_id VARCHAR, label VARCHAR,
            by_json VARCHAR, recipe_json VARCHAR, strict BOOLEAN, status VARCHAR,
            created_at TIMESTAMP, updated_at TIMESTAMP, last_error VARCHAR
        )"
    )
    exec(
        "CREATE TABLE IF NOT EXISTS epw_morph_observed_reference (
            morph_id VARCHAR PRIMARY KEY, observed_summary_id VARCHAR, created_at TIMESTAMP
        )"
    )
    exec(
        "CREATE TABLE IF NOT EXISTS epw_morph_factor (
            factor_id VARCHAR PRIMARY KEY, morph_id VARCHAR, case_id VARCHAR, epw_field VARCHAR,
            variable_id VARCHAR, source_id VARCHAR, experiment_id VARCHAR, variant_label VARCHAR,
            period VARCHAR, month INTEGER, method VARCHAR, baseline DOUBLE, reference DOUBLE,
            future DOUBLE, delta DOUBLE, alpha DOUBLE, units VARCHAR, status VARCHAR
        )"
    )
    exec(
        "CREATE TABLE IF NOT EXISTS epw_morph_case (
            morph_case_id VARCHAR PRIMARY KEY, morph_id VARCHAR, case_id VARCHAR,
            source_id VARCHAR, experiment_id VARCHAR, variant_label VARCHAR, period VARCHAR,
            status VARCHAR, error_class VARCHAR, last_error VARCHAR, updated_at TIMESTAMP
        )"
    )
    exec(
        "CREATE TABLE IF NOT EXISTS epw_morph_diagnostic (
            diagnostic_id VARCHAR PRIMARY KEY, stage VARCHAR, severity VARCHAR, code VARCHAR,
            message VARCHAR, plan_id VARCHAR, summary_id VARCHAR, baseline_id VARCHAR,
            morph_id VARCHAR, case_id VARCHAR, variable_id VARCHAR, epw_field VARCHAR,
            period VARCHAR, month INTEGER, action VARCHAR
        )"
    )
    exec(
        "CREATE TABLE IF NOT EXISTS epw_morph_result (
            result_id VARCHAR PRIMARY KEY, morph_id VARCHAR, case_id VARCHAR, artifact_id VARCHAR,
            output_path VARCHAR, row_count INTEGER, output_type VARCHAR, sequence_id VARCHAR,
            weather_year INTEGER, calendar VARCHAR, stochastic_seed INTEGER, member_count INTEGER,
            provenance_json VARCHAR, storage_state VARCHAR DEFAULT 'internal',
            pruned_at TIMESTAMP, created_at TIMESTAMP
        )"
    )
    exec(
        "CREATE TABLE IF NOT EXISTS epw_output (
            output_id VARCHAR PRIMARY KEY, morph_id VARCHAR, case_id VARCHAR, result_id VARCHAR,
            artifact_id VARCHAR, path VARCHAR, source_id VARCHAR, experiment_id VARCHAR,
            variant_label VARCHAR, period VARCHAR, output_type VARCHAR, sequence_id VARCHAR,
            weather_year INTEGER, calendar VARCHAR, stochastic_seed INTEGER, member_count INTEGER,
            provenance_json VARCHAR, qa_status VARCHAR, readback_verified BOOLEAN, qa_json VARCHAR,
            package_version VARCHAR, storage_state VARCHAR DEFAULT 'internal',
            pruned_at TIMESTAMP, export_path VARCHAR, export_sha256 VARCHAR,
            export_size DOUBLE, created_at TIMESTAMP
        )"
    )
    # Existing stores may predate valid-row pooling, year-addressable
    # result/output columns, write-time QA columns, output package_version,
    # or v3.0.0 storage-state and external export tracking columns; add each
    # nullable column idempotently.
    year_cols <- c(
        "output_type VARCHAR",
        "sequence_id VARCHAR",
        "weather_year INTEGER",
        "calendar VARCHAR",
        "stochastic_seed INTEGER",
        "member_count INTEGER",
        "provenance_json VARCHAR"
    )
    qa_cols <- c(
        "qa_status VARCHAR",
        "readback_verified BOOLEAN",
        "qa_json VARCHAR"
    )
    export_cols <- c(
        "export_path VARCHAR",
        "export_sha256 VARCHAR",
        "export_size DOUBLE"
    )
    store_catalog__add_columns(
        exec,
        list(
            epw_climate_summary = "n_valid INTEGER",
            epw_morph_result = c(year_cols, STORE_CATALOG_STORAGE_COLS),
            epw_output = c(
                "result_id VARCHAR",
                year_cols,
                qa_cols,
                "package_version VARCHAR",
                STORE_CATALOG_STORAGE_COLS,
                export_cols
            )
        )
    )
    invisible(NULL)
}
# }}}

# Persist task intent, resolved inputs, case fulfilment, and stage
# events so a failed workflow can be inspected and resumed later.
# store_catalog__init_shift_run_schema {{{
store_catalog__init_shift_run_schema <- function(exec) {
    exec(
        "CREATE TABLE IF NOT EXISTS shift_run (
            run_id VARCHAR PRIMARY KEY, task VARCHAR, spec_hash VARCHAR, spec_json VARCHAR,
            resolved_spec_json VARCHAR, status VARCHAR, current_stage VARCHAR, query_id VARCHAR,
            reference_query_id VARCHAR, plan_ids_json VARCHAR, reference_plan_ids_json VARCHAR,
            morph_id VARCHAR, output_dir VARCHAR, package_version VARCHAR,
            environment_json VARCHAR, write_lock BOOLEAN, started_at TIMESTAMP,
            updated_at TIMESTAMP, completed_at TIMESTAMP, last_error VARCHAR
        )"
    )
    exec(
        "CREATE TABLE IF NOT EXISTS shift_run_case (
            run_case_id VARCHAR PRIMARY KEY, run_id VARCHAR, case_id VARCHAR, source_id VARCHAR,
            experiment_id VARCHAR, variant_label VARCHAR, grid_label VARCHAR, period VARCHAR,
            years_json VARCHAR, required BOOLEAN, status VARCHAR, output_id VARCHAR,
            export_path VARCHAR, exports_json VARCHAR, missing_reason VARCHAR, updated_at TIMESTAMP
        )"
    )
    exec(
        "CREATE TABLE IF NOT EXISTS shift_run_event (
            event_id VARCHAR PRIMARY KEY, run_id VARCHAR, step_id VARCHAR, stage VARCHAR,
            status VARCHAR, message VARCHAR, details_json VARCHAR, created_at TIMESTAMP
        )"
    )
    # A run can have multiple foreground/background attempts. Keeping
    # jobs separate preserves process and log history across resume.
    exec(
        "CREATE TABLE IF NOT EXISTS shift_run_job (
            job_id VARCHAR PRIMARY KEY, run_id VARCHAR, step_id VARCHAR, attempt INTEGER,
            mode VARCHAR, status VARCHAR, pid INTEGER, hostname VARCHAR, log_path VARCHAR,
            ui_json VARCHAR, cancel_requested_at TIMESTAMP, started_at TIMESTAMP,
            heartbeat_at TIMESTAMP, completed_at TIMESTAMP, exit_code INTEGER,
            last_error VARCHAR, created_at TIMESTAMP, updated_at TIMESTAMP
        )"
    )
    # A step records one independently inspectable stage invocation.
    # The returned stage carries run/step identity into the next call;
    # stale or terminal inputs fork a child run instead of mutating it.
    exec(
        "CREATE TABLE IF NOT EXISTS shift_run_step (
            step_id VARCHAR PRIMARY KEY, run_id VARCHAR, ordinal INTEGER, task VARCHAR,
            spec_hash VARCHAR, spec_json VARCHAR, input_stage_json VARCHAR, output_stage_json VARCHAR,
            status VARCHAR, resumable BOOLEAN, nonresumable_reason VARCHAR,
            started_at TIMESTAMP, updated_at TIMESTAMP, completed_at TIMESTAMP, last_error VARCHAR
        )"
    )
    store_catalog__add_columns(
        exec,
        list(
            shift_run = c("environment_json VARCHAR", "write_lock BOOLEAN"),
            shift_run_case = "exports_json VARCHAR"
        )
    )
    invisible(NULL)
}
# }}}

# Read one explicitly requested artifact set with a single manifest query.
# NULL preserves the complete-table behavior; an empty selection still keeps
# the manifest schema, and missing IDs fail before any artifact file is read.
# Chunked IN (...) reader avoiding full-table DuckDB scans and unbounded SQL literals.
# Accepts either an open EsgStore or a valid DuckDB connection.
# store_catalog__read_in {{{
store_catalog__read_in <- function(
    conn,
    table,
    column,
    values,
    extra_where = NULL
) {
    checkmate::assert_string(table, min.chars = 1L)
    checkmate::assert_string(column, min.chars = 1L)
    conn <- store_catalog__resolve_conn(conn)
    q_table <- ddb_ident(conn, table)
    q_col <- ddb_ident(conn, column)
    if (is.factor(values)) {
        values <- as.character(values)
    }
    values <- collapse::funique(collapse::na_rm(values), sort = FALSE)
    n <- length(values)
    suffix <- if (!is.null(extra_where) && nzchar(extra_where)) {
        paste0(" AND (", extra_where, ")")
    } else {
        ""
    }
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
                paste(ddb_literal(conn, values), collapse = ","),
                ")",
                suffix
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
                paste(ddb_literal(conn, values[s:e]), collapse = ","),
                ")",
                suffix
            )
        )
    })
    data.table::rbindlist(chunks, use.names = TRUE)
}
# }}}

# Read rows from a manifest table using an optional SQL WHERE predicate or
# named column-to-value filter list. Accepts either an open EsgStore or a
# valid DuckDB connection and chunks any large IN (...) list at 2,000 keys.
# store_catalog__read_where {{{
store_catalog__read_where <- function(
    conn,
    table,
    where = NULL,
    extra_where = NULL
) {
    checkmate::assert_string(table, min.chars = 1L)
    conn <- store_catalog__resolve_conn(conn)
    q_table <- ddb_ident(conn, table)

    max_clauses <- (if (is.list(where)) length(where) else 1L) + 1L
    clauses <- character(max_clauses)
    n_clauses <- 0L
    chunk_col <- NULL
    chunk_vals <- NULL
    extra_filters <- list()

    if (is.character(where)) {
        checkmate::assert_string(where, min.chars = 1L)
        n_clauses <- n_clauses + 1L
        clauses[[n_clauses]] <- sprintf("(%s)", where)
    } else if (is.list(where)) {
        if (length(where)) {
            checkmate::assert_named(where, type = "unique")
            for (col in names(where)) {
                vals <- where[[col]]
                if (is.null(vals)) {
                    next
                }
                if (is.factor(vals)) {
                    vals <- as.character(vals)
                }
                vals <- collapse::funique(collapse::na_rm(vals), sort = FALSE)
                n <- length(vals)
                if (!n) {
                    return(data.table::as.data.table(ddb_query(
                        conn,
                        paste0("SELECT * FROM ", q_table, " WHERE FALSE")
                    )))
                }
                if (n == 1L) {
                    n_clauses <- n_clauses + 1L
                    clauses[[n_clauses]] <- sprintf(
                        "%s = %s",
                        ddb_ident(conn, col),
                        ddb_literal(conn, vals)
                    )
                } else if (n <= 2000L) {
                    n_clauses <- n_clauses + 1L
                    clauses[[n_clauses]] <- sprintf(
                        "%s IN (%s)",
                        ddb_ident(conn, col),
                        paste(ddb_literal(conn, vals), collapse = ",")
                    )
                } else if (is.null(chunk_col)) {
                    chunk_col <- col
                    chunk_vals <- vals
                } else {
                    extra_filters[[col]] <- vals
                }
            }
        }
    } else if (!is.null(where)) {
        cli::cli_abort(
            "`where` must be `NULL`, a single SQL string, or a named list of column filters."
        )
    }

    if (!is.null(extra_where) && nzchar(extra_where)) {
        checkmate::assert_string(extra_where, min.chars = 1L)
        n_clauses <- n_clauses + 1L
        clauses[[n_clauses]] <- sprintf("(%s)", extra_where)
    }
    clauses <- clauses[seq_len(n_clauses)]

    if (!is.null(chunk_col)) {
        combined_extra <- if (length(clauses)) {
            paste(clauses, collapse = " AND ")
        } else {
            NULL
        }
        out <- store_catalog__read_in(
            conn,
            table,
            chunk_col,
            chunk_vals,
            extra_where = combined_extra
        )
        if (length(extra_filters) && nrow(out)) {
            for (col in names(extra_filters)) {
                out <- out[out[[col]] %in% extra_filters[[col]]]
            }
        }
        return(out)
    }

    sql <- if (length(clauses)) {
        paste0(
            "SELECT * FROM ",
            q_table,
            " WHERE ",
            paste(clauses, collapse = " AND ")
        )
    } else {
        paste0("SELECT * FROM ", q_table)
    }
    data.table::as.data.table(ddb_query(conn, sql))
}
# }}}

# store_catalog__artifact_rows {{{
store_catalog__artifact_rows <- function(conn, artifact_id = NULL) {
    if (is.null(artifact_id)) {
        return(ddb_read_table(conn, "artifact"))
    }
    checkmate::assert_character(
        artifact_id,
        any.missing = FALSE,
        min.chars = 1L
    )
    ids <- collapse::funique(artifact_id, sort = FALSE)
    rows <- as.data.frame(store_catalog__read_in(
        conn,
        "artifact",
        "artifact_id",
        ids
    ))
    missing <- setdiff(ids, rows$artifact_id)
    if (length(missing)) {
        cli::cli_abort(
            "Artifact ID(s) {.val {missing}} were not found in the store manifest."
        )
    }
    rows[collapse::fmatch(ids, rows$artifact_id), , drop = FALSE]
}
# }}}

STORE_ARTIFACT_KINDS <- c(
    "query",
    "dict",
    "source",
    "cmip6_index",
    "netcdf",
    "extract",
    "output"
)
STORE_ARTIFACT_ROLES <- c(
    "input",
    "source",
    "download",
    "derived",
    "output"
)
STORE_ARTIFACT_STATUSES <- c("planned", "available", "failed", "missing")
STORE_ARTIFACT_CHECKSUM_TYPES <- c("md5", "sha256")
STORE_ARTIFACT_DEFAULT_ROLES <- c(
    query = "input",
    dict = "input",
    source = "source",
    cmip6_index = "input",
    netcdf = "download",
    extract = "derived",
    output = "output"
)

# Register one or more file artifacts in a single manifest lock and write batch.
# Accepts either a list of named specification lists or a data frame whose rows
# describe artifacts. Preserves exact artifact_id hashing, role inference, and
# all-or-nothing validation semantics before mutating the manifest.
# store_catalog__register_artifacts {{{
store_catalog__register_artifacts <- function(self, private, specs) {
    private$check_open()
    is_df <- is.data.frame(specs)
    if (!is_df && !is.list(specs)) {
        cli::cli_abort(
            "`specs` must be a list of artifact specifications or a data frame."
        )
    }
    n <- if (is_df) nrow(specs) else length(specs)
    if (!n) {
        return(character())
    }

    if (is_df) {
        spec_names <- names(specs)
        if (!all(c("kind", "path") %in% spec_names)) {
            cli::cli_abort(
                "Artifact specification data frame must include `kind` and `path` columns."
            )
        }
        kind_vec <- specs[["kind"]]
        checkmate::assert_character(kind_vec, any.missing = FALSE, len = n)
        checkmate::assert_subset(kind_vec, STORE_ARTIFACT_KINDS)

        path_vec <- specs[["path"]]
        checkmate::assert_character(
            path_vec,
            any.missing = FALSE,
            min.chars = 1L,
            len = n
        )

        if ("status" %in% spec_names) {
            status_vec <- specs[["status"]]
            checkmate::assert_character(
                status_vec,
                any.missing = FALSE,
                len = n
            )
            checkmate::assert_subset(status_vec, STORE_ARTIFACT_STATUSES)
        } else {
            status_vec <- rep.int("available", n)
        }

        if ("storage_state" %in% spec_names) {
            storage_state_vec <- specs[["storage_state"]]
            checkmate::assert_character(
                storage_state_vec,
                any.missing = FALSE,
                len = n
            )
            checkmate::assert_subset(storage_state_vec, STATE_STORAGE_STATES)
        } else {
            storage_state_vec <- rep.int("internal", n)
        }

        if ("checksum_type" %in% spec_names) {
            checksum_type_vec <- specs[["checksum_type"]]
            checkmate::assert_character(
                checksum_type_vec,
                any.missing = FALSE,
                len = n
            )
            checkmate::assert_subset(
                checksum_type_vec,
                STORE_ARTIFACT_CHECKSUM_TYPES
            )
        } else {
            checksum_type_vec <- rep.int("sha256", n)
        }

        if ("metadata" %in% spec_names) {
            metadata_list <- specs[["metadata"]]
            checkmate::assert_list(metadata_list, len = n)
            for (i in seq_len(n)) {
                checkmate::assert_list(metadata_list[[i]], null.ok = TRUE)
            }
        } else {
            metadata_list <- NULL
        }

        if ("role" %in% spec_names) {
            role_raw <- as.character(specs[["role"]])
            role_infer <- is.na(role_raw)
            role_vec <- role_raw
        } else {
            role_infer <- rep.int(TRUE, n)
            role_vec <- rep.int(NA_character_, n)
        }

        if ("size" %in% spec_names) {
            size_vec <- as.numeric(specs[["size"]])
            size_missing <- is.na(size_vec)
        } else {
            size_vec <- rep.int(NA_real_, n)
            size_missing <- rep.int(TRUE, n)
        }

        if ("checksum" %in% spec_names) {
            checksum_vec <- as.character(specs[["checksum"]])
            checksum_vec[is.na(checksum_vec)] <- NA_character_
            checksum_missing <- is.na(checksum_vec)
        } else {
            checksum_vec <- rep.int(NA_character_, n)
            checksum_missing <- rep.int(TRUE, n)
        }

        chr_col <- function(col_name) {
            if (col_name %in% spec_names) {
                val <- as.character(specs[[col_name]])
                val[is.na(val)] <- NA_character_
                val
            } else {
                rep.int(NA_character_, n)
            }
        }
        project_vec <- chr_col("project")
        query_id_vec <- chr_col("query_id")
        file_key_vec <- chr_col("file_key")
        dict_id_vec <- chr_col("dict_id")
        source_url_vec <- chr_col("source_url")
        source_repo_vec <- chr_col("source_repo")
        source_tag_vec <- chr_col("source_tag")
        source_commit_vec <- chr_col("source_commit")

        # Match single-item register_artifact() hash identity where omitted
        # optional links are NULL rather than NA_character_.
        hash_opt_col <- function(vec) {
            out <- vector("list", n)
            present <- collapse::whichNA(vec, invert = TRUE)
            for (i in present) {
                out[[i]] <- vec[[i]]
            }
            out
        }
        file_key_hash <- hash_opt_col(file_key_vec)
        dict_id_hash <- hash_opt_col(dict_id_vec)
        source_commit_hash <- hash_opt_col(source_commit_vec)
    } else {
        kind_vec <- character(n)
        path_vec <- character(n)
        role_vec <- rep.int(NA_character_, n)
        role_infer <- logical(n)
        role_raw_list <- vector("list", n)
        project_vec <- rep.int(NA_character_, n)
        status_vec <- character(n)
        storage_state_vec <- character(n)
        checksum_vec <- rep.int(NA_character_, n)
        checksum_missing <- logical(n)
        checksum_type_vec <- character(n)
        size_vec <- rep.int(NA_real_, n)
        size_missing <- logical(n)
        query_id_vec <- rep.int(NA_character_, n)
        file_key_vec <- rep.int(NA_character_, n)
        dict_id_vec <- rep.int(NA_character_, n)
        source_url_vec <- rep.int(NA_character_, n)
        source_repo_vec <- rep.int(NA_character_, n)
        source_tag_vec <- rep.int(NA_character_, n)
        source_commit_vec <- rep.int(NA_character_, n)
        file_key_hash <- vector("list", n)
        dict_id_hash <- vector("list", n)
        source_commit_hash <- vector("list", n)
        metadata_list <- vector("list", n)

        for (i in seq_len(n)) {
            spec <- specs[[i]]
            checkmate::assert_list(spec)
            nm <- names(spec)

            kind_i <- spec[["kind"]]
            checkmate::assert_choice(kind_i, STORE_ARTIFACT_KINDS)
            kind_vec[[i]] <- kind_i

            path_i <- spec[["path"]]
            checkmate::assert_string(path_i, min.chars = 1L)
            path_vec[[i]] <- path_i

            status_i <- if ("status" %in% nm) spec[["status"]] else "available"
            checkmate::assert_choice(status_i, STORE_ARTIFACT_STATUSES)
            status_vec[[i]] <- status_i

            ss_i <- if ("storage_state" %in% nm) {
                spec[["storage_state"]]
            } else {
                "internal"
            }
            checkmate::assert_choice(ss_i, STATE_STORAGE_STATES)
            storage_state_vec[[i]] <- ss_i

            ct_i <- if ("checksum_type" %in% nm) {
                spec[["checksum_type"]]
            } else {
                "sha256"
            }
            checkmate::assert_choice(ct_i, STORE_ARTIFACT_CHECKSUM_TYPES)
            checksum_type_vec[[i]] <- ct_i

            meta_i <- if ("metadata" %in% nm) spec[["metadata"]] else list()
            checkmate::assert_list(meta_i, null.ok = TRUE)
            metadata_list[[i]] <- meta_i

            role_i <- if ("role" %in% nm) spec[["role"]] else NULL
            if (is.null(role_i)) {
                role_infer[[i]] <- TRUE
            } else {
                role_raw_list[[i]] <- role_i
            }

            sz_i <- if ("size" %in% nm) spec[["size"]] else NULL
            if (is.null(sz_i)) {
                size_missing[[i]] <- TRUE
            } else {
                size_vec[[i]] <- as.numeric(sz_i)
            }

            cs_i <- if ("checksum" %in% nm) spec[["checksum"]] else NULL
            if (is.null(cs_i)) {
                checksum_missing[[i]] <- TRUE
            } else {
                checksum_vec[[i]] <- state__chr1(cs_i)
            }

            project_vec[[i]] <- state__chr1(spec[["project"]])
            query_id_vec[[i]] <- state__chr1(spec[["query_id"]])
            fk_i <- spec[["file_key"]]
            di_i <- spec[["dict_id"]]
            sc_i <- spec[["source_commit"]]
            if (!is.null(fk_i)) {
                file_key_hash[[i]] <- fk_i
                file_key_vec[[i]] <- state__chr1(fk_i)
            }
            if (!is.null(di_i)) {
                dict_id_hash[[i]] <- di_i
                dict_id_vec[[i]] <- state__chr1(di_i)
            }
            source_url_vec[[i]] <- state__chr1(spec[["source_url"]])
            source_repo_vec[[i]] <- state__chr1(spec[["source_repo"]])
            source_tag_vec[[i]] <- state__chr1(spec[["source_tag"]])
            if (!is.null(sc_i)) {
                source_commit_hash[[i]] <- sc_i
                source_commit_vec[[i]] <- state__chr1(sc_i)
            }
        }
    }

    private$with_store_lock({
        abs_paths <- vapply(
            path_vec,
            store_abs_path,
            character(1L),
            root = private$store_path,
            USE.NAMES = FALSE
        )
        root_prefix <- paste0(
            sub("/+$", "", store_normalize_path(private$store_path)),
            "/"
        )
        rel_paths <- character(length(abs_paths))
        for (i in seq_along(abs_paths)) {
            if (
                identical(storage_state_vec[[i]], "external") &&
                    !startsWith(abs_paths[[i]], root_prefix)
            ) {
                rel_paths[[i]] <- abs_paths[[i]]
            } else {
                rel_paths[[i]] <- store_rel_path(
                    abs_paths[[i]],
                    root = private$store_path
                )
            }
        }
        if (any(role_infer)) {
            role_vec[role_infer] <- unname(
                STORE_ARTIFACT_DEFAULT_ROLES[kind_vec[role_infer]]
            )
        }
        explicit_roles <- collapse::whichv(role_infer, FALSE)
        if (length(explicit_roles)) {
            if (is_df) {
                checkmate::assert_subset(
                    role_vec[explicit_roles],
                    STORE_ARTIFACT_ROLES
                )
            } else {
                for (i in explicit_roles) {
                    checkmate::assert_choice(
                        role_raw_list[[i]],
                        STORE_ARTIFACT_ROLES
                    )
                    role_vec[[i]] <- role_raw_list[[i]]
                }
            }
        }

        exists_vec <- file.exists(abs_paths)
        need_size <- size_missing & exists_vec
        if (any(need_size)) {
            size_vec[need_size] <- as.numeric(
                file.info(abs_paths[need_size], extra_cols = FALSE)$size
            )
        }
        need_hash <- collapse::whichv(
            checksum_missing & exists_vec & status_vec == "available",
            TRUE
        )
        if (length(need_hash)) {
            hash_keys <- paste0(
                checksum_type_vec[need_hash],
                "\r",
                abs_paths[need_hash]
            )
            uniq_pos <- collapse::whichv(duplicated(hash_keys), FALSE)
            uniq_idx <- need_hash[uniq_pos]
            uniq_hashes <- vapply(
                uniq_idx,
                function(i) {
                    store_hash_file(abs_paths[[i]], checksum_type_vec[[i]])
                },
                character(1L)
            )
            checksum_vec[need_hash] <- uniq_hashes[collapse::fmatch(
                hash_keys,
                hash_keys[uniq_pos]
            )]
        }

        artifact_ids <- vapply(
            seq_len(n),
            function(i) {
                state__hash(
                    kind_vec[[i]],
                    rel_paths[[i]],
                    checksum_vec[[i]],
                    file_key_hash[[i]],
                    dict_id_hash[[i]],
                    source_commit_hash[[i]]
                )
            },
            character(1L)
        )
        empty_meta_json <- as.character(jsonlite::toJSON(
            list(),
            auto_unbox = TRUE,
            null = "null"
        ))
        metadata_json <- if (is.null(metadata_list)) {
            rep.int(empty_meta_json, n)
        } else {
            vapply(
                metadata_list,
                function(meta) {
                    if (
                        is.null(meta) ||
                            (length(meta) == 0L && is.null(names(meta)))
                    ) {
                        empty_meta_json
                    } else {
                        as.character(jsonlite::toJSON(
                            meta,
                            auto_unbox = TRUE,
                            null = "null"
                        ))
                    }
                },
                character(1L)
            )
        }

        now <- state__now_utc()
        rows <- data.frame(
            artifact_id = artifact_ids,
            kind = kind_vec,
            role = role_vec,
            project = project_vec,
            relative_path = rel_paths,
            checksum = checksum_vec,
            checksum_type = checksum_type_vec,
            size = as.numeric(size_vec),
            status = status_vec,
            query_id = query_id_vec,
            file_key = file_key_vec,
            dict_id = dict_id_vec,
            source_url = source_url_vec,
            source_repo = source_repo_vec,
            source_tag = source_tag_vec,
            source_commit = source_commit_vec,
            metadata_json = metadata_json,
            storage_state = storage_state_vec,
            pruned_at = state__na_utc(n),
            created_at = rep(now, n),
            updated_at = rep(now, n),
            stringsAsFactors = FALSE
        )
        if (anyDuplicated(rows$artifact_id)) {
            rows <- rows[
                !duplicated(rows$artifact_id, fromLast = TRUE),
                ,
                drop = FALSE
            ]
        }
        private$replace_rows("artifact", rows, "artifact_id")
        artifact_ids
    })
}
# }}}

# store_catalog__register_artifact {{{
store_catalog__register_artifact <- function(
    self,
    private,
    kind,
    path,
    role = NULL,
    project = NULL,
    status = "available",
    checksum = NULL,
    checksum_type = "sha256",
    size = NULL,
    query_id = NULL,
    file_key = NULL,
    dict_id = NULL,
    source_url = NULL,
    source_repo = NULL,
    source_tag = NULL,
    source_commit = NULL,
    metadata = list()
) {
    store_catalog__register_artifacts(
        self,
        private,
        list(list(
            kind = kind,
            path = path,
            role = role,
            project = project,
            status = status,
            checksum = checksum,
            checksum_type = checksum_type,
            size = size,
            query_id = query_id,
            file_key = file_key,
            dict_id = dict_id,
            source_url = source_url,
            source_repo = source_repo,
            source_tag = source_tag,
            source_commit = source_commit,
            metadata = metadata
        ))
    )[[1L]]
}
# }}}

# store_catalog__artifact_path {{{
store_catalog__artifact_path <- function(self, private, artifact_id) {
    private$check_open()
    checkmate::assert_character(
        artifact_id,
        any.missing = FALSE,
        min.chars = 1L
    )
    rows <- store_catalog__artifact_rows(private$conn, artifact_id)
    paths <- rows$relative_path[match(artifact_id, rows$artifact_id)]
    vapply(
        paths,
        store_abs_path,
        character(1L),
        root = private$store_path,
        USE.NAMES = FALSE
    )
}
# }}}

# store_catalog__validate {{{
store_catalog__validate <- function(self, private, artifact_id = NULL) {
    private$check_open()
    artifacts <- data.table::as.data.table(store_catalog__artifact_rows(
        private$conn,
        artifact_id
    ))
    if (!nrow(artifacts)) {
        return(data.table::data.table(
            artifact_id = character(),
            kind = character(),
            expected_path = character(),
            exists = logical(),
            checksum_ok = logical(),
            size_ok = logical(),
            status = character(),
            storage_state = character()
        ))
    }

    artifacts <- store_catalog__normalize_storage_state(
        artifacts,
        default_state = "internal",
        include_export = FALSE
    )
    data.table::set(
        artifacts,
        j = "expected_path",
        value = vapply(
            artifacts$relative_path,
            store_abs_path,
            character(1L),
            root = private$store_path,
            USE.NAMES = FALSE
        )
    )
    exists <- file.exists(artifacts$expected_path)
    data.table::set(artifacts, j = "exists", value = exists)
    checksum_ok <- rep(NA, nrow(artifacts))
    need_hash <- collapse::whichv(
        exists & !is.na(artifacts$checksum) & nzchar(artifacts$checksum),
        TRUE
    )
    if (length(need_hash)) {
        checksum_ok[need_hash] <- vapply(
            need_hash,
            function(i) {
                identical(
                    tolower(store_hash_file(
                        artifacts$expected_path[[i]],
                        artifacts$checksum_type[[i]]
                    )),
                    tolower(artifacts$checksum[[i]])
                )
            },
            logical(1L)
        )
    }
    data.table::set(artifacts, j = "checksum_ok", value = checksum_ok)

    size_ok <- rep(NA, nrow(artifacts))
    need_size <- collapse::whichv(exists & !is.na(artifacts$size), TRUE)
    if (length(need_size)) {
        actual_sizes <- as.numeric(
            file.info(
                artifacts$expected_path[need_size],
                extra_cols = FALSE
            )$size
        )
        expected_sizes <- as.numeric(artifacts$size[need_size])
        size_ok[need_size] <- !is.na(actual_sizes) &
            actual_sizes == expected_sizes
    }
    data.table::set(artifacts, j = "size_ok", value = size_ok)
    effective_status <- data.table::fifelse(
        artifacts[["storage_state"]] == "pruned",
        "pruned",
        as.character(artifacts[["status"]])
    )
    data.table::set(artifacts, j = "status", value = effective_status)
    artifacts[,
        .SD,
        .SDcols = c(
            "artifact_id",
            "kind",
            "expected_path",
            "exists",
            "checksum_ok",
            "size_ok",
            "status",
            "storage_state"
        )
    ]
}
# }}}

# store_catalog__add_query {{{
store_catalog__add_query <- function(
    self,
    private,
    query,
    label = NULL,
    track = FALSE
) {
    private$check_open()
    if (!inherits(query, "EsgQuery")) {
        cli::cli_abort("`query` must be an {.cls EsgQuery} object.")
    }
    checkmate::assert_string(label, null.ok = TRUE)
    checkmate::assert_flag(track)

    private$with_store_lock({
        payload <- store_catalog__query_payload(query)
        query_id <- payload$query_id
        qid <- query_id
        query_file <- file.path(
            private$query_dir,
            sprintf("query-%s.json", query_id)
        )
        query$save(query_file)

        now <- state__now_utc()
        existing <- store_catalog__read_in(
            private$conn,
            "esg_query",
            "query_id",
            qid
        )
        created_at <- if (nrow(existing)) {
            existing$created_at[[1L]]
        } else {
            now
        }
        tracked <- if (nrow(existing)) {
            state__flag(existing$tracked[[1L]]) || isTRUE(track)
        } else {
            isTRUE(track)
        }
        if (is.null(label) && nrow(existing)) {
            label <- state__chr1(existing$label[[1L]])
            if (is.na(label)) label <- NULL
        }

        row <- data.frame(
            query_id = query_id,
            label = state__chr1(label),
            index_node = payload$index_node,
            query_file = store_rel_path(query_file, private$store_path),
            parameter_json = payload$parameter_json,
            tracked = tracked,
            created_at = created_at,
            updated_at = now,
            last_checked_at = as.POSIXct(NA),
            package_version = as.character(utils::packageVersion("epwshiftr")),
            stringsAsFactors = FALSE
        )
        private$replace_rows("esg_query", row, "query_id")
        self$register_artifact(
            kind = "query",
            path = query_file,
            role = "input",
            project = "CMIP6",
            query_id = query_id,
            metadata = list(result_type = "EsgQuery")
        )
        query_id
    })
}
# }}}

# store_catalog__tag_query {{{
store_catalog__tag_query <- function(
    self,
    private,
    query_id,
    tag,
    replace = FALSE
) {
    private$check_open()
    checkmate::assert_string(query_id, min.chars = 1L)
    checkmate::assert_character(
        tag,
        any.missing = FALSE,
        min.len = 1L,
        unique = TRUE
    )
    checkmate::assert_flag(replace)
    private$with_store_lock({
        store_catalog__get_query_row(private, query_id)
        if (isTRUE(replace)) {
            store_catalog__delete_in(
                private$conn,
                "esg_query_tag",
                "query_id",
                query_id
            )
        }
        now <- state__now_utc()
        rows <- data.frame(
            tag_id = vapply(
                tag,
                function(value) state__hash(query_id, value),
                character(1L)
            ),
            query_id = query_id,
            tag = tag,
            created_at = now,
            stringsAsFactors = FALSE
        )
        private$append_new_rows("esg_query_tag", rows, "tag_id")
        self$query_tags(query_id)
    })
}
# }}}

# store_catalog__untag_query {{{
store_catalog__untag_query <- function(self, private, query_id, tag = NULL) {
    store_catalog__delete_query_links(
        private,
        "esg_query_tag",
        "tag_id",
        query_id,
        "tag",
        tag
    )
    self$query_tags(query_id)
}
# }}}

# store_catalog__query_tags {{{
store_catalog__query_tags <- function(self, private, query_id = NULL) {
    private$check_open()
    checkmate::assert_character(
        query_id,
        any.missing = FALSE,
        min.len = 1L,
        unique = TRUE,
        null.ok = TRUE
    )
    tags <- if (is.null(query_id)) {
        private$read_table("esg_query_tag")
    } else {
        store_catalog__read_in(
            private$conn,
            "esg_query_tag",
            "query_id",
            query_id
        )
    }
    tags[]
}
# }}}

# store_catalog__require_query {{{
store_catalog__require_query <- function(
    self,
    private,
    query_id,
    parent_query_id
) {
    private$check_open()
    checkmate::assert_string(query_id, min.chars = 1L)
    checkmate::assert_string(parent_query_id, min.chars = 1L)
    if (identical(query_id, parent_query_id)) {
        cli::cli_abort("A query cannot require itself.")
    }
    private$with_store_lock({
        store_catalog__get_query_row(private, query_id)
        store_catalog__get_query_row(private, parent_query_id)
        now <- state__now_utc()
        row <- data.frame(
            dependency_id = state__hash(query_id, parent_query_id),
            query_id = query_id,
            parent_query_id = parent_query_id,
            created_at = now,
            stringsAsFactors = FALSE
        )
        private$append_new_rows(
            "esg_query_dependency",
            row,
            "dependency_id"
        )
        self$query_graph(
            query_id = query_id,
            direction = "parents",
            recursive = FALSE
        )
    })
}
# }}}

# store_catalog__unrequire_query {{{
store_catalog__unrequire_query <- function(
    self,
    private,
    query_id,
    parent_query_id = NULL
) {
    store_catalog__delete_query_links(
        private,
        "esg_query_dependency",
        "dependency_id",
        query_id,
        "parent_query_id",
        parent_query_id
    )
    self$query_graph(
        query_id = query_id,
        direction = "parents",
        recursive = FALSE
    )
}
# }}}

# store_catalog__query_graph {{{
store_catalog__query_graph <- function(
    self,
    private,
    query_id = NULL,
    direction = c("children", "parents", "both"),
    recursive = TRUE
) {
    private$check_open()
    checkmate::assert_string(query_id, null.ok = TRUE)
    checkmate::assert_flag(recursive)
    direction <- match.arg(direction)
    edges <- private$read_table("esg_query_dependency")
    if (is.null(query_id) || !nrow(edges)) {
        return(edges[])
    }
    ids <- store_catalog__query_related_ids(
        private,
        query_id,
        direction = direction,
        recursive = recursive
    )
    edges[
        edges[["query_id"]] %in%
            ids |
            edges[["parent_query_id"]] %in% ids
    ][]
}
# }}}

# store_catalog__queries {{{
store_catalog__queries <- function(self, private, tracked = NULL) {
    private$check_open()
    checkmate::assert_flag(tracked, null.ok = TRUE)
    queries <- if (is.null(tracked)) {
        private$read_table("esg_query")
    } else {
        store_catalog__read_where(
            private$conn,
            "esg_query",
            list(tracked = isTRUE(tracked))
        )
    }
    queries[]
}
# }}}

# store_catalog__query_files {{{
store_catalog__query_files <- function(self, private, query_id, status = NULL) {
    private$check_open()
    checkmate::assert_string(query_id, min.chars = 1L)
    checkmate::assert_character(
        status,
        any.missing = FALSE,
        unique = TRUE,
        null.ok = TRUE
    )
    store_catalog__get_query_row(private, query_id)

    qid <- query_id
    links <- store_catalog__read_where(
        private$conn,
        "esg_query_file",
        list(query_id = qid, status = status)
    )
    if (!nrow(links)) {
        return(data.table::data.table())
    }

    files <- store_catalog__read_in(
        private$conn,
        "esg_file",
        "file_key",
        links$file_key
    )
    out <- collapse::join(
        links,
        files,
        on = "file_key",
        how = "left",
        multiple = TRUE,
        suffix = c(".x", ".y"),
        verbose = 0L
    )
    data.table::setcolorder(
        out,
        c(
            "query_id",
            "file_key",
            "status",
            setdiff(names(out), c("query_id", "file_key", "status"))
        )
    )
    out[]
}
# }}}

# store_catalog__preview_update_queries {{{
store_catalog__preview_update_queries <- function(
    self,
    private,
    query_id = NULL,
    tracked = TRUE,
    tag = NULL,
    children = FALSE,
    detail = FALSE,
    all = TRUE,
    limit = FALSE,
    fields = "*",
    ...
) {
    private$check_open()
    checkmate::assert_character(
        query_id,
        any.missing = FALSE,
        min.len = 1L,
        unique = TRUE,
        null.ok = TRUE
    )
    checkmate::assert_flag(tracked, null.ok = TRUE)
    checkmate::assert_character(
        tag,
        any.missing = FALSE,
        min.len = 1L,
        unique = TRUE,
        null.ok = TRUE
    )
    checkmate::assert_flag(children)
    checkmate::assert_flag(detail)

    rows <- store_catalog__select_query_rows(
        private,
        query_id = store_catalog__resolve_query_selection(
            private,
            query_id = query_id,
            tag = tag,
            children = children
        ),
        tracked = if (is.null(query_id)) tracked else NULL
    )
    if (!nrow(rows)) {
        empty <- data.table::data.table()
        if (isTRUE(detail)) {
            return(list(summary = empty, changes = empty))
        }
        return(empty)
    }

    previews <- vector("list", nrow(rows))
    for (i in seq_len(nrow(rows))) {
        query <- store_catalog__load_query(private, rows[i])
        files <- query$collect(
            type = "File",
            fields = fields,
            all = all,
            limit = limit,
            ...
        )
        previews[[i]] <- store_catalog__preview_query_update(
            private,
            row = rows[i],
            files = files
        )
    }

    summary <- data.table::rbindlist(
        lapply(previews, `[[`, "summary"),
        fill = TRUE
    )
    if (!isTRUE(detail)) {
        return(summary[])
    }
    changes <- data.table::rbindlist(
        lapply(previews, `[[`, "changes"),
        fill = TRUE
    )
    list(summary = summary[], changes = changes[])
}
# }}}

# store_catalog__update_queries {{{
store_catalog__update_queries <- function(
    self,
    private,
    query_id = NULL,
    tracked = TRUE,
    tag = NULL,
    children = FALSE,
    enqueue = FALSE,
    downloader = NULL,
    replica = "auto",
    session_label = NULL,
    service = "HTTPServer",
    check = TRUE,
    check_concurrency = NULL,
    check_cache_seconds = 3600L,
    strategy = DATA_NODE_STRATEGIES,
    all = TRUE,
    limit = FALSE,
    fields = "*",
    ...
) {
    private$check_open()
    checkmate::assert_character(
        query_id,
        any.missing = FALSE,
        min.len = 1L,
        unique = TRUE,
        null.ok = TRUE
    )
    checkmate::assert_flag(tracked, null.ok = TRUE)
    checkmate::assert_character(
        tag,
        any.missing = FALSE,
        min.len = 1L,
        unique = TRUE,
        null.ok = TRUE
    )
    checkmate::assert_flag(children)
    checkmate::assert_flag(enqueue)
    strategy <- data_node_ranking__strategy(strategy)
    if (isTRUE(enqueue) && is.null(downloader)) {
        downloader <- self$downloader()
    }
    rows <- store_catalog__select_query_rows(
        private,
        query_id = store_catalog__resolve_query_selection(
            private,
            query_id = query_id,
            tag = tag,
            children = children
        ),
        tracked = if (is.null(query_id)) tracked else NULL
    )
    if (!nrow(rows)) {
        return(data.table::data.table())
    }

    updated <- vector("list", nrow(rows))
    for (i in seq_len(nrow(rows))) {
        # Network collection can be slow; keep it outside the store lock.
        query <- store_catalog__load_query(private, rows[i])
        files <- query$collect(
            type = "File",
            fields = fields,
            all = all,
            limit = limit,
            ...
        )

        # Only the manifest mutation needs the store lock.
        updated[[i]] <- private$with_store_lock({
            private$update_query_files(
                rows$query_id[[i]],
                files,
                fields = fields,
                all = all,
                limit = limit
            )
        })
        if (isTRUE(enqueue)) {
            # Build and enqueue downloader work without holding the store lock.
            sid <- store_download__enqueue_query(
                self,
                private,
                query_id = rows$query_id[[i]],
                files = files,
                current = updated[[i]][
                    updated[[i]][["status"]] %in% "current",
                    ,
                    drop = FALSE
                ],
                downloader = downloader,
                replica = replica,
                session_label = session_label,
                service = service,
                check = check,
                check_concurrency = check_concurrency,
                check_cache_seconds = check_cache_seconds,
                strategy = strategy,
                error_if_empty = FALSE
            )
            if (nrow(updated[[i]])) {
                updated[[i]]$download_session_id <- sid
                # Persist the session link with a short manifest write.
                private$with_store_lock({
                    store_catalog__set_query_update_session(
                        private,
                        updated[[i]]$update_id[[1L]],
                        sid
                    )
                })
            }
        }
    }
    data.table::rbindlist(updated, fill = TRUE)
}
# }}}

# store_catalog__query_status {{{
store_catalog__query_status <- function(
    self,
    private,
    query_id = NULL,
    downloader = NULL
) {
    private$check_open()
    checkmate::assert_character(
        query_id,
        any.missing = FALSE,
        min.len = 1L,
        unique = TRUE,
        null.ok = TRUE
    )
    if (is.null(downloader)) {
        downloader <- self$downloader()
    }

    queries <- store_catalog__select_query_rows(private, query_id = query_id)
    if (!is.null(query_id)) {
        missing <- setdiff(query_id, queries$query_id)
        if (length(missing)) {
            cli::cli_abort(
                "Stored ESGF query ID(s) not found: {.val {missing}}."
            )
        }
    }
    if (!nrow(queries)) {
        return(data.table::data.table())
    }

    links <- store_catalog__read_in(
        private$conn,
        "esg_query_file",
        "query_id",
        queries$query_id
    )
    files <- store_catalog__read_in(
        private$conn,
        "esg_file",
        "file_key",
        links$file_key
    )
    # A failed manifest read is not evidence that there are no tasks.
    tasks <- data.table::as.data.table(downloader$tasks())
    store_catalog__summarise_query_status(private, queries, links, files, tasks)
}
# }}}

# store_catalog__query_updates {{{
store_catalog__query_updates <- function(
    self,
    private,
    query_id = NULL,
    latest = FALSE
) {
    private$check_open()
    checkmate::assert_character(
        query_id,
        any.missing = FALSE,
        min.len = 1L,
        unique = TRUE,
        null.ok = TRUE
    )
    checkmate::assert_flag(latest)
    updates <- if (is.null(query_id)) {
        private$read_table("esg_query_update")
    } else {
        store_catalog__read_in(
            private$conn,
            "esg_query_update",
            "query_id",
            query_id
        )
    }
    if (isTRUE(latest) && nrow(updates)) {
        data.table::setorderv(
            updates,
            c("query_id", "completed_at", "started_at")
        )
        keep <- collapse::whichv(
            rev(collapse::fduplicated(rev(updates$query_id))),
            FALSE
        )
        updates <- data.table::as.data.table(data.table::copy(
            collapse::ss(updates, keep, check = FALSE)
        ))
    }
    updates[]
}
# }}}

# store_catalog__query_changes {{{
store_catalog__query_changes <- function(
    self,
    private,
    update_id = NULL,
    query_id = NULL,
    change_type = NULL
) {
    private$check_open()
    checkmate::assert_character(
        update_id,
        any.missing = FALSE,
        min.len = 1L,
        unique = TRUE,
        null.ok = TRUE
    )
    checkmate::assert_character(
        query_id,
        any.missing = FALSE,
        min.len = 1L,
        unique = TRUE,
        null.ok = TRUE
    )
    checkmate::assert_subset(
        change_type,
        c("new", "current", "stale", "changed"),
        empty.ok = TRUE
    )
    changes <- store_catalog__read_where(
        private$conn,
        "esg_query_update_file",
        list(
            update_id = update_id,
            query_id = query_id,
            change_type = change_type
        )
    )
    changes[]
}
# }}}

# store_catalog__workflow_status {{{
store_catalog__workflow_status <- function(
    self,
    private,
    query_id = NULL,
    downloader = NULL
) {
    private$check_open()
    status <- self$query_status(
        query_id = query_id,
        downloader = downloader
    )
    if (!nrow(status)) {
        return(status)
    }
    updates <- self$query_updates(
        query_id = status$query_id,
        latest = TRUE
    )
    if (nrow(updates)) {
        update_cols <- c(
            "query_id",
            "update_id",
            "status",
            "started_at",
            "completed_at",
            "new_count",
            "stale_count",
            "changed_count",
            "deprecated_count",
            "retracted_count",
            "version_changed_count",
            "download_session_id"
        )
        updates <- updates[,
            intersect(update_cols, names(updates)),
            with = FALSE
        ]
        rename_cols <- intersect(
            c("status", "started_at", "completed_at"),
            names(updates)
        )
        data.table::setnames(
            updates,
            rename_cols,
            paste0("last_update_", rename_cols)
        )
        status <- collapse::join(
            status,
            updates,
            on = "query_id",
            how = "left",
            multiple = FALSE,
            sort = FALSE,
            verbose = 0L
        )
    }
    # query_status() owns these numeric columns, including zero counts
    # when no tasks exist. Only update/session metadata is optional.
    data.table::set(
        status,
        j = "bytes_missing",
        value = pmax(0, status$bytes_total - status$bytes_done)
    )
    data.table::set(
        status,
        j = "download_retryable",
        value = rowSums(status[,
            c("download_error", "download_cancelled"),
            with = FALSE
        ])
    )
    data.table::set(
        status,
        j = "download_incomplete",
        value = status$download_retryable +
            status$download_queued +
            status$download_downloading >
            0 |
            status$local_available < status$file_current
    )
    data.table::set(
        status,
        j = "last_download_session_id",
        value = if ("download_session_id" %in% names(status)) {
            status$download_session_id
        } else {
            rep(NA_character_, nrow(status))
        }
    )

    tags <- self$query_tags(query_id = status$query_id)
    if (nrow(tags)) {
        tag_summary <- tags[,
            list(
                tags = paste(
                    sort(collapse::funique(.SD[["tag"]])),
                    collapse = ","
                )
            ),
            by = "query_id"
        ]
        status <- collapse::join(
            status,
            tag_summary,
            on = "query_id",
            how = "left",
            multiple = FALSE,
            sort = FALSE,
            verbose = 0L
        )
    }

    plans <- store_catalog__read_in(
        private$conn,
        "extraction_plan",
        "query_id",
        status$query_id
    )
    if (nrow(plans)) {
        plan_counts <- collapse::fcountv(
            collapse::ss(
                plans,
                j = c("query_id", "status"),
                check = FALSE
            ),
            name = "N",
            sort = FALSE
        )
        plan_wide <- data.table::as.data.table(collapse::pivot(
            plan_counts,
            ids = "query_id",
            values = "N",
            names = "status",
            how = "wider",
            fill = 0L,
            sort = "names"
        ))
        plan_status_cols <- setdiff(names(plan_wide), "query_id")
        data.table::setnames(
            plan_wide,
            plan_status_cols,
            paste0("extract_", plan_status_cols)
        )
        status <- collapse::join(
            status,
            plan_wide,
            on = "query_id",
            how = "left",
            multiple = FALSE,
            sort = FALSE,
            verbose = 0L
        )
    }
    status[]
}
# }}}

# store_catalog__workflow_report {{{
store_catalog__workflow_report <- function(
    self,
    private,
    query_id = NULL,
    downloader = NULL
) {
    private$check_open()
    checkmate::assert_character(
        query_id,
        any.missing = FALSE,
        min.len = 1L,
        unique = TRUE,
        null.ok = TRUE
    )
    if (is.null(downloader)) {
        downloader <- self$downloader()
    }
    summary <- self$workflow_status(
        query_id = query_id,
        downloader = downloader
    )
    if (!nrow(summary)) {
        empty <- data.table::data.table()
        return(list(
            summary = summary,
            updates = empty,
            changes = empty,
            downloads = empty,
            nodes = empty
        ))
    }

    updates <- self$query_updates(query_id = summary$query_id)
    latest_updates <- self$query_updates(
        query_id = summary$query_id,
        latest = TRUE
    )
    changes <- if (nrow(latest_updates)) {
        out <- self$query_changes(update_id = latest_updates$update_id)
        if (nrow(out)) {
            out <- out[out[["change_type"]] != "current"]
        }
        out[]
    } else {
        data.table::data.table()
    }
    downloads <- store_catalog__workflow_downloads(
        private,
        summary$query_id,
        downloader
    )
    nodes <- tryCatch(
        data.table::as.data.table(downloader$data_nodes()),
        error = function(e) data.table::data.table()
    )

    list(
        summary = summary[],
        updates = updates[],
        changes = changes[],
        downloads = downloads[],
        nodes = nodes[]
    )
}
# }}}

# store_catalog__remove_query {{{
store_catalog__remove_query <- function(
    self,
    private,
    query_id,
    delete = c("none", "orphaned")
) {
    private$check_open()
    checkmate::assert_character(
        query_id,
        any.missing = FALSE,
        min.len = 1L,
        unique = TRUE
    )
    delete <- match.arg(delete)

    rows <- store_catalog__select_query_rows(private, query_id = query_id)
    missing <- setdiff(query_id, rows$query_id)
    if (length(missing)) {
        cli::cli_abort(
            "Stored ESGF query ID(s) not found: {.val {missing}}."
        )
    }

    private$with_store_lock({
        touched <- store_catalog__read_in(
            private$conn,
            "esg_query_file",
            "query_id",
            query_id
        )
        query_artifacts <- store_catalog__read_in(
            private$conn,
            "artifact",
            "query_id",
            query_id,
            extra_where = "kind = 'query'"
        )

        store_catalog__delete_in(
            private$conn,
            "esg_query_file",
            "query_id",
            query_id
        )
        store_catalog__delete_in(
            private$conn,
            "esg_query_tag",
            "query_id",
            query_id
        )
        store_catalog__delete_in(
            private$conn,
            "esg_query_dependency",
            "query_id",
            query_id
        )
        store_catalog__delete_in(
            private$conn,
            "esg_query_dependency",
            "parent_query_id",
            query_id
        )
        store_catalog__delete_in(
            private$conn,
            "esg_query",
            "query_id",
            query_id
        )
        if (nrow(query_artifacts)) {
            paths <- vapply(
                query_artifacts$relative_path,
                store_abs_path,
                character(1L),
                root = private$store_path
            )
            unlink(
                paths[file.exists(paths)],
                recursive = FALSE,
                force = TRUE
            )
            store_catalog__delete_in(
                private$conn,
                "artifact",
                "artifact_id",
                query_artifacts$artifact_id
            )
        }

        touched_keys <- if (nrow(touched)) {
            collapse::funique(touched$file_key, sort = FALSE)
        } else {
            character()
        }
        remaining_links <- store_catalog__read_in(
            private$conn,
            "esg_query_file",
            "file_key",
            touched_keys
        )
        orphan_keys <- setdiff(touched_keys, remaining_links$file_key)
        pruned <- if (identical(delete, "orphaned") && length(orphan_keys)) {
            store_catalog__remove_file_records(
                private,
                orphan_keys,
                delete_local = TRUE,
                force = TRUE
            )
        } else {
            orphans <- store_catalog__orphaned_files(private)
            orphans[orphans[["file_key"]] %in% orphan_keys]
        }

        out <- data.table::as.data.table(rows)
        removed_cnt <- if (nrow(touched)) {
            tabulate(
                collapse::fmatch(
                    touched$query_id,
                    out$query_id,
                    nomatch = 0L
                ),
                nbins = nrow(out)
            )
        } else {
            integer(nrow(out))
        }
        data.table::set(
            out,
            j = "removed_file_links",
            value = as.integer(removed_cnt)
        )
        data.table::set(out, j = "orphaned_file_count", value = nrow(pruned))
        out[]
    })
}
# }}}

# store_catalog__remove_files {{{
store_catalog__remove_files <- function(
    self,
    private,
    file_key,
    delete_local = FALSE,
    force = FALSE
) {
    private$check_open()
    checkmate::assert_character(
        file_key,
        any.missing = FALSE,
        min.len = 1L,
        unique = TRUE
    )
    checkmate::assert_flag(delete_local)
    checkmate::assert_flag(force)
    private$with_store_lock({
        store_catalog__remove_file_records(
            private,
            file_key,
            delete_local = delete_local,
            force = force
        )
    })
}
# }}}

# store_catalog__prune_orphans {{{
store_catalog__prune_orphans <- function(self, private, delete_local = FALSE) {
    private$check_open()
    checkmate::assert_flag(delete_local)
    orphans <- store_catalog__orphaned_files(private)
    if (!isTRUE(delete_local) || !nrow(orphans)) {
        return(orphans[])
    }
    private$with_store_lock({
        store_catalog__remove_file_records(
            private,
            orphans$file_key,
            delete_local = TRUE,
            force = TRUE
        )
    })
}
# }}}

# store_catalog__add_files {{{
store_catalog__add_files <- function(self, private, files, label = NULL) {
    checkmate::assert_string(label, null.ok = TRUE)

    private$with_store_lock({
        result_type <- store__result_type(files)
        dt <- store__file_table(files)
        files_state <- query_result__state(files)
        files_node <- files_state$index_node
        files_param <- files_state$parameter
        query_id <- state__hash(
            result_type,
            files_node,
            jsonlite::toJSON(
                files_param$serialize(null = TRUE),
                auto_unbox = TRUE
            ),
            jsonlite::toJSON(
                dt,
                dataframe = "rows",
                POSIXt = "ISO8601",
                auto_unbox = TRUE,
                null = "null"
            )
        )

        query_file <- file.path(
            private$query_dir,
            sprintf("files-%s.json", query_id)
        )
        files$save(query_file)
        self$register_artifact(
            kind = "query",
            path = query_file,
            role = "input",
            project = "CMIP6",
            query_id = query_id,
            metadata = list(result_type = result_type)
        )

        time_filter <- files$time_filter
        query_run <- data.frame(
            query_id = query_id,
            label = state__chr1(label),
            result_type = result_type,
            query_file = store_rel_path(query_file, private$store_path),
            index_node = files_node,
            time_filter_start = store__time1(state__pluck(
                time_filter,
                "start"
            )),
            time_filter_stop = store__time1(state__pluck(
                time_filter,
                "stop"
            )),
            time_filter_method = state__chr1(state__pluck(
                time_filter,
                "method"
            )),
            created_at = state__now_utc(),
            package_version = as.character(utils::packageVersion("epwshiftr")),
            stringsAsFactors = FALSE
        )
        private$replace_rows("query_run", query_run, "query_id")

        if (nrow(dt)) {
            now <- state__now_utc()
            file_rows <- store_catalog__file_rows(private, dt, now)
            private$replace_rows(
                "esg_file",
                as.data.frame(file_rows),
                "file_key"
            )
            store_catalog__sync_query_file_links(
                private,
                query_id,
                file_rows,
                now
            )
            store_catalog__sync_file_catalog(private, query_id, file_rows)
        }

        query_id
    })
}
# }}}

# store_catalog__query_payload {{{
store_catalog__query_payload <- function(query) {
    state <- query$state(null = TRUE)
    parameter <- query__parameter(query)$serialize(null = TRUE)
    parameter_json <- jsonlite::toJSON(
        parameter,
        auto_unbox = TRUE,
        null = "null",
        digits = 6
    )
    list(
        query_id = state__hash(
            "EsgQuery",
            state$index_node,
            parameter_json
        ),
        index_node = state$index_node,
        parameter_json = as.character(parameter_json)
    )
}
# }}}

# store_catalog__set_query_tracked {{{
store_catalog__set_query_tracked <- function(self, private, query_id, tracked) {
    private$check_open()
    checkmate::assert_string(query_id, min.chars = 1L)
    checkmate::assert_flag(tracked)
    row <- store_catalog__get_query_row(private, query_id)
    private$with_store_lock({
        row$tracked <- isTRUE(tracked)
        row$updated_at <- state__now_utc()
        private$replace_rows(
            "esg_query",
            as.data.frame(row),
            "query_id"
        )
    })
    invisible(NULL)
}
# }}}

# store_catalog__delete_query_links {{{
store_catalog__delete_query_links <- function(
    private,
    table,
    id_col,
    query_id,
    filter_col,
    values = NULL
) {
    private$check_open()
    checkmate::assert_string(query_id, min.chars = 1L)
    checkmate::assert_character(
        values,
        any.missing = FALSE,
        min.len = 1L,
        unique = TRUE,
        null.ok = TRUE
    )
    private$with_store_lock({
        store_catalog__get_query_row(private, query_id)
        filters <- list(query_id = query_id)
        if (!is.null(values)) {
            filters[[filter_col]] <- values
        }
        remove <- store_catalog__read_where(private$conn, table, filters)
        if (nrow(remove)) {
            store_catalog__delete_in(
                private$conn,
                table,
                id_col,
                remove[[id_col]]
            )
        }
    })
    invisible(NULL)
}
# }}}

# store_catalog__select_query_rows {{{
store_catalog__select_query_rows <- function(
    private,
    query_id = NULL,
    tracked = NULL
) {
    filters <- list(
        query_id = query_id,
        tracked = if (!is.null(tracked)) isTRUE(tracked) else NULL
    )
    queries <- store_catalog__read_where(private$conn, "esg_query", filters)
    queries[]
}
# }}}

# store_catalog__resolve_query_selection {{{
store_catalog__resolve_query_selection <- function(
    private,
    query_id = NULL,
    tag = NULL,
    children = FALSE
) {
    ids <- query_id
    if (is.null(ids) && !is.null(tag)) {
        tags <- store_catalog__read_in(
            private$conn,
            "esg_query_tag",
            "tag",
            tag
        )
        ids <- unique(tags$query_id)
    }
    if (isTRUE(children) && !is.null(ids) && length(ids)) {
        ids <- unique(c(
            ids,
            store_catalog__query_related_ids(
                private,
                ids,
                direction = "children",
                recursive = TRUE
            )
        ))
    }
    ids
}
# }}}

# store_catalog__query_related_ids {{{
store_catalog__query_related_ids <- function(
    private,
    query_id,
    direction = c("children", "parents", "both"),
    recursive = TRUE
) {
    direction <- match.arg(direction)
    edges <- private$read_table("esg_query_dependency")
    if (!nrow(edges)) {
        return(unique(query_id))
    }
    seen <- unique(query_id)
    frontier <- seen
    repeat {
        next_ids <- character()
        if (direction %in% c("children", "both")) {
            next_ids <- c(
                next_ids,
                edges[edges[["parent_query_id"]] %in% frontier]$query_id
            )
        }
        if (direction %in% c("parents", "both")) {
            next_ids <- c(
                next_ids,
                edges[edges[["query_id"]] %in% frontier]$parent_query_id
            )
        }
        next_ids <- setdiff(unique(next_ids), seen)
        if (!length(next_ids)) {
            break
        }
        seen <- unique(c(seen, next_ids))
        if (!isTRUE(recursive)) {
            break
        }
        frontier <- next_ids
    }
    seen
}
# }}}

# store_catalog__get_query_row {{{
store_catalog__get_query_row <- function(private, query_id) {
    rows <- store_catalog__select_query_rows(private, query_id = query_id)
    if (!nrow(rows)) {
        cli::cli_abort("Stored ESGF query {.val {query_id}} was not found.")
    }
    rows[1L]
}
# }}}

# store_catalog__summarise_query_status {{{
store_catalog__summarise_query_status <- function(
    private,
    queries,
    links,
    files,
    tasks
) {
    n_queries <- nrow(queries)
    n_statuses <- length(DOWNLOADER_TASK_STATUS)
    status_names <- paste0("download_", DOWNLOADER_TASK_STATUS)
    empty_counts <- stats::setNames(
        as.list(rep.int(0L, n_statuses)),
        status_names
    )

    # Pre-group links by query_id, pre-match file rows, and pre-deduplicate
    # download tasks to the latest row per file_key once outside the query loop.
    has_links <- nrow(links) > 0L
    has_files <- nrow(files) > 0L
    link_idx_list <- NULL
    q_link_pos <- rep.int(NA_integer_, n_queries)
    link_status <- character()
    link_file_key <- character()
    link_file_pos <- integer()
    file_local_path <- NULL
    file_size_num <- NULL
    if (has_links) {
        link_grp <- collapse::GRP(links[["query_id"]], sort = FALSE)
        link_idx_list <- collapse::gsplit(seq_len(nrow(links)), link_grp)
        q_link_pos <- collapse::fmatch(
            queries[["query_id"]],
            link_grp[["groups"]][[1L]],
            nomatch = NA_integer_
        )
        link_status <- as.character(links[["status"]])
        link_file_key <- as.character(links[["file_key"]])
        if (has_files) {
            link_file_pos <- collapse::fmatch(
                link_file_key,
                as.character(files[["file_key"]]),
                nomatch = NA_integer_
            )
            if ("local_path" %in% names(files)) {
                file_local_path <- as.character(files[["local_path"]])
            }
            if ("size" %in% names(files)) {
                file_size_num <- suppressWarnings(as.numeric(files[["size"]]))
            }
        }
    }

    latest_task_keys <- character()
    latest_task_status_idx <- integer()
    latest_task_done_bytes <- numeric()
    has_task_bytes <- FALSE
    if (nrow(tasks) > 0L && "file_key" %in% names(tasks)) {
        tasks_ord <- data.table::copy(tasks)
        order_cols <- intersect(
            c("file_key", "updated_at", "created_at"),
            names(tasks_ord)
        )
        if (length(order_cols)) {
            data.table::setorderv(tasks_ord, order_cols)
        }
        t_keys_all <- as.character(tasks_ord[["file_key"]])
        keep_last <- collapse::whichv(
            rev(collapse::fduplicated(rev(t_keys_all))),
            FALSE
        )
        latest_task_keys <- t_keys_all[keep_last]
        t_status <- as.character(tasks_ord[["status"]][keep_last])
        latest_task_status_idx <- collapse::fmatch(
            t_status,
            DOWNLOADER_TASK_STATUS,
            nomatch = 0L
        )
        has_task_bytes <- "bytes_done" %in% names(tasks_ord)
        if (has_task_bytes) {
            b_done <- suppressWarnings(as.numeric(
                tasks_ord[["bytes_done"]][keep_last]
            ))
            done_mask <- t_status == "done" | t_status == "skipped"
            latest_task_done_bytes <- data.table::fifelse(
                done_mask %in% TRUE & !is.na(b_done),
                b_done,
                0
            )
        }
    }

    file_exists_flag <- if (has_files && !is.null(file_local_path)) {
        ok_p <- rep(FALSE, nrow(files))
        has_p <- !is.na(file_local_path) & nzchar(file_local_path)
        if (any(has_p)) {
            ok_p[has_p] <- file.exists(vapply(
                file_local_path[has_p],
                store_abs_path,
                character(1L),
                root = private$store_path
            ))
        }
        ok_p
    } else {
        logical()
    }

    dl_bad_idx <- collapse::fmatch(
        c("downloading", STATE_DOWNLOAD_RETRYABLE_STATUSES),
        DOWNLOADER_TASK_STATUS
    )
    q_ids <- queries[["query_id"]]
    q_labels <- queries[["label"]]
    q_tracked <- queries[["tracked"]]
    q_last_checked <- queries[["last_checked_at"]]
    q_updated <- queries[["updated_at"]]

    v_label <- vapply(
        seq_len(n_queries),
        function(i) state__chr1(q_labels[[i]]),
        character(1L)
    )
    v_tracked <- vapply(
        seq_len(n_queries),
        function(i) state__flag(q_tracked[[i]]),
        logical(1L)
    )
    v_file_total <- integer(n_queries)
    v_file_current <- integer(n_queries)
    v_file_missing <- integer(n_queries)
    v_file_retracted <- integer(n_queries)
    v_file_deprecated <- integer(n_queries)
    status_mat <- matrix(0L, nrow = n_queries, ncol = n_statuses)
    v_local_available <- integer(n_queries)
    v_bytes_total <- numeric(n_queries)
    v_bytes_done <- numeric(n_queries)
    v_complete <- logical(n_queries)

    for (i in seq_len(n_queries)) {
        l_pos <- q_link_pos[[i]]
        q_idx <- if (!is.na(l_pos)) link_idx_list[[l_pos]] else integer()
        n_q_links <- length(q_idx)

        local_available <- 0L
        bytes_total <- 0
        current_count <- 0L
        missing_count <- 0L
        retracted_count <- 0L
        deprecated_count <- 0L

        if (n_q_links) {
            q_st <- link_status[q_idx]
            cur_sub <- collapse::whichv(q_st, "current")
            current_count <- length(cur_sub)
            missing_count <- length(collapse::whichv(q_st, "missing"))
            retracted_count <- length(collapse::whichv(q_st, "retracted"))
            deprecated_count <- length(collapse::whichv(q_st, "deprecated"))

            if (has_files && current_count) {
                f_pos <- link_file_pos[q_idx[cur_sub]]
                matched_f <- collapse::na_rm(f_pos)
                if (length(matched_f)) {
                    if (length(file_exists_flag)) {
                        local_available <- sum(file_exists_flag[matched_f])
                    }
                    if (!is.null(file_size_num)) {
                        bytes_total <- sum(
                            file_size_num[matched_f],
                            na.rm = TRUE
                        )
                    }
                }
            }
        }

        bytes_done <- 0
        bad_tasks <- 0L
        if (n_q_links && length(latest_task_keys)) {
            q_fkeys <- collapse::funique(link_file_key[q_idx])
            t_pos <- collapse::na_rm(collapse::fmatch(
                q_fkeys,
                latest_task_keys,
                nomatch = NA_integer_
            ))
            if (length(t_pos)) {
                counted <- tabulate(
                    latest_task_status_idx[t_pos],
                    nbins = n_statuses
                )
                status_mat[i, ] <- as.integer(counted)
                bad_tasks <- sum(counted[dl_bad_idx])
                if (has_task_bytes) {
                    bytes_done <- sum(latest_task_done_bytes[t_pos])
                }
            }
        }

        v_file_total[[i]] <- n_q_links
        v_file_current[[i]] <- current_count
        v_file_missing[[i]] <- missing_count
        v_file_retracted[[i]] <- retracted_count
        v_file_deprecated[[i]] <- deprecated_count
        v_local_available[[i]] <- as.integer(local_available)
        v_bytes_total[[i]] <- as.numeric(bytes_total)
        v_bytes_done[[i]] <- as.numeric(bytes_done)
        v_complete[[i]] <- isTRUE(
            current_count > 0L &&
                local_available >= current_count &&
                bad_tasks == 0L
        )
    }

    status_cols <- stats::setNames(
        lapply(seq_len(n_statuses), function(j) status_mat[, j]),
        status_names
    )
    data.table::as.data.table(c(
        list(
            query_id = q_ids,
            label = v_label,
            tracked = v_tracked,
            file_total = v_file_total,
            file_current = v_file_current,
            file_missing = v_file_missing,
            file_retracted = v_file_retracted,
            file_deprecated = v_file_deprecated
        ),
        status_cols,
        list(
            local_available = v_local_available,
            bytes_total = v_bytes_total,
            bytes_done = v_bytes_done,
            complete = v_complete,
            last_checked_at = q_last_checked,
            updated_at = q_updated
        )
    ))
}
# }}}

# store_catalog__workflow_downloads {{{
store_catalog__workflow_downloads <- function(private, query_id, downloader) {
    # A failed manifest read is not evidence that there are no tasks.
    tasks <- data.table::as.data.table(downloader$tasks())
    if (!nrow(tasks)) {
        return(tasks)
    }
    links <- store_catalog__read_in(
        private$conn,
        "esg_query_file",
        "query_id",
        query_id
    )
    if (!nrow(links) || !"file_key" %in% names(tasks)) {
        return(tasks[0])
    }
    tasks <- collapse::ss(
        tasks,
        tasks[["file_key"]] %iin% links$file_key,
        check = FALSE
    )
    if (!nrow(tasks)) {
        return(tasks[])
    }
    link_cols <- data.table::data.table(
        query_id = links$query_id,
        file_key = links$file_key,
        query_file_status = links$status
    )
    tasks <- collapse::join(
        tasks,
        link_cols,
        on = "file_key",
        how = "left",
        multiple = TRUE,
        sort = FALSE,
        verbose = 0L
    )
    order_cols <- intersect(
        c("file_key", "updated_at", "created_at"),
        names(tasks)
    )
    if (length(order_cols)) {
        data.table::setorderv(tasks, order_cols)
    }
    keep <- collapse::whichv(
        rev(collapse::fduplicated(rev(tasks$file_key))),
        FALSE
    )
    data.table::as.data.table(data.table::copy(
        collapse::ss(tasks, keep, check = FALSE)
    ))[]
}
# }}}

# store_catalog__load_query {{{
store_catalog__load_query <- function(private, row) {
    file <- store_abs_path(row$query_file[[1L]], root = private$store_path)
    esg_query()$load(file)
}
# }}}

# Shared snapshot preparation for query update and dry-run update preview.
# store_catalog__prepare_query_update {{{
store_catalog__prepare_query_update <- function(
    private,
    query_id,
    files,
    now,
    preview = FALSE
) {
    store__result_type(files)
    dt <- store__file_table(files)
    existing_links <- store_catalog__read_in(
        private$conn,
        "esg_query_file",
        "query_id",
        query_id
    )
    existing_files <- store_catalog__read_in(
        private$conn,
        "esg_file",
        "file_key",
        existing_links$file_key
    )
    file_rows <- store_catalog__file_rows(private, dt, now)
    update_id <- if (isTRUE(preview)) {
        state__hash(
            "preview",
            query_id,
            now,
            nrow(file_rows),
            stats::runif(1L)
        )
    } else {
        state__hash(query_id, now, nrow(file_rows), stats::runif(1L))
    }
    changes <- store_catalog__query_update_changes(
        update_id,
        query_id,
        existing_links,
        existing_files,
        file_rows,
        now
    )
    list(
        update_id = update_id,
        file_rows = file_rows,
        changes = changes
    )
}
# }}}

# store_catalog__update_query_files {{{
store_catalog__update_query_files <- function(
    self,
    private,
    query_id,
    files,
    fields = "*",
    all = TRUE,
    limit = FALSE
) {
    now <- state__now_utc()
    prepared <- store_catalog__prepare_query_update(
        private,
        query_id,
        files,
        now,
        preview = FALSE
    )
    update_id <- prepared$update_id
    file_rows <- prepared$file_rows
    changes <- prepared$changes

    if (nrow(file_rows)) {
        private$replace_rows(
            "esg_file",
            as.data.frame(file_rows),
            "file_key"
        )
        store_catalog__sync_file_catalog(private, query_id, file_rows)
    }

    store_catalog__sync_query_file_links(private, query_id, file_rows, now)
    query <- store_catalog__get_query_row(private, query_id)
    query$last_checked_at <- now
    query$updated_at <- now
    private$replace_rows("esg_query", as.data.frame(query), "query_id")
    store_catalog__record_query_update(
        private,
        update_id = update_id,
        query_id = query_id,
        changes = changes,
        fields = fields,
        all = all,
        limit = limit,
        started_at = now,
        completed_at = now
    )
    links <- self$query_files(query_id)
    if (nrow(changes) && nrow(links)) {
        change_cols <- c(
            "query_id",
            "file_key",
            "update_id",
            "change_type",
            "previous_status",
            "current_status",
            "previous_version",
            "current_version",
            "previous_checksum",
            "current_checksum",
            "version_changed",
            "checksum_changed",
            "size_changed",
            "url_changed",
            "data_node_changed"
        )
        links <- collapse::join(
            links,
            collapse::ss(
                changes,
                j = intersect(change_cols, names(changes)),
                check = FALSE
            ),
            on = c("query_id", "file_key"),
            how = "left",
            multiple = FALSE,
            sort = FALSE,
            verbose = 0L,
            overid = 2L
        )
    } else {
        links$update_id <- update_id
    }
    links[]
}
# }}}

# store_catalog__preview_query_update {{{
store_catalog__preview_query_update <- function(private, row, files) {
    now <- state__now_utc()
    query_id <- row$query_id[[1L]]
    prepared <- store_catalog__prepare_query_update(
        private,
        query_id,
        files,
        now,
        preview = TRUE
    )
    summary <- store_catalog__query_update_preview_summary(
        row,
        prepared$changes
    )
    list(
        summary = summary,
        changes = prepared$changes,
        files = files,
        file_rows = prepared$file_rows
    )
}
# }}}

# store_catalog__query_update_preview_summary {{{
store_catalog__query_update_preview_summary <- function(row, changes) {
    count_type <- function(type) {
        as.integer(sum(changes$change_type == type, na.rm = TRUE))
    }
    count_flag <- function(column) {
        as.integer(sum(changes[[column]] %in% TRUE, na.rm = TRUE))
    }
    sum_size <- function(rows) {
        sum(suppressWarnings(as.numeric(rows$current_size)), na.rm = TRUE)
    }

    active <- changes[changes[["current_status"]] == "current"]
    data.table::data.table(
        query_id = row$query_id[[1L]],
        label = state__chr1(row$label[[1L]]),
        file_total = as.integer(nrow(changes)),
        current_count = count_type("current"),
        new_count = count_type("new"),
        stale_count = count_type("stale"),
        changed_count = count_type("changed"),
        deprecated_count = count_flag("deprecated"),
        retracted_count = count_flag("retracted"),
        version_changed_count = count_flag("version_changed"),
        bytes_total = as.numeric(sum_size(active)),
        bytes_new = as.numeric(sum_size(active[
            active[["change_type"]] == "new"
        ])),
        bytes_changed = as.numeric(sum_size(active[
            active[["change_type"]] == "changed"
        ]))
    )
}
# }}}

# store_catalog__query_update_changes {{{
store_catalog__query_update_changes <- function(
    update_id,
    query_id,
    existing_links,
    existing_files,
    file_rows,
    now
) {
    current_keys <- if (nrow(file_rows)) {
        collapse::funique(file_rows$file_key, sort = FALSE)
    } else {
        character()
    }
    previous_keys <- if (nrow(existing_links)) {
        collapse::funique(existing_links$file_key, sort = FALSE)
    } else {
        character()
    }
    keys <- collapse::funique(c(previous_keys, current_keys), sort = FALSE)
    n <- length(keys)
    if (!n) {
        return(data.table::data.table())
    }

    match_non_na <- function(target, tbl) {
        out_idx <- rep(NA_integer_, length(target))
        if (is.null(tbl) || !nrow(tbl) || !"file_key" %in% names(tbl)) {
            return(out_idx)
        }
        t_ok <- collapse::whichNA(target, invert = TRUE)
        s_ok <- collapse::whichNA(tbl[["file_key"]], invert = TRUE)
        if (length(t_ok) && length(s_ok)) {
            out_idx[t_ok] <- s_ok[collapse::fmatch(
                target[t_ok],
                tbl[["file_key"]][s_ok]
            )]
        }
        out_idx
    }

    pl_idx <- match_non_na(keys, existing_links)
    pf_idx <- match_non_na(keys, existing_files)
    cf_idx <- match_non_na(keys, file_rows)

    has_previous <- !is.na(pl_idx)
    has_current <- !is.na(cf_idx)
    previous_status <- data.table::fifelse(
        has_previous,
        as.character(existing_links$status[pl_idx]),
        NA_character_
    )
    current_status <- rep("missing", n)
    if (any(has_current)) {
        cur_sub <- collapse::ss(
            file_rows,
            cf_idx[has_current],
            check = FALSE
        )
        current_status[has_current] <- store_catalog__file_link_status(cur_sub)
    }

    extract_col <- function(tbl, idx, col) {
        out <- rep(NA_character_, n)
        if (is.null(tbl) || !nrow(tbl) || !col %in% names(tbl)) {
            return(out)
        }
        ok <- !is.na(idx)
        if (!any(ok)) {
            return(out)
        }
        raw <- tbl[[col]][idx[ok]]
        vals <- if (is.list(raw)) {
            vapply(raw, state__chr1, character(1L))
        } else {
            v <- as.character(raw)
            v[is.na(v)] <- NA_character_
            v
        }
        out[ok] <- vals
        out
    }

    both_present <- !is.na(pf_idx) & !is.na(cf_idx)
    col_changed <- function(prev_v, curr_v) {
        both_present &
            !(is.na(prev_v) & is.na(curr_v)) &
            (is.na(prev_v) | is.na(curr_v) | prev_v != curr_v)
    }

    prev_ver <- extract_col(existing_files, pf_idx, "version")
    curr_ver <- extract_col(file_rows, cf_idx, "version")
    prev_csum <- extract_col(existing_files, pf_idx, "checksum")
    curr_csum <- extract_col(file_rows, cf_idx, "checksum")
    prev_sz <- extract_col(existing_files, pf_idx, "size")
    curr_sz <- extract_col(file_rows, cf_idx, "size")
    prev_url <- extract_col(existing_files, pf_idx, "url_download")
    curr_url <- extract_col(file_rows, cf_idx, "url_download")
    prev_dn <- extract_col(existing_files, pf_idx, "data_node")
    curr_dn <- extract_col(file_rows, cf_idx, "data_node")

    version_changed <- col_changed(prev_ver, curr_ver)
    checksum_changed <- col_changed(prev_csum, curr_csum)
    size_changed <- col_changed(prev_sz, curr_sz)
    url_changed <- col_changed(prev_url, curr_url)
    data_node_changed <- col_changed(prev_dn, curr_dn)
    changed <- version_changed |
        checksum_changed |
        size_changed |
        url_changed |
        data_node_changed

    change_type <- data.table::fcase(
        !has_previous & has_current ,
        "new"                       ,
        has_previous & !has_current ,
        "stale"                     ,
        changed                     ,
        "changed"                   ,
        default = "current"
    )

    update_file_id <- vapply(
        keys,
        function(k) state__hash(update_id, k),
        character(1L),
        USE.NAMES = FALSE
    )

    dep_flag <- rep(FALSE, n)
    ret_flag <- rep(FALSE, n)
    if (any(has_current)) {
        if ("deprecated" %in% names(file_rows)) {
            dep_flag[has_current] <- vapply(
                file_rows$deprecated[cf_idx[has_current]],
                state__flag,
                logical(1L)
            )
        }
        if ("retracted" %in% names(file_rows)) {
            ret_flag[has_current] <- vapply(
                file_rows$retracted[cf_idx[has_current]],
                state__flag,
                logical(1L)
            )
        }
    }

    data.table::data.table(
        update_file_id = update_file_id,
        update_id = rep(update_id, n),
        query_id = rep(query_id, n),
        file_key = keys,
        change_type = change_type,
        previous_status = previous_status,
        current_status = current_status,
        previous_version = prev_ver,
        current_version = curr_ver,
        previous_checksum = prev_csum,
        current_checksum = curr_csum,
        previous_size = suppressWarnings(as.numeric(prev_sz)),
        current_size = suppressWarnings(as.numeric(curr_sz)),
        version_changed = version_changed,
        checksum_changed = checksum_changed,
        size_changed = size_changed,
        url_changed = url_changed,
        data_node_changed = data_node_changed,
        deprecated = dep_flag,
        retracted = ret_flag,
        created_at = rep(now, n)
    )
}
# }}}

# store_catalog__record_query_update {{{
store_catalog__record_query_update <- function(
    private,
    update_id,
    query_id,
    changes,
    fields,
    all,
    limit,
    started_at,
    completed_at
) {
    if (nrow(changes)) {
        private$append_rows("esg_query_update_file", as.data.frame(changes))
    }
    summary <- data.frame(
        update_id = update_id,
        query_id = query_id,
        status = "done",
        started_at = started_at,
        completed_at = completed_at,
        fields = paste(as.character(fields), collapse = ","),
        all_files = isTRUE(all),
        limit_files = isTRUE(limit),
        file_total = as.integer(nrow(changes)),
        current_count = as.integer(sum(
            changes$change_type == "current",
            na.rm = TRUE
        )),
        new_count = as.integer(sum(
            changes$change_type == "new",
            na.rm = TRUE
        )),
        stale_count = as.integer(sum(
            changes$change_type == "stale",
            na.rm = TRUE
        )),
        changed_count = as.integer(sum(
            changes$change_type == "changed",
            na.rm = TRUE
        )),
        deprecated_count = as.integer(sum(
            changes$deprecated %in% TRUE,
            na.rm = TRUE
        )),
        retracted_count = as.integer(sum(
            changes$retracted %in% TRUE,
            na.rm = TRUE
        )),
        version_changed_count = as.integer(sum(
            changes$version_changed %in% TRUE,
            na.rm = TRUE
        )),
        download_session_id = NA_character_,
        last_error = NA_character_,
        stringsAsFactors = FALSE
    )
    private$replace_rows("esg_query_update", summary, "update_id")
    invisible(summary)
}
# }}}

# store_catalog__set_query_update_session {{{
store_catalog__set_query_update_session <- function(
    private,
    update_id,
    session_id
) {
    if (
        is.na(update_id) ||
            !nzchar(update_id) ||
            is.na(session_id) ||
            !nzchar(session_id)
    ) {
        return(invisible(NULL))
    }
    row <- store_catalog__read_in(
        private$conn,
        "esg_query_update",
        "update_id",
        update_id
    )
    if (!nrow(row)) {
        return(invisible(NULL))
    }
    row$download_session_id <- session_id
    private$replace_rows("esg_query_update", as.data.frame(row), "update_id")
    invisible(row)
}
# }}}

# store_catalog__file_rows {{{
store_catalog__file_rows <- function(private, dt, now) {
    if (!nrow(dt)) {
        return(data.table::data.table())
    }
    dt <- data.table::as.data.table(dt)
    data.table::set(dt, j = "file_key", value = store__file_keys(dt))
    data.table::set(
        dt,
        j = "logical_file_id",
        value = store__logical_file_id(dt)
    )

    # A previously downloaded candidate outranks a fresh remote
    # replica of the same logical file. Remaining ties prefer current,
    # authoritative, newest records with both service URLs available.
    existing <- store_catalog__read_in(
        private$conn,
        "esg_file",
        "file_key",
        dt$file_key
    )
    existing_created <- stats::setNames(existing$created_at, existing$file_key)
    existing_local_path <- stats::setNames(
        existing$local_path,
        existing$file_key
    )
    existing_artifact <- stats::setNames(
        existing$local_artifact_id,
        existing$file_key
    )
    local_path <- store__match_chr(existing_local_path, dt$file_key)
    data.table::set(dt, j = "row_order", value = seq_len(nrow(dt)))
    data.table::set(
        dt,
        j = "local_order",
        value = data.table::fifelse(
            !is.na(local_path) & nzchar(local_path),
            0L,
            1L
        )
    )
    data.table::set(
        dt,
        j = "latest_order",
        value = data.table::fifelse(store__lgl(dt$latest) %in% FALSE, 1L, 0L)
    )
    data.table::set(
        dt,
        j = "replica_order",
        value = data.table::fifelse(store__lgl(dt$replica) %in% TRUE, 1L, 0L)
    )
    data.table::set(
        dt,
        j = "retracted_order",
        value = data.table::fifelse(store__lgl(dt$retracted) %in% TRUE, 1L, 0L)
    )
    data.table::set(
        dt,
        j = "deprecated_order",
        value = data.table::fifelse(
            store__lgl(dt$deprecated) %in% TRUE,
            1L,
            0L
        )
    )
    data.table::set(
        dt,
        j = "version_order",
        value = store__version_rank(dt$version)
    )
    data.table::set(
        dt,
        j = "service_order",
        value = as.integer(is.na(dt$url_opendap) | !nzchar(dt$url_opendap)) +
            as.integer(is.na(dt$url_download) | !nzchar(dt$url_download))
    )
    data.table::setorderv(
        dt,
        c(
            "logical_file_id",
            "retracted_order",
            "deprecated_order",
            "latest_order",
            "local_order",
            "replica_order",
            "version_order",
            "service_order",
            "data_node",
            "file_key",
            "row_order"
        ),
        c(1L, 1L, 1L, 1L, 1L, 1L, -1L, 1L, 1L, 1L, 1L),
        na.last = TRUE
    )
    dt <- collapse::ss(
        dt,
        collapse::whichv(collapse::fduplicated(dt$logical_file_id), FALSE),
        check = FALSE
    )

    data.table::data.table(
        file_key = dt$file_key,
        esgf_id = dt$id,
        dataset_id = dt$dataset_id,
        master_id = dt$master_id,
        instance_id = dt$instance_id,
        tracking_id = dt$tracking_id,
        version = dt$version,
        title = dt$title,
        filename = dt$filename,
        checksum = dt$checksum,
        checksum_type = dt$checksum_type,
        size = suppressWarnings(as.numeric(dt$size)),
        latest = store__lgl(dt$latest),
        replica = store__lgl(dt$replica),
        retracted = store__lgl(dt$retracted),
        deprecated = store__lgl(dt$deprecated),
        data_node = dt$data_node,
        activity_id = dt$activity_id,
        institution_id = dt$institution_id,
        source_id = dt$source_id,
        experiment_id = dt$experiment_id,
        variant_label = dt$variant_label,
        frequency = dt$frequency,
        table_id = dt$table_id,
        variable_id = dt$variable_id,
        grid_label = dt$grid_label,
        datetime_start = store__time(dt$datetime_start),
        datetime_end = store__time(dt$datetime_end),
        url_opendap = dt$url_opendap,
        url_download = dt$url_download,
        local_path = store__match_chr(existing_local_path, dt$file_key),
        local_artifact_id = store__match_chr(existing_artifact, dt$file_key),
        created_at = store__match_time(existing_created, dt$file_key, now),
        updated_at = now
    )
}
# }}}

# store_catalog__sync_query_file_links {{{
store_catalog__sync_query_file_links <- function(
    private,
    query_id,
    file_rows,
    now
) {
    qid <- query_id
    current_keys <- if (nrow(file_rows)) {
        unique(file_rows$file_key)
    } else {
        character()
    }
    existing <- store_catalog__read_in(
        private$conn,
        "esg_query_file",
        "query_id",
        qid
    )

    if (nrow(existing)) {
        missing <- existing[!existing[["file_key"]] %in% current_keys]
        if (nrow(missing)) {
            missing$status <- "missing"
            missing$last_seen_at <- now
            private$replace_rows(
                "esg_query_file",
                as.data.frame(missing),
                "link_id"
            )
        }
    }

    if (!length(current_keys)) {
        return(invisible(NULL))
    }

    existing_first_seen <- stats::setNames(
        existing$first_seen_at,
        existing$file_key
    )
    rows <- data.table::data.table(
        link_id = vapply(
            current_keys,
            function(file_key) state__hash(qid, file_key),
            character(1L)
        ),
        query_id = qid,
        file_key = current_keys,
        status = store_catalog__file_link_status(file_rows[match(
            current_keys,
            file_rows$file_key
        )]),
        first_seen_at = store__match_time(
            existing_first_seen,
            current_keys,
            now
        ),
        last_seen_at = now
    )
    private$replace_rows("esg_query_file", as.data.frame(rows), "link_id")
    invisible(NULL)
}
# }}}

# store_catalog__file_link_status {{{
store_catalog__file_link_status <- function(file_rows) {
    data.table::fcase(
        store__lgl(file_rows$retracted) %in% TRUE  ,
        "retracted"                                ,
        store__lgl(file_rows$deprecated) %in% TRUE ,
        "deprecated"                               ,
        default = "current"
    )
}
# }}}

# store_catalog__sync_file_catalog {{{
store_catalog__sync_file_catalog <- function(private, query_id, file_rows) {
    if (!nrow(file_rows)) {
        return(invisible(NULL))
    }
    active <- file_rows[store_catalog__file_link_status(file_rows) == "current"]
    if (!nrow(active)) {
        return(invisible(NULL))
    }
    now <- state__now_utc()
    catalog <- data.frame(
        file_key = active$file_key,
        query_id = query_id,
        esgf_id = active$esgf_id,
        dataset_id = active$dataset_id,
        master_id = active$master_id,
        instance_id = active$instance_id,
        version = active$version,
        title = active$title,
        filename = active$filename,
        tracking_id = active$tracking_id,
        checksum = active$checksum,
        checksum_type = active$checksum_type,
        size = suppressWarnings(as.numeric(active$size)),
        latest = active$latest,
        replica = active$replica,
        retracted = active$retracted,
        deprecated = active$deprecated,
        data_node = active$data_node,
        activity_id = active$activity_id,
        institution_id = active$institution_id,
        source_id = active$source_id,
        experiment_id = active$experiment_id,
        variant_label = active$variant_label,
        frequency = active$frequency,
        table_id = active$table_id,
        variable_id = active$variable_id,
        grid_label = active$grid_label,
        datetime_start = active$datetime_start,
        datetime_end = active$datetime_end,
        actual_time_start = store__time(rep(NA_character_, nrow(active))),
        actual_time_end = store__time(rep(NA_character_, nrow(active))),
        url_opendap = active$url_opendap,
        url_download = active$url_download,
        local_path = active$local_path,
        local_artifact_id = active$local_artifact_id,
        created_at = rep(now, nrow(active)),
        stringsAsFactors = FALSE
    )
    private$replace_rows("file_catalog", catalog, "file_key")
    invisible(NULL)
}
# }}}

# store_catalog__orphaned_files {{{
store_catalog__orphaned_files <- function(private) {
    empty <- data.table::data.table(
        file_key = character(),
        local_path = character(),
        local_artifact_id = character(),
        local_file = character(),
        local_exists = logical()
    )
    files <- private$read_table("esg_file")
    if (!nrow(files)) {
        return(empty)
    }
    links <- private$read_table("esg_query_file")
    linked <- collapse::funique(links$file_key)
    orphan_idx <- files[["file_key"]] %!iin% linked
    if (!length(orphan_idx)) {
        return(empty)
    }
    orphans <- collapse::ss(files, orphan_idx, check = FALSE)

    catalog <- store_catalog__read_in(
        private$conn,
        "file_catalog",
        "file_key",
        orphans$file_key
    )
    artifacts <- store_catalog__read_in(
        private$conn,
        "artifact",
        "file_key",
        orphans$file_key,
        extra_where = "kind = 'netcdf'"
    )
    artifacts <- collapse::ss(
        artifacts,
        collapse::whichv(collapse::fduplicated(artifacts$file_key), FALSE),
        check = FALSE
    )

    catalog_cols <- data.table::data.table(
        file_key = catalog$file_key,
        catalog_local_path = catalog$local_path,
        catalog_artifact_id = catalog$local_artifact_id
    )
    artifact_cols <- data.table::data.table(
        file_key = artifacts$file_key,
        artifact_id = artifacts$artifact_id,
        artifact_path = artifacts$relative_path
    )
    out <- collapse::join(
        orphans,
        catalog_cols,
        on = "file_key",
        how = "left",
        multiple = FALSE,
        sort = FALSE,
        verbose = 0L
    )
    out <- collapse::join(
        out,
        artifact_cols,
        on = "file_key",
        how = "left",
        multiple = FALSE,
        sort = FALSE,
        verbose = 0L
    )
    orphan_local_path <- out$local_path
    miss_path <- is.na(orphan_local_path) | !nzchar(orphan_local_path)
    orphan_local_path[miss_path] <- out$catalog_local_path[miss_path]
    miss_path <- is.na(orphan_local_path) | !nzchar(orphan_local_path)
    orphan_local_path[miss_path] <- out$artifact_path[miss_path]

    orphan_artifact_id <- out$local_artifact_id
    miss_art <- is.na(orphan_artifact_id) | !nzchar(orphan_artifact_id)
    orphan_artifact_id[miss_art] <- out$catalog_artifact_id[miss_art]
    miss_art <- is.na(orphan_artifact_id) | !nzchar(orphan_artifact_id)
    orphan_artifact_id[miss_art] <- out$artifact_id[miss_art]

    local_file <- vapply(
        orphan_local_path,
        function(path) {
            if (is.na(path) || !nzchar(path)) {
                return(NA_character_)
            }
            store_abs_path(path, root = private$store_path)
        },
        character(1L)
    )
    data.table::data.table(
        file_key = out$file_key,
        local_path = orphan_local_path,
        local_artifact_id = orphan_artifact_id,
        local_file = local_file,
        local_exists = !is.na(local_file) & file.exists(local_file)
    )
}
# }}}

# store_catalog__remove_file_records {{{
store_catalog__remove_file_records <- function(
    private,
    file_key,
    delete_local = FALSE,
    force = FALSE
) {
    keys <- collapse::funique(file_key, sort = FALSE)
    rows <- store_catalog__read_in(private$conn, "esg_file", "file_key", keys)
    missing <- setdiff(keys, rows$file_key)
    if (length(missing)) {
        cli::cli_abort("ESGF file key(s) not found: {.val {missing}}.")
    }

    linked <- store_catalog__read_in(
        private$conn,
        "esg_query_file",
        "file_key",
        keys
    )
    if (nrow(linked) && !isTRUE(force)) {
        cli::cli_abort(
            "Cannot remove file(s) still linked to stored queries. Use {.code force = TRUE} to remove links first."
        )
    }

    catalog <- store_catalog__read_in(
        private$conn,
        "file_catalog",
        "file_key",
        keys
    )
    artifacts <- store_catalog__read_in(
        private$conn,
        "artifact",
        "file_key",
        keys,
        extra_where = "kind = 'netcdf'"
    )

    local_path <- stats::setNames(rows$local_path, rows$file_key)
    if (nrow(catalog)) {
        missing_path <- is.na(local_path[catalog$file_key]) |
            !nzchar(local_path[catalog$file_key])
        local_path[catalog$file_key[missing_path]] <- catalog$local_path[
            missing_path
        ]
    }
    if (nrow(artifacts)) {
        missing_path <- is.na(local_path[artifacts$file_key]) |
            !nzchar(local_path[artifacts$file_key])
        local_path[artifacts$file_key[missing_path]] <- artifacts$relative_path[
            missing_path
        ]
    }

    local_file <- vapply(
        local_path[keys],
        function(path) {
            if (is.na(path) || !nzchar(path)) {
                return(NA_character_)
            }
            store_abs_path(path, root = private$store_path)
        },
        character(1L)
    )
    deleted_local <- rep(FALSE, length(keys))
    if (isTRUE(delete_local)) {
        exists <- !is.na(local_file) & file.exists(local_file)
        deleted_local[exists] <- unlink(
            local_file[exists],
            recursive = FALSE,
            force = TRUE
        ) ==
            0L
    }

    if (nrow(linked) && isTRUE(force)) {
        store_catalog__delete_in(
            private$conn,
            "esg_query_file",
            "file_key",
            keys
        )
    }
    if (nrow(artifacts)) {
        store_catalog__delete_in(
            private$conn,
            "artifact",
            "artifact_id",
            artifacts$artifact_id
        )
    }
    store_catalog__delete_in(private$conn, "file_catalog", "file_key", keys)
    store_catalog__delete_in(private$conn, "esg_file", "file_key", keys)

    removed_cnt <- if (nrow(linked)) {
        tabulate(
            collapse::fmatch(linked$file_key, keys, nomatch = 0L),
            nbins = length(keys)
        )
    } else {
        integer(length(keys))
    }
    data.table::data.table(
        file_key = keys,
        local_file = unname(local_file),
        deleted_local = deleted_local,
        removed_links = as.integer(removed_cnt)
    )
}
# }}}

# Resolve an open EsgStore or raw DuckDB connection to a valid connection handle.
# store_catalog__resolve_conn {{{
store_catalog__resolve_conn <- function(store_or_conn) {
    if (inherits(store_or_conn, "EsgStore")) {
        return(store__conn(store_or_conn))
    }
    if (!ddb_is_valid(store_or_conn)) {
        cli::cli_abort(
            "`conn` must be an open {.cls EsgStore} or valid DuckDB connection."
        )
    }
    store_or_conn
}
# }}}

# Execute an expression inside a DuckDB transaction when active is TRUE.
# store_catalog__with_tx {{{
store_catalog__with_tx <- function(conn, code, active = TRUE) {
    if (!active) {
        return(force(code))
    }
    conn <- store_catalog__resolve_conn(conn)
    ddb_exec(conn, "BEGIN TRANSACTION")
    committed <- FALSE
    on.exit(if (!committed) ddb_exec(conn, "ROLLBACK"), add = TRUE)
    value <- force(code)
    ddb_exec(conn, "COMMIT")
    committed <- TRUE
    value
}
# }}}

# Delete rows matching a vector of key values from a catalog table.
# Accepts either an open EsgStore or a valid DuckDB connection.
# store_catalog__delete_in {{{
store_catalog__delete_in <- function(conn, table, column, values) {
    checkmate::assert_string(table, min.chars = 1L)
    checkmate::assert_string(column, min.chars = 1L)
    conn <- store_catalog__resolve_conn(conn)
    if (is.factor(values)) {
        values <- as.character(values)
    }
    values <- collapse::funique(collapse::na_rm(values), sort = FALSE)
    n <- length(values)
    if (!n) {
        return(invisible(NULL))
    }
    q_table <- ddb_ident(conn, table)
    q_col <- ddb_ident(conn, column)
    # Chunk large key vectors to match append_new_rows (2,000 keys) and avoid
    # unbounded SQL IN (...) statements while keeping <=2,000 single-batch.
    chunk_size <- 2000L
    for (start in seq.int(1L, n, by = chunk_size)) {
        end <- min(start + chunk_size - 1L, n)
        ddb_exec(
            conn,
            sprintf(
                "DELETE FROM %s WHERE %s IN (%s)",
                q_table,
                q_col,
                paste(ddb_literal(conn, values[start:end]), collapse = ",")
            )
        )
    }
    invisible(NULL)
}
# }}}

# Identify native DuckDB errors across both direct duckdb_error conditions and
# duckdb >= 1.5.5 rethrow_error_from_rapi() rlang_error wrappers that strip the
# duckdb_error S3 class. Ordinary R validation errors return FALSE.
# store_catalog__is_duckdb_error {{{
store_catalog__is_duckdb_error <- function(error) {
    if (rlang::cnd_inherits(error, "duckdb_error")) {
        return(TRUE)
    }
    if (!inherits(error, "rlang_error")) {
        return(FALSE)
    }
    trace <- error$trace
    if (!is.null(trace) && length(trace$namespace) && length(trace$call)) {
        ddb_calls <- trace$call[trace$namespace %in% "duckdb"]
        if (
            length(ddb_calls) &&
                any(vapply(
                    ddb_calls,
                    function(call) {
                        grepl(
                            "rethrow_error_from_rapi|rapi_",
                            paste(deparse(call), collapse = " ")
                        )
                    },
                    logical(1L)
                ))
        ) {
            return(TRUE)
        }
    }
    grepl(
        "Context: rapi_|Error type: (CATALOG|BINDER|CONSTRAINT|CONVERSION|INVALID|PARSER|TRANSACTION|IO|INTERNAL|FATAL|OUT_OF_MEMORY|NOT_IMPLEMENTED|SERIALIZATION|SYNTAX)",
        conditionMessage(error)
    )
}
# }}}

# Atomically delete and append replacement rows across one or more tables.
# store_catalog__replace_rows_tx {{{
store_catalog__replace_rows_tx <- function(
    conn,
    replacements,
    store = NULL,
    silent_rollback = FALSE
) {
    if (inherits(conn, "EsgStore") && is.null(store)) {
        store <- conn
    }
    conn <- store_catalog__resolve_conn(conn)
    ddb_exec(conn, "BEGIN TRANSACTION")
    committed <- native_request_error <- FALSE
    on.exit(
        if (!committed) {
            if (silent_rollback) {
                try(ddb_exec(conn, "ROLLBACK"), silent = TRUE)
            } else {
                ddb_exec(conn, "ROLLBACK")
            }
            if (native_request_error && !is.null(store)) {
                # DuckDB executes a result before dbSendQuery() returns it.
                # On SQL failure DBI cannot clear that unreturned native result.
                # After disconnect it can retain a Windows lock, or checkpoint an
                # old dirty instance over later connections' writes on Unix.
                # Close only this acquisition's Store, then finalize unreachable
                # results before a caller reopens it. Successful runs never GC.
                store$close()
                gc(FALSE)
            }
        },
        add = TRUE,
        after = FALSE
    )
    run <- function() {
        for (spec in replacements) {
            store_catalog__delete_in(
                conn,
                spec$table,
                spec$column,
                spec$keys
            )
            if (nrow(spec$rows)) {
                # Inside a transaction, duckdb::dbAppendTable()'s on.exit
                # duckdb_unregister() throws a secondary TransactionContext Error
                # after a Constraint/Conversion failure and masks the primary
                # error; capture and re-signal the original failure instead.
                primary_err <- NULL
                tryCatch(
                    withCallingHandlers(
                        ddb_append_table(
                            conn,
                            spec$table,
                            as.data.frame(spec$rows)
                        ),
                        error = function(error) {
                            if (is.null(primary_err)) {
                                primary_err <<- error
                            }
                        }
                    ),
                    error = function(error) {
                        if (
                            !is.null(primary_err) &&
                                !identical(error, primary_err) &&
                                grepl(
                                    "TransactionContext Error: Current transaction is aborted",
                                    conditionMessage(error),
                                    fixed = TRUE
                                )
                        ) {
                            rlang::cnd_signal(primary_err)
                        }
                        rlang::cnd_signal(error)
                    }
                )
            }
        }
        ddb_exec(conn, "COMMIT")
        committed <<- TRUE
    }
    if (is.null(store)) {
        run()
    } else {
        withCallingHandlers(
            run(),
            error = function(error) {
                if (store_catalog__is_duckdb_error(error)) {
                    native_request_error <<- TRUE
                }
            }
        )
    }
    invisible(NULL)
}
# }}}

# Atomically export a data frame to Parquet via DuckDB zero-copy registration.
# Reuses an existing DuckDB connection when provided or opens an isolated
# :memory: instance otherwise.
# store_catalog__write_parquet {{{
store_catalog__write_parquet <- function(
    dt,
    path,
    conn = NULL,
    overwrite = FALSE,
    compression = "ZSTD"
) {
    checkmate::assert_data_frame(dt, min.cols = 1L)
    checkmate::assert_string(path, min.chars = 1L)
    checkmate::assert_flag(overwrite)
    checkmate::assert_string(compression, min.chars = 1L)
    compression <- toupper(compression)
    checkmate::assert_choice(
        compression,
        c("ZSTD", "SNAPPY", "GZIP", "UNCOMPRESSED")
    )

    path <- store_normalize_path(path)
    if (file.exists(path) && !isTRUE(overwrite)) {
        cli::cli_abort("Parquet file already exists: {.path {path}}.")
    }

    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    path <- store_normalize_path(path)

    if (is.null(conn)) {
        conn <- ddb_connect(":memory:")
        on.exit(ddb_disconnect(conn), add = TRUE, after = TRUE)
    } else if (!ddb_is_valid(conn)) {
        cli::cli_abort("`conn` must be a valid DuckDB connection.")
    }

    tmp_file <- tempfile(tmpdir = dirname(path), fileext = ".parquet")
    tmp_table <- sprintf(
        "tmp_parquet_%s",
        substr(
            fast_hash(list(path, Sys.time(), stats::runif(1L))),
            1L,
            16L
        )
    )

    # Scan the existing R columns directly instead of copying all rows into a
    # temporary DuckDB table before writing Parquet.
    duckdb::duckdb_register(conn, tmp_table, dt, overwrite = TRUE)
    on.exit(
        {
            try(duckdb::duckdb_unregister(conn, tmp_table), silent = TRUE)
            if (file.exists(tmp_file)) {
                unlink(tmp_file)
            }
        },
        add = TRUE,
        after = FALSE
    )

    ddb_exec(
        conn,
        sprintf(
            "COPY %s TO %s (FORMAT PARQUET, COMPRESSION %s)",
            ddb_ident(conn, tmp_table),
            ddb_literal(conn, store_normalize_path(tmp_file)),
            compression
        )
    )

    # Publish atomically via same-directory rename so an existing valid target is
    # never unlinked before the replacement is in place; fall back to overwrite
    # copy only if rename fails (for example on Windows overwrite semantics).
    ok <- suppressWarnings(file.rename(tmp_file, path))
    if (!isTRUE(ok) && isTRUE(overwrite)) {
        ok <- suppressWarnings(file.copy(tmp_file, path, overwrite = TRUE))
    }
    if (!isTRUE(ok)) {
        cli::cli_abort("Failed to write Parquet file {.path {path}}.")
    }

    invisible(path)
}
# }}}

# Read one or more Parquet files in bounded DuckDB multi-file batches with
# optional column projection, WHERE/GROUP BY pushdown, early row-limit stop,
# and collision-free source-file tagging via DuckDB's named `filename` option.
# Accepts either an open EsgStore or a valid DuckDB connection.
# store_parquet__read_chunks {{{
store_parquet__read_chunks <- function(
    conn,
    paths,
    columns = NULL,
    where = NULL,
    limit = NULL,
    chunk_size = 1000L,
    include_source_file = FALSE,
    source_file_col = "__source_file",
    union_by_name = TRUE,
    select_sql = NULL,
    group_by = NULL
) {
    conn <- store_catalog__resolve_conn(conn)
    checkmate::assert_character(paths, any.missing = FALSE, min.chars = 1L)
    checkmate::assert_character(
        columns,
        any.missing = FALSE,
        min.chars = 1L,
        min.len = 1L,
        null.ok = TRUE
    )
    checkmate::assert_count(chunk_size, positive = TRUE)
    chunk_size <- as.integer(chunk_size)
    checkmate::assert_flag(include_source_file)
    checkmate::assert_string(source_file_col, min.chars = 1L)
    checkmate::assert_flag(union_by_name)
    checkmate::assert_string(group_by, min.chars = 1L, null.ok = TRUE)

    if (!is.null(select_sql) && !is.null(columns)) {
        cli::cli_abort("Specify either `columns` or `select_sql`, not both.")
    }
    if (!is.null(select_sql) && !is.function(select_sql)) {
        checkmate::assert_string(select_sql, min.chars = 1L)
    }
    if (!is.null(where) && !is.function(where)) {
        checkmate::assert_string(where, min.chars = 1L)
    }

    remaining <- Inf
    if (!is.null(limit)) {
        if (
            !is.numeric(limit) ||
                length(limit) != 1L ||
                is.na(limit) ||
                limit < 0
        ) {
            cli::cli_abort(
                "`limit` must be `NULL`, `Inf`, or a non-negative integer."
            )
        }
        if (is.finite(limit)) {
            if (limit != trunc(limit)) {
                cli::cli_abort(
                    "`limit` must be `NULL`, `Inf`, or a non-negative integer."
                )
            }
            remaining <- trunc(limit)
        }
    }

    unique_paths <- collapse::funique(as.character(paths), sort = FALSE)
    n_paths <- length(unique_paths)
    if (!n_paths) {
        return(data.table::data.table())
    }

    static_select <- if (!is.null(select_sql)) {
        if (is.function(select_sql)) NULL else select_sql
    } else if (is.null(columns)) {
        "*"
    } else {
        proj_cols <- if (
            isTRUE(include_source_file) && !(source_file_col %in% columns)
        ) {
            c(source_file_col, columns)
        } else {
            columns
        }
        paste(
            vapply(
                proj_cols,
                function(col) ddb_ident(conn, col),
                character(1L)
            ),
            collapse = ", "
        )
    }

    read_opts <- character()
    if (isTRUE(union_by_name)) {
        read_opts <- c(read_opts, "union_by_name = true")
    }
    if (isTRUE(include_source_file)) {
        read_opts <- c(
            read_opts,
            sprintf("filename = %s", ddb_literal(conn, source_file_col))
        )
    }
    opt_suffix <- if (length(read_opts)) {
        paste0(", ", paste(read_opts, collapse = ", "))
    } else {
        ""
    }
    group_clause <- if (!is.null(group_by)) {
        paste0(" GROUP BY ", group_by)
    } else {
        ""
    }

    starts <- seq.int(1L, n_paths, by = chunk_size)
    n_chunks <- length(starts)
    parts <- vector("list", n_chunks)
    n_used <- 0L

    for (idx in seq_len(n_chunks)) {
        s <- starts[[idx]]
        e <- min(s + chunk_size - 1L, n_paths)
        chunk <- unique_paths[s:e]

        select_clause <- if (is.null(static_select)) {
            select_sql(chunk)
        } else {
            static_select
        }
        where_val <- if (is.function(where)) where(chunk) else where
        where_clause <- if (!is.null(where_val) && nzchar(where_val)) {
            paste0(" WHERE ", where_val)
        } else {
            ""
        }
        limit_clause <- if (is.finite(remaining)) {
            sprintf(" LIMIT %.0f", remaining)
        } else {
            ""
        }

        path_list <- sprintf(
            "[%s]",
            paste(ddb_literal(conn, chunk), collapse = ", ")
        )
        sql <- paste0(
            "SELECT ",
            select_clause,
            " FROM read_parquet(",
            path_list,
            opt_suffix,
            ")",
            where_clause,
            group_clause,
            limit_clause
        )
        part <- data.table::as.data.table(ddb_query(conn, sql))
        if (
            isTRUE(include_source_file) &&
                source_file_col %in% names(part) &&
                nrow(part)
        ) {
            raw_src <- as.character(part[[source_file_col]])
            raw_slash <- gsub("\\\\", "/", raw_src)
            chunk_slash <- gsub("\\\\", "/", chunk)
            pos <- collapse::fmatch(raw_slash, chunk_slash)
            miss <- collapse::whichNA(pos)
            if (length(miss)) {
                raw_norm <- normalizePath(
                    raw_src[miss],
                    winslash = "/",
                    mustWork = FALSE
                )
                chunk_norm <- normalizePath(
                    chunk,
                    winslash = "/",
                    mustWork = FALSE
                )
                pos[miss] <- collapse::fmatch(raw_norm, chunk_norm)
            }
            hit <- collapse::whichNA(pos, invert = TRUE)
            if (length(hit)) {
                raw_src[hit] <- chunk[pos[hit]]
                data.table::set(part, j = source_file_col, value = raw_src)
            }
        }
        n_used <- idx
        parts[[idx]] <- part
        if (is.finite(remaining)) {
            remaining <- remaining - nrow(part)
            if (remaining <= 0) {
                break
            }
        }
    }

    if (n_used == 1L) {
        return(parts[[1L]])
    }
    data.table::rbindlist(parts[seq_len(n_used)], use.names = TRUE, fill = TRUE)
}
# }}}

# Ensure storage_state, pruned_at, and optional external export columns exist
# with stable types on catalog/manifest tables while keeping 0-row tables at
# 0 rows (including 0-column data.table() inputs).
# store_catalog__normalize_storage_state {{{
store_catalog__normalize_storage_state <- function(
    rows,
    default_state = "internal",
    include_export = FALSE,
    copy = TRUE
) {
    checkmate::assert_choice(default_state, STATE_STORAGE_STATES)
    checkmate::assert_flag(include_export)
    checkmate::assert_flag(copy)
    rows <- if (isTRUE(copy)) {
        data.table::as.data.table(data.table::copy(rows))
    } else {
        data.table::as.data.table(rows)
    }
    n_rows <- nrow(rows)

    if (!"storage_state" %in% names(rows)) {
        data.table::set(
            rows,
            j = "storage_state",
            value = rep(default_state, n_rows)
        )
    } else if (n_rows > 0L) {
        col <- as.character(rows[["storage_state"]])
        missing <- is.na(col) | !nzchar(col)
        if (any(missing)) {
            col[missing] <- default_state
        }
        if (!identical(col, rows[["storage_state"]])) {
            data.table::set(rows, j = "storage_state", value = col)
        }
    } else if (!is.character(rows[["storage_state"]])) {
        data.table::set(rows, j = "storage_state", value = character())
    }

    if (!"pruned_at" %in% names(rows)) {
        data.table::set(rows, j = "pruned_at", value = state__na_utc(n_rows))
    } else if (!inherits(rows[["pruned_at"]], "POSIXct")) {
        coerced <- if (n_rows > 0L) {
            raw <- rows[["pruned_at"]]
            if (is.character(raw)) {
                raw[!nzchar(trimws(raw))] <- NA_character_
                as.POSIXct(
                    raw,
                    tz = "UTC",
                    tryFormats = c(
                        "%Y-%m-%dT%H:%M:%OSZ",
                        "%Y-%m-%dT%H:%M:%OS",
                        "%Y-%m-%d %H:%M:%OS",
                        "%Y-%m-%d"
                    )
                )
            } else {
                as.POSIXct(raw, origin = "1970-01-01", tz = "UTC")
            }
        } else {
            state__na_utc(0L)
        }
        data.table::set(rows, j = "pruned_at", value = coerced)
    }

    if (isTRUE(include_export)) {
        export_defaults <- list(
            export_path = NA_character_,
            export_sha256 = NA_character_,
            export_size = NA_real_
        )
        for (nm in names(export_defaults)) {
            if (!nm %in% names(rows)) {
                data.table::set(
                    rows,
                    j = nm,
                    value = rep(export_defaults[[nm]], n_rows)
                )
            } else if (identical(nm, "export_size") && !is.double(rows[[nm]])) {
                data.table::set(rows, j = nm, value = as.double(rows[[nm]]))
            } else if (
                !identical(nm, "export_size") && !is.character(rows[[nm]])
            ) {
                data.table::set(rows, j = nm, value = as.character(rows[[nm]]))
            }
        }
    }
    rows[]
}
# }}}

# Mark catalog or manifest rows as safely pruned in chunked IN (...) batches
# so provenance remains queryable after underlying files are reclaimed. Returns
# the total number of rows updated in DuckDB.
# store_catalog__mark_pruned {{{
store_catalog__mark_pruned <- function(
    conn,
    table,
    key_col,
    keys,
    pruned_at = state__now_utc()
) {
    checkmate::assert_choice(
        table,
        c("artifact", "extraction_result", "epw_morph_result", "epw_output")
    )
    checkmate::assert_string(key_col, min.chars = 1L)
    checkmate::assert_posixct(pruned_at, len = 1L, any.missing = FALSE)
    conn <- store_catalog__resolve_conn(conn)

    keys <- collapse::funique(collapse::na_rm(as.character(keys)), sort = FALSE)
    n <- length(keys)
    if (!n) {
        return(invisible(0L))
    }

    q_table <- ddb_ident(conn, table)
    q_col <- ddb_ident(conn, key_col)
    ts_lit <- ddb_literal(conn, pruned_at)
    chunk_size <- 2000L
    starts <- seq.int(1L, n, by = chunk_size)
    updated <- 0L
    for (s in starts) {
        e <- min(s + chunk_size - 1L, n)
        sql <- sprintf(
            "UPDATE %s SET storage_state = 'pruned', pruned_at = %s WHERE %s IN (%s)",
            q_table,
            ts_lit,
            q_col,
            paste(ddb_literal(conn, keys[s:e]), collapse = ",")
        )
        updated <- updated + as.integer(ddb_exec(conn, sql))
    }
    invisible(updated)
}
# }}}

# vim: fdm=marker :
