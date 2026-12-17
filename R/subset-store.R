# Subset Schema Repository: single authoritative registry of additive OPeNDAP
# subset catalog tables, primary/merge keys, DDL initialization, and
# transactional read/write/merge/run-manifest persistence helpers.

# Single authoritative registry of all additive OPeNDAP subset catalog tables,
# primary/merge keys, and inter-store import rules. Kept separate from
# store_catalog__init_schema() so base EsgStore$new() manifests retain only the
# core tables until subset workflows open them.
# subset_store__schema_registry {{{
subset_store__schema_registry <- function() {
    list(
        subset_content = list(
            ddl = paste(
                "source_key VARCHAR, version VARCHAR, checksum_type VARCHAR,",
                "checksum VARCHAR, size VARCHAR"
            ),
            primary_key = NULL,
            merge_keys = NULL,
            importable = TRUE,
            import_required = TRUE,
            import_order = 1L
        ),
        subset_directory = list(
            ddl = paste(
                "request_id VARCHAR PRIMARY KEY, source_count INTEGER,",
                "source_num_found INTEGER, directory_complete BOOLEAN"
            ),
            primary_key = "request_id",
            merge_keys = "request_id",
            importable = FALSE,
            import_required = FALSE,
            import_order = NA_integer_
        ),
        subset_demands = list(
            ddl = paste(
                "demand_id VARCHAR PRIMARY KEY, source_key VARCHAR, lon DOUBLE,",
                "lat DOUBLE, time_start VARCHAR, time_stop VARCHAR,",
                "receipt_path VARCHAR, receipt_sha256 VARCHAR"
            ),
            primary_key = "demand_id",
            merge_keys = "demand_id",
            importable = TRUE,
            import_required = TRUE,
            import_order = 5L
        ),
        subset_controls = list(
            ddl = paste(
                "source_key VARCHAR PRIMARY KEY, client VARCHAR,",
                "replica_cooldown DOUBLE, observed_at DOUBLE"
            ),
            primary_key = "source_key",
            merge_keys = "source_key",
            importable = FALSE,
            import_required = FALSE,
            import_order = NA_integer_
        ),
        subset_metadata = list(
            ddl = paste(
                "source_key VARCHAR, contract VARCHAR, metadata_path VARCHAR,",
                "metadata_sha256 VARCHAR, observed_at DOUBLE,",
                "open_seconds DOUBLE, metadata_seconds DOUBLE"
            ),
            primary_key = NULL,
            merge_keys = NULL,
            importable = TRUE,
            import_required = FALSE,
            import_order = 3L
        ),
        subset_jobs = list(
            ddl = paste(
                "source_key VARCHAR PRIMARY KEY, signature VARCHAR,",
                "status VARCHAR, error VARCHAR, contract VARCHAR,",
                "expected_blocks VARCHAR"
            ),
            primary_key = "source_key",
            merge_keys = "source_key",
            importable = TRUE,
            import_required = FALSE,
            import_order = 9L
        ),
        subset_blocks = list(
            ddl = paste(
                "block_id VARCHAR PRIMARY KEY, source_key VARCHAR,",
                "contract VARCHAR, ind_lat INTEGER, ind_lon INTEGER,",
                "lat_count INTEGER, lon_count INTEGER, time_start_index INTEGER,",
                "time_count INTEGER, path VARCHAR, sha256 VARCHAR,",
                "metadata_path VARCHAR, metadata_sha256 VARCHAR, url VARCHAR,",
                "data_node VARCHAR, observed_at DOUBLE"
            ),
            primary_key = "block_id",
            merge_keys = "block_id",
            importable = TRUE,
            import_required = TRUE,
            import_order = 4L
        ),
        subset_attempts = list(
            ddl = paste(
                "source_key VARCHAR, url VARCHAR, data_node VARCHAR,",
                "client VARCHAR, observed_at DOUBLE, open_seconds DOUBLE,",
                "elapsed_seconds DOUBLE, native_values DOUBLE, success BOOLEAN,",
                "error VARCHAR, error_kind VARCHAR"
            ),
            primary_key = NULL,
            merge_keys = NULL,
            importable = TRUE,
            import_required = FALSE,
            import_order = 8L
        ),
        subset_links = list(
            ddl = paste(
                "request_id VARCHAR, case_id VARCHAR, source_key VARCHAR,",
                "site_id VARCHAR, lon DOUBLE, lat DOUBLE, time_start VARCHAR,",
                "time_stop VARCHAR"
            ),
            primary_key = NULL,
            merge_keys = c("request_id", "source_key"),
            importable = TRUE,
            import_required = FALSE,
            import_order = 7L
        ),
        subset_candidates = list(
            ddl = paste(
                "candidate_id VARCHAR, source_key VARCHAR, url VARCHAR,",
                "data_node VARCHAR, priority INTEGER, variable_id VARCHAR,",
                "version VARCHAR"
            ),
            primary_key = NULL,
            merge_keys = "candidate_id",
            importable = TRUE,
            import_required = FALSE,
            import_order = 2L
        ),
        subset_neighborhoods = list(
            ddl = paste(
                "source_key VARCHAR, target_lon DOUBLE, target_lat DOUBLE,",
                "ind_lat INTEGER, ind_lon INTEGER, grid_lat DOUBLE,",
                "grid_lon DOUBLE, role VARCHAR"
            ),
            primary_key = NULL,
            merge_keys = NULL,
            importable = TRUE,
            import_required = TRUE,
            import_order = 6L
        ),
        subset_verified_replicas = list(
            ddl = paste(
                "source_key VARCHAR, url VARCHAR, logical_version VARCHAR,",
                "physical_version VARCHAR, tracking_id VARCHAR,",
                "checksum VARCHAR, size VARCHAR, receipt_sha256 VARCHAR"
            ),
            primary_key = NULL,
            merge_keys = c("source_key", "url"),
            importable = FALSE,
            import_required = FALSE,
            import_order = NA_integer_
        ),
        subset_runs = list(
            ddl = paste(
                "run_id VARCHAR PRIMARY KEY, observed_at DOUBLE,",
                "files_path VARCHAR, files_sha256 VARCHAR,",
                "requests_path VARCHAR, requests_sha256 VARCHAR,",
                "config_json VARCHAR, status VARCHAR,",
                "complete BOOLEAN, directory_complete BOOLEAN"
            ),
            primary_key = "run_id",
            merge_keys = "run_id",
            importable = FALSE,
            import_required = FALSE,
            import_order = NA_integer_
        ),
        subset_schema = list(
            ddl = "version INTEGER",
            primary_key = NULL,
            merge_keys = NULL,
            importable = FALSE,
            import_required = FALSE,
            import_order = NA_integer_
        ),
        subset_sources = list(
            ddl = paste(
                "source_key VARCHAR PRIMARY KEY, logical_id VARCHAR,",
                "source_id VARCHAR, experiment_id VARCHAR,",
                "variant_label VARCHAR, grid_label VARCHAR,",
                "table_id VARCHAR, frequency VARCHAR, variable_id VARCHAR,",
                "activity_id VARCHAR, institution_id VARCHAR,",
                "version VARCHAR, filename VARCHAR,",
                "datetime_start VARCHAR, datetime_end VARCHAR,",
                "url_download VARCHAR, acquisition_method VARCHAR,",
                "dataset_id VARCHAR, instance_id VARCHAR,",
                "tracking_id VARCHAR, calendar VARCHAR"
            ),
            primary_key = "source_key",
            merge_keys = "source_key",
            importable = TRUE,
            import_required = FALSE,
            import_order = 10L
        )
    )
}
# }}}

# Return the named DDL map for all additive subset_* tables from the registry.
# subset_store__definitions {{{
subset_store__definitions <- function() {
    lapply(subset_store__schema_registry(), `[[`, "ddl")
}
# }}}

# Return the ordered map of merge keys for importable subset tables from the
# single schema registry.
# subset_store__import_table_keys {{{
subset_store__import_table_keys <- function() {
    reg <- subset_store__schema_registry()
    keep <- vapply(reg, function(spec) isTRUE(spec$importable), logical(1L))
    import_specs <- reg[keep]
    ord <- order(vapply(
        import_specs,
        function(spec) spec$import_order,
        integer(1L)
    ))
    import_specs <- import_specs[ord]
    stats::setNames(
        lapply(import_specs, `[[`, "merge_keys"),
        names(import_specs)
    )
}
# }}}

# Return the table names required in a source store during block import.
# subset_store__import_required_tables {{{
subset_store__import_required_tables <- function() {
    reg <- subset_store__schema_registry()
    names(reg)[vapply(
        reg,
        function(spec) isTRUE(spec$import_required),
        logical(1L)
    )]
}
# }}}

# Ensure a single declared subset_* table exists on a connection or store.
# subset_store__ensure_table {{{
subset_store__ensure_table <- function(store_or_conn, table) {
    checkmate::assert_string(table, min.chars = 1L)
    conn <- store_catalog__resolve_conn(store_or_conn)
    if (identical(table, "subset_invalid_blocks")) {
        subset_store__ensure_table(conn, "subset_blocks")
        if (!"subset_invalid_blocks" %in% ddb_list_tables(conn)) {
            ddb_exec(
                conn,
                "CREATE TABLE IF NOT EXISTS subset_invalid_blocks AS SELECT *, CAST(NULL AS DOUBLE) AS invalidated_at FROM subset_blocks WHERE FALSE"
            )
        }
        return(invisible(NULL))
    }

    defs <- subset_store__definitions()
    if (!table %in% names(defs)) {
        cli::cli_abort("Unknown subset catalog table: {.val {table}}.")
    }
    existing_tables <- ddb_list_tables(conn)
    if (!table %in% existing_tables) {
        ddb_exec(
            conn,
            sprintf(
                "CREATE TABLE IF NOT EXISTS %s (%s)",
                ddb_ident(conn, table),
                defs[[table]]
            )
        )
    } else if (identical(table, "subset_sources")) {
        schema <- store_catalog__schema_executor(conn, existing_tables)
        store_catalog__add_columns(
            schema$exec,
            list(
                subset_sources = c(
                    "dataset_id VARCHAR",
                    "instance_id VARCHAR",
                    "tracking_id VARCHAR",
                    "calendar VARCHAR"
                )
            )
        )
        schema$flush()
    }
    invisible(NULL)
}
# }}}

# Initialize all additive subset_* tables and schema version 1L on demand.
# subset_store__init_schema {{{
subset_store__init_schema <- function(store_or_conn) {
    store <- if (inherits(store_or_conn, "EsgStore")) store_or_conn else NULL
    conn <- store_catalog__resolve_conn(store_or_conn)
    existing_tables <- ddb_list_tables(conn)
    # Validate any existing manifest version before queuing or flushing DDL so
    # an unsupported manifest fails cleanly without creating missing tables.
    version <- integer()
    if ("subset_schema" %in% existing_tables) {
        version <- ddb_query(conn, "SELECT version FROM subset_schema")$version
        if (length(version) && !identical(as.integer(version), 1L)) {
            if (!is.null(store)) {
                store$close()
            }
            stop("Unsupported raw subset manifest schema.", call. = FALSE)
        }
    }

    schema <- store_catalog__schema_executor(conn, existing_tables)
    exec <- schema$exec
    defs <- subset_store__definitions()
    for (table in names(defs)) {
        exec(sprintf(
            "CREATE TABLE IF NOT EXISTS %s (%s)",
            table,
            defs[[table]]
        ))
    }
    store_catalog__add_columns(
        exec,
        list(
            subset_attempts = "error_kind VARCHAR",
            subset_jobs = "expected_blocks VARCHAR",
            subset_sources = c(
                "dataset_id VARCHAR",
                "instance_id VARCHAR",
                "tracking_id VARCHAR",
                "calendar VARCHAR"
            )
        )
    )
    if (!"subset_invalid_blocks" %in% existing_tables) {
        exec(
            "CREATE TABLE IF NOT EXISTS subset_invalid_blocks AS SELECT *, CAST(NULL AS DOUBLE) AS invalidated_at FROM subset_blocks WHERE FALSE"
        )
    }
    schema$flush()

    if (!length(version)) {
        ddb_exec(conn, "INSERT INTO subset_schema VALUES (1)")
    }
    invisible(conn)
}
# }}}

# Restrict source-local subset rows in DuckDB before materializing in R.
# subset_store__read_source_rows {{{
subset_store__read_source_rows <- function(conn, table, source_key) {
    store_catalog__read_in(conn, table, "source_key", source_key)
}
# }}}

# Read a subset catalog table, optionally filtered to one or more source_keys.
# subset_store__read_table {{{
subset_store__read_table <- function(conn, table, source_key = NULL) {
    conn <- store_catalog__resolve_conn(conn)
    if (is.null(source_key)) {
        data.table::as.data.table(ddb_read_table(conn, table))
    } else {
        subset_store__read_source_rows(conn, table, source_key)
    }
}
# }}}

# Merge content, history, and keyed rows without silently replacing a valid
# committed block or window. Defaults merge keys from subset_store__schema_registry().
# subset_store__merge_table_rows {{{
subset_store__merge_table_rows <- function(
    target,
    table,
    incoming,
    prior,
    keys = NULL
) {
    if (!nrow(incoming)) {
        return(0L)
    }
    if (missing(keys)) {
        reg <- subset_store__schema_registry()
        if (!table %in% names(reg)) {
            cli::cli_abort("Unknown subset catalog table: {.val {table}}.")
        }
        keys <- reg[[table]]$merge_keys
    }
    if (length(keys)) {
        common <- collapse::join(
            incoming,
            prior,
            on = keys,
            how = "inner",
            multiple = TRUE,
            suffix = c(".incoming", ".prior"),
            verbose = 0L,
            overid = 2L
        )
        if (table == "subset_blocks" && nrow(common)) {
            stable <- c("source_key", "contract", "sha256", "metadata_sha256")
            for (name in stable) {
                if (
                    any(
                        common[[paste0(name, ".incoming")]] !=
                            common[[paste0(name, ".prior")]]
                    )
                ) {
                    stop(
                        "Imported block conflicts with a committed block.",
                        call. = FALSE
                    )
                }
            }
            existing <- collapse::join(
                prior,
                incoming,
                on = keys,
                how = "semi",
                verbose = 0L,
                overid = 2L
            )
            stopifnot(all(vapply(
                seq_len(nrow(existing)),
                function(i) opendap__block_valid(existing[i]),
                TRUE
            )))
        }
        if (table == "subset_links" && nrow(common)) {
            # The same case label cannot be associated with different windows during import.
            stable <- c(
                "case_id",
                "site_id",
                "lon",
                "lat",
                "time_start",
                "time_stop"
            )
            for (name in stable) {
                x <- common[[paste0(name, ".incoming")]]
                y <- common[[paste0(name, ".prior")]]
                stopifnot(identical(x, y))
            }
        }
        incoming <- collapse::join(
            incoming,
            prior,
            on = keys,
            how = "anti",
            verbose = 0L,
            overid = 2L
        )
    } else {
        incoming <- data.table::fsetdiff(incoming, prior)
    }
    if (nrow(incoming)) {
        prior_cols <- names(prior)
        if (length(prior_cols)) {
            missing_cols <- setdiff(prior_cols, names(incoming))
            if (length(missing_cols)) {
                incoming <- data.table::copy(incoming)
                for (col in missing_cols) {
                    data.table::set(
                        incoming,
                        j = col,
                        value = rep(prior[[col]][NA_integer_], nrow(incoming))
                    )
                }
            }
            if (all(prior_cols %in% names(incoming))) {
                incoming <- incoming[, prior_cols, with = FALSE]
            }
        }
        ddb_append_table(target, table, as.data.frame(incoming))
    }
    nrow(incoming)
}
# }}}

# Verify a local subset artifact exists and matches its recorded SHA-256 digest.
# opendap__file_verified {{{
opendap__file_verified <- function(path, sha256) {
    file.exists(path) && identical(checksum_file(path), sha256)
}
# }}}

# Check both immutable artifacts without changing manifest or reader state.
# opendap__block_valid {{{
opendap__block_valid <- function(block) {
    opendap__file_verified(block$path, block$sha256) &&
        opendap__file_verified(block$metadata_path, block$metadata_sha256)
}
# }}}

# Preserve all available published evidence before cache reuse or inventory
# inheritance. Different declared digest algorithms remain incomparable.
# opendap__record_content {{{
opendap__record_content <- function(conn, candidates) {
    if (!nrow(candidates)) {
        return(invisible(NULL))
    }
    columns <- c("source_key", "version", "checksum_type", "checksum", "size")
    current <- data.table::as.data.table(data.table::copy(
        collapse::funique(
            collapse::ss(candidates, j = columns, check = FALSE),
            sort = FALSE
        )
    ))
    prior <- subset_store__read_source_rows(
        conn,
        "subset_content",
        collapse::funique(current$source_key, sort = FALSE)
    )
    if (nrow(prior) && nrow(current)) {
        g_p <- collapse::GRP(prior$source_key, sort = FALSE)
        p_splits <- collapse::gsplit(
            seq_len(nrow(prior)),
            g_p,
            use.g.names = FALSE
        )
        g_c <- collapse::GRP(current$source_key, sort = FALSE)
        c_splits <- collapse::gsplit(
            seq_len(nrow(current)),
            g_c,
            use.g.names = FALSE
        )
        p_pos <- collapse::fmatch(g_c$groups[[1L]], g_p$groups[[1L]])

        c_ver <- as.character(current$version)
        c_csum <- tolower(as.character(current$checksum))
        c_calgo <- tolower(as.character(current$checksum_type))
        c_sz <- suppressWarnings(as.numeric(current$size))

        p_ver <- as.character(prior$version)
        p_csum <- tolower(as.character(prior$checksum))
        p_calgo <- tolower(as.character(prior$checksum_type))
        p_sz <- suppressWarnings(as.numeric(prior$size))

        for (k in collapse::whichNA(p_pos, invert = TRUE)) {
            known_idx <- p_splits[[p_pos[[k]]]]
            for (i in c_splits[[k]]) {
                if (
                    any(
                        !query_result__compatible_vecs(
                            i,
                            known_idx,
                            c_ver,
                            c_csum,
                            c_calgo,
                            c_sz,
                            p_ver,
                            p_csum,
                            p_calgo,
                            p_sz
                        )
                    )
                ) {
                    stop(
                        "Conflicting published content metadata for saved source identity.",
                        call. = FALSE
                    )
                }
            }
        }
    }
    additions <- data.table::fsetdiff(current, prior)
    if (nrow(additions)) {
        ddb_append_table(conn, "subset_content", as.data.frame(additions))
    }
    invisible(NULL)
}
# }}}

# Selection receipts include the CF decoder revision as well as the physical
# window. Older derived selections must be checked again against the native
# axis, while unchanged raw block contracts still permit exact weather reuse.
# opendap__demand_ids {{{
opendap__demand_ids <- function(links) {
    n <- nrow(links)
    if (!n) {
        return(character())
    }
    g <- collapse::GRP(
        list(
            links$source_key,
            links$lon,
            links$lat,
            links$time_start,
            links$time_stop
        ),
        sort = FALSE,
        return.order = FALSE
    )
    grp <- g$groups
    u_ids <- vapply(
        seq_len(g$N.groups),
        function(i) {
            state__hash(
                "raw-demand-receipt-v4-cf-boundary-order",
                grp[[1L]][[i]],
                grp[[2L]][[i]],
                grp[[3L]][[i]],
                grp[[4L]][[i]],
                grp[[5L]][[i]]
            )
        },
        character(1L)
    )
    u_ids[g$group.id]
}
# }}}

# Publish independently checked native selection receipts, including an empty
# selection. Empty windows must never borrow another window's completed blocks.
# opendap__save_demands {{{
opendap__save_demands <- function(conn, demands, dest, transaction = TRUE) {
    if (is.null(demands) || !nrow(demands)) {
        return(invisible(NULL))
    }
    records <- data.table::copy(demands)
    paths <- character(nrow(demands))
    checksums <- character(nrow(demands))
    for (i in seq_len(nrow(demands))) {
        payload <- as.data.frame(demands[i])
        # The demand identity stays stable while its receipt is immutable. A
        # repeated first-block/final-result publication reuses checked bytes;
        # a changed descriptor gets a new path before any manifest reference
        # changes, preserving every previously committed receipt on interruption.
        version <- checksum_bytes(
            serialize(payload, NULL, version = 3L),
            "sha256"
        )
        paths[[i]] <- file.path(
            dest,
            "subsets",
            paste0("demand-", demands$demand_id[[i]], "-", version, ".rds")
        )
        actual <- if (file.exists(paths[[i]])) {
            checksum_file(paths[[i]])
        } else {
            NULL
        }
        if (!identical(actual, version)) {
            store__extract_cache_write(paths[[i]], payload)
            actual <- checksum_file(paths[[i]])
        }
        stopifnot(identical(actual, version))
        checksums[[i]] <- actual
    }

    # Register all immutable publications together. A failed replacement leaves
    # prior demand references intact; unregistered files can be reused later.
    store_catalog__with_tx(conn, active = transaction, {
        dataset__set_cols(
            records,
            list(
                native_ranges = NULL,
                receipt_path = paths,
                receipt_sha256 = checksums
            )
        )
        # Identical verified selections need no manifest replacement for each city.
        prior <- store_catalog__read_in(
            conn,
            "subset_demands",
            "demand_id",
            records$demand_id
        )
        changed <- data.table::fsetdiff(
            records[, names(prior), with = FALSE],
            prior
        )
        if (nrow(changed)) {
            store_catalog__delete_in(
                conn,
                "subset_demands",
                "demand_id",
                changed$demand_id
            )
            ddb_append_table(conn, "subset_demands", as.data.frame(changed))
        }
    })
    invisible(NULL)
}
# }}}

# Read normalized previously required interval observations from checked local
# metadata only. Weather Parquet payloads need not be read for this comparison.
# subset_store__saved_bounds {{{
subset_store__saved_bounds <- function(blocks) {
    if (!nrow(blocks)) {
        return(NULL)
    }
    pieces <- lapply(blocks$metadata_path, function(path) readRDS(path)$bounds)
    unique(data.table::rbindlist(pieces, fill = TRUE))
}
# }}}

# Preserve the original File directory's collection status independently of
# later deliberate row selections or same-File Replica discovery.
# opendap__directory {{{
opendap__directory <- function(selection) {
    count <- selection$source_count
    found <- selection$source_num_found
    known <- length(count) == 1L &&
        length(found) == 1L &&
        !anyNA(c(count, found)) &&
        count >= 0L &&
        found >= 0L
    list(
        source_count = if (known) as.integer(count) else NA_integer_,
        source_num_found = if (known) as.integer(found) else NA_integer_,
        directory_complete = if (known) count == found else NA
    )
}
# }}}

# Older manifests have no directory evidence. Keep that uncertainty explicit
# rather than certifying completeness from the presence of weather blocks.
# opendap__saved_directory {{{
opendap__saved_directory <- function(conn, request_ids = NULL) {
    if (is.null(request_ids)) {
        request_ids <- ddb_query(
            conn,
            "SELECT DISTINCT request_id FROM subset_links"
        )$request_id
    }
    request_ids <- unique(request_ids)
    out <- data.table::data.table(
        request_id = request_ids,
        source_count = rep.int(NA_integer_, length(request_ids)),
        source_num_found = rep.int(NA_integer_, length(request_ids)),
        directory_complete = rep.int(NA, length(request_ids))
    )
    if ("subset_directory" %in% ddb_list_tables(conn) && nrow(out)) {
        saved <- store_catalog__read_in(
            conn,
            "subset_directory",
            "request_id",
            out$request_id
        )
        rows <- match(out$request_id, saved$request_id)
        for (column in names(out)[-1L]) {
            data.table::set(out, j = column, value = saved[[column]][rows])
        }
    }
    out
}
# }}}

# Save corner membership with each durable block, so partial failed sources
# remain readable and a later replica cannot hide already acquired data.
# opendap__save_membership {{{
opendap__save_membership <- function(conn, source_key, neighborhoods) {
    cols <- c(
        "target_lon",
        "target_lat",
        "ind_lat",
        "ind_lon",
        "grid_lat",
        "grid_lon",
        "role"
    )
    membership <- unique(neighborhoods[, cols, with = FALSE])
    data.table::set(membership, j = "source_key", value = source_key)
    data.table::setcolorder(membership, c("source_key", cols))
    existing <- subset_store__read_source_rows(
        conn,
        "subset_neighborhoods",
        source_key
    )
    additions <- data.table::fsetdiff(membership, existing)
    if (nrow(additions)) {
        ddb_append_table(conn, "subset_neighborhoods", as.data.frame(additions))
    }
}
# }}}

# Register only new candidate identities and return the selected prior inventory.
# Existing pinned candidates win, matching the former first-row deduplication.
# opendap__register_candidates {{{
opendap__register_candidates <- function(conn, candidates) {
    has_rows <- is.data.frame(candidates) && nrow(candidates) > 0L
    keys <- if (has_rows && "source_key" %in% names(candidates)) {
        unique(candidates$source_key)
    } else {
        character()
    }
    prior <- subset_store__read_source_rows(
        conn,
        "subset_candidates",
        keys
    )
    if (!has_rows) {
        return(prior)
    }
    incoming <- unique(
        candidates[, names(prior), with = FALSE],
        by = "candidate_id"
    )
    additions <- incoming[!incoming$candidate_id %in% prior$candidate_id]
    if (nrow(additions)) {
        ddb_append_table(conn, "subset_candidates", as.data.frame(additions))
    }
    prior
}
# }}}

# Initialize subset schema on an open Store and adopt any verified pending
# block publication receipts left behind by an interrupted owner in one
# atomic transaction.
# opendap__adopt_pending {{{
opendap__adopt_pending <- function(store, dest = store$path) {
    dir.create(
        file.path(dest, "subsets"),
        recursive = TRUE,
        showWarnings = FALSE
    )
    conn <- subset_store__init_schema(store)
    # A checked publication receipt survives a process exit between the atomic
    # artifact rename and manifest commit. Only fully verified pairs are adopted.
    pending <- list.files(
        file.path(dest, "subsets"),
        pattern = "^pending-.*[.]rds$",
        full.names = TRUE
    )
    if (!length(pending)) {
        return(conn)
    }

    n_pending <- length(pending)
    valid_paths <- character(n_pending)
    valid_rows <- vector("list", n_pending)
    n_valid <- 0L
    for (path in pending) {
        if (!store__extract_cache_available(path)) {
            next
        }
        row <- readRDS(path)
        if (!opendap__block_valid(row)) {
            next
        }
        n_valid <- n_valid + 1L
        valid_paths[[n_valid]] <- path
        valid_rows[[n_valid]] <- row
    }
    if (!n_valid) {
        return(conn)
    }
    valid_paths <- valid_paths[seq_len(n_valid)]
    rows_dt <- data.table::rbindlist(
        valid_rows[seq_len(n_valid)],
        use.names = TRUE,
        fill = TRUE
    )

    # Verify native contract consistency across all pending receipts and
    # existing committed blocks in one batched lookup before mutating.
    g_sk <- collapse::GRP(rows_dt$source_key, sort = FALSE)
    if (
        any(
            collapse::fndistinct(
                rows_dt$contract,
                g = g_sk,
                use.g.names = FALSE
            ) >
                1L
        )
    ) {
        stop(
            "Pending Replica publication conflicts with native identity.",
            call. = FALSE
        )
    }
    source_keys <- g_sk$groups[[1L]]
    prior_blocks <- store_catalog__read_in(
        conn,
        "subset_blocks",
        "source_key",
        source_keys
    )
    if (nrow(prior_blocks)) {
        first_contracts <- rows_dt$contract[g_sk$group.starts]
        p_pos <- collapse::fmatch(prior_blocks$source_key, source_keys)
        if (any(prior_blocks$contract != first_contracts[p_pos])) {
            stop(
                "Pending Replica publication conflicts with native identity.",
                call. = FALSE
            )
        }
    }

    # Read each unique verified metadata receipt once and assemble batched
    # membership and demand updates before opening the single transaction.
    unique_meta_paths <- collapse::funique(rows_dt$metadata_path, sort = FALSE)
    meta_by_path <- lapply(unique_meta_paths, readRDS)
    meta_pos <- collapse::fmatch(rows_dt$metadata_path, unique_meta_paths)

    mem_cols <- c(
        "target_lon",
        "target_lat",
        "ind_lat",
        "ind_lon",
        "grid_lat",
        "grid_lon",
        "role"
    )
    mem_parts <- vector("list", n_valid)
    demand_parts <- vector("list", n_valid)
    n_mem <- 0L
    n_dem <- 0L
    for (i in seq_len(n_valid)) {
        info <- meta_by_path[[meta_pos[[i]]]]
        if (!is.null(info$neighborhoods) && nrow(info$neighborhoods)) {
            nb <- data.table::as.data.table(data.table::copy(
                collapse::ss(info$neighborhoods, j = mem_cols, check = FALSE)
            ))
            data.table::set(
                nb,
                j = "source_key",
                value = rows_dt$source_key[[i]]
            )
            data.table::setcolorder(nb, c("source_key", mem_cols))
            n_mem <- n_mem + 1L
            mem_parts[[n_mem]] <- nb
        }
        if (!is.null(info$demands) && nrow(info$demands)) {
            n_dem <- n_dem + 1L
            demand_parts[[n_dem]] <- data.table::as.data.table(info$demands)
        }
    }
    all_membership <- if (n_mem) {
        unique(data.table::rbindlist(
            mem_parts[seq_len(n_mem)],
            use.names = TRUE
        ))
    } else {
        NULL
    }
    all_demands <- if (n_dem) {
        unique(
            data.table::rbindlist(
                demand_parts[seq_len(n_dem)],
                use.names = TRUE,
                fill = TRUE
            ),
            by = "demand_id",
            fromLast = TRUE
        )
    } else {
        NULL
    }
    blocks_to_write <- unique(rows_dt, by = "block_id", fromLast = TRUE)

    # A refreshed block can retain its native ID while publishing a new
    # target descriptor. Adopt all verified receipts in one transaction,
    # including replacement of older references to refreshed block IDs.
    store_catalog__with_tx(conn, {
        store_catalog__delete_in(
            conn,
            "subset_blocks",
            "block_id",
            blocks_to_write$block_id
        )
        ddb_append_table(
            conn,
            "subset_blocks",
            as.data.frame(blocks_to_write)
        )
        if (!is.null(all_membership) && nrow(all_membership)) {
            existing_mem <- store_catalog__read_in(
                conn,
                "subset_neighborhoods",
                "source_key",
                collapse::funique(all_membership$source_key, sort = FALSE)
            )
            mem_additions <- data.table::fsetdiff(all_membership, existing_mem)
            if (nrow(mem_additions)) {
                ddb_append_table(
                    conn,
                    "subset_neighborhoods",
                    as.data.frame(mem_additions)
                )
            }
        }
        if (!is.null(all_demands) && nrow(all_demands)) {
            opendap__save_demands(
                conn,
                all_demands,
                dest,
                transaction = FALSE
            )
        }
    })
    unlink(c(valid_paths, paste0(valid_paths, ".json")))
    conn
}
# }}}

# Create only additive raw-subset tables in the existing single-owner Store.
# opendap__open {{{
opendap__open <- function(dest) {
    store <- EsgStore$new(dest)
    opened <- FALSE
    on.exit(if (!opened) store$close(), add = TRUE)
    opendap__adopt_pending(store, dest)
    opened <- TRUE
    store
}
# }}}

# Keep scientific identity independent of reusable weather coverage. A damaged
# Parquet file invalidates its values, but its committed contract and any still
# verified metadata remain evidence for checking a replacement endpoint.
# opendap__saved_identity {{{
opendap__saved_identity <- function(conn, source_key) {
    tables <- c(
        "subset_blocks",
        "subset_invalid_blocks",
        if ("subset_metadata" %in% ddb_list_tables(conn)) "subset_metadata"
    )
    evidence <- data.table::rbindlist(
        lapply(
            tables,
            subset_store__read_source_rows,
            conn = conn,
            source_key = source_key
        ),
        fill = TRUE
    )
    contracts <- unique(evidence$contract)
    if (length(contracts) > 1L) {
        stop("Saved blocks have conflicting native identities.", call. = FALSE)
    }
    metadata <- unique(evidence, by = c("metadata_path", "metadata_sha256"))
    checked <- vapply(
        seq_len(nrow(metadata)),
        function(i) {
            opendap__file_verified(
                metadata$metadata_path[[i]],
                metadata$metadata_sha256[[i]]
            )
        },
        logical(1L)
    )
    list(
        contract = if (length(contracts)) contracts[[1L]] else NULL,
        bounds = subset_store__saved_bounds(metadata[checked])
    )
}
# }}}

# Reuse committed blocks only after both artifacts pass local integrity checks.
# opendap__valid_blocks {{{
opendap__valid_blocks <- function(store, source_key = NULL) {
    conn <- store__conn(store)
    blocks <- as.data.frame(subset_store__read_table(
        conn,
        "subset_blocks",
        source_key
    ))
    if (!nrow(blocks)) {
        return(data.table::as.data.table(blocks))
    }
    valid <- vapply(
        seq_len(nrow(blocks)),
        function(i) {
            opendap__block_valid(blocks[i, , drop = FALSE])
        },
        logical(1L)
    )
    if (any(!valid)) {
        invalid <- blocks[!valid, , drop = FALSE]
        invalid$invalidated_at <- as.double(Sys.time())
        # Preserve the failed receipt as audit history while excluding it from
        # active coverage. A completed job's expected IDs still reveal the gap.
        store_catalog__with_tx(conn, {
            ddb_append_table(conn, "subset_invalid_blocks", invalid)
            store_catalog__delete_in(
                conn,
                "subset_blocks",
                "block_id",
                invalid$block_id
            )
        })
    }
    data.table::as.data.table(blocks[valid, , drop = FALSE])
}
# }}}

# Choose a content-version path without replacing any previously published
# bytes. A damaged file keeps its name for audit; repaired bytes get a new one.
# opendap__block_artifact_path {{{
opendap__block_artifact_path <- function(dest, block_id, sha256, extension) {
    directory <- file.path(dest, "subsets")
    name <- paste0(block_id, "-", sha256)
    path <- file.path(directory, paste0(name, extension))
    if (file.exists(path) && !identical(checksum_file(path), sha256)) {
        path <- tempfile(
            pattern = "repair-",
            tmpdir = directory,
            fileext = extension
        )
    }
    path
}
# }}}

# Incremental append-through ledger for client-scoped OPeNDAP attempt history.
# Performs one SQL-pushed-down initial load filtered to the active client,
# ranking/cooldown window, and optional source_key/data_node scope, then durably
# appends new observations to DuckDB while buffering them in memory for lazy
# merging on history().
# subset_store__attempt_ledger {{{
subset_store__attempt_ledger <- function(
    conn,
    client,
    source_keys = NULL,
    window_start = as.double(Sys.time()) -
        DATA_NODE_TELEMETRY_DEFAULTS$opendap_window_seconds,
    data_nodes = NULL
) {
    conn <- store_catalog__resolve_conn(conn)
    checkmate::assert_string(client, min.chars = 1L)
    checkmate::assert_number(window_start, finite = TRUE)
    checkmate::assert_character(source_keys, null.ok = TRUE)
    checkmate::assert_character(data_nodes, null.ok = TRUE)

    sk <- if (is.null(source_keys)) {
        NULL
    } else {
        collapse::funique(
            collapse::na_rm(as.character(source_keys)),
            sort = FALSE
        )
    }
    dn <- if (is.null(data_nodes)) {
        NULL
    } else {
        collapse::funique(
            collapse::na_rm(as.character(data_nodes)),
            sort = FALSE
        )
    }

    clauses <- c(
        sprintf("client = %s", ddb_literal(conn, client)),
        sprintf("observed_at >= %s", ddb_literal(conn, as.double(window_start)))
    )

    if (!is.null(sk) || !is.null(dn)) {
        n_sk <- length(sk)
        n_dn <- length(dn)
        if (!n_sk && !n_dn) {
            clauses <- "FALSE"
        } else if (n_sk <= 2000L && n_dn <= 2000L) {
            scope <- character()
            if (n_sk) {
                sk_lit <- paste(ddb_literal(conn, sk), collapse = ",")
                scope <- c(scope, sprintf("source_key IN (%s)", sk_lit))
            }
            if (!is.null(dn)) {
                if (n_dn) {
                    scope <- c(
                        scope,
                        sprintf(
                            "data_node IN (%s)",
                            paste(ddb_literal(conn, dn), collapse = ",")
                        )
                    )
                }
            } else if (n_sk && "subset_candidates" %in% ddb_list_tables(conn)) {
                scope <- c(
                    scope,
                    sprintf(
                        "data_node IN (SELECT DISTINCT data_node FROM subset_candidates WHERE source_key IN (%s) AND data_node IS NOT NULL)",
                        sk_lit
                    )
                )
            }
            if (length(scope)) {
                clauses <- c(
                    clauses,
                    sprintf("(%s)", paste(scope, collapse = " OR "))
                )
            }
        }
    }

    sql <- paste0(
        "SELECT * FROM subset_attempts WHERE ",
        paste(clauses, collapse = " AND ")
    )
    base <- data.table::as.data.table(ddb_query(conn, sql))
    pending <- vector("list", 16L)
    n_pending <- 0L
    rev <- 1L

    record <- function(row) {
        checkmate::assert_data_frame(row)
        if (!nrow(row)) {
            return(invisible(row))
        }
        row_df <- as.data.frame(row)
        ddb_append_table(conn, "subset_attempts", row_df)
        if (n_pending == length(pending)) {
            length(pending) <<- length(pending) * 2L
        }
        n_pending <<- n_pending + 1L
        pending[[n_pending]] <<- row_df
        rev <<- rev + 1L
        invisible(row_df)
    }

    history <- function() {
        if (n_pending > 0L) {
            batch <- pending[seq_len(n_pending)]
            base <<- data.table::rbindlist(
                c(list(base), batch),
                use.names = TRUE,
                fill = TRUE
            )
            pending <<- vector("list", 16L)
            n_pending <<- 0L
        }
        base
    }

    revision <- function() {
        rev
    }

    list(
        record = record,
        history = history,
        revision = revision
    )
}
# }}}

# A source job result or failure becomes a small observation, never a new case.
# opendap__attempt {{{
opendap__attempt <- function(
    store,
    job,
    client,
    success,
    error = NA_character_,
    result = NULL,
    open_seconds = if (is.null(result$open_seconds)) {
        NA_real_
    } else {
        result$open_seconds
    },
    elapsed_seconds = as.double(Sys.time()) - job$began,
    native_values = 0,
    error_kind = opendap__failure_kind(error),
    ledger = NULL
) {
    row <- data.frame(
        source_key = as.character(job$source_key),
        url = as.character(job$url),
        data_node = as.character(job$data_node),
        client = as.character(client),
        observed_at = as.double(Sys.time()),
        open_seconds = as.double(open_seconds),
        elapsed_seconds = as.double(elapsed_seconds),
        native_values = as.double(native_values),
        success = as.logical(success),
        error = as.character(error),
        error_kind = as.character(error_kind),
        stringsAsFactors = FALSE
    )
    if (!is.null(ledger)) {
        ledger$record(row)
    } else {
        ddb_append_table(store__conn(store), "subset_attempts", row)
    }
}
# }}}

# Commit immutable native selection evidence independently of weather blocks.
# The caller remains the single writer; a failed transaction preserves all
# earlier demand receipts, raw blocks and pinned native identities.
# opendap__save_metadata {{{
opendap__save_metadata <- function(store, job, info) {
    conn <- store__conn(store)
    known <- opendap__saved_identity(conn, job$source_key)
    if (!is.null(known$contract) && !identical(known$contract, info$contract)) {
        stop(
            "Native selection conflicts with the saved source identity.",
            call. = FALSE
        )
    }
    sha256 <- checksum_bytes(serialize(info, NULL, version = 3L), "sha256")
    path <- opendap__block_artifact_path(
        job$dest,
        paste0("selection-", job$source_key),
        sha256,
        ".rds"
    )
    if (!file.exists(path)) {
        store__extract_cache_write(path, info)
    }
    row <- data.frame(
        source_key = job$source_key,
        contract = info$contract,
        metadata_path = path,
        metadata_sha256 = sha256,
        observed_at = as.double(Sys.time()),
        open_seconds = info$open_seconds,
        metadata_seconds = info$metadata_seconds
    )
    existing <- subset_store__read_source_rows(
        conn,
        "subset_metadata",
        job$source_key
    )
    store_catalog__with_tx(conn, {
        if (!sha256 %in% existing$metadata_sha256) {
            ddb_append_table(conn, "subset_metadata", row)
        }
        # Forced refreshes retain their checked descriptor but cannot attach a new
        # target to pre-call blocks before the first refreshed block commits.
        if (isTRUE(job$publish_metadata)) {
            opendap__save_demands(
                conn,
                info$demands,
                job$dest,
                transaction = FALSE
            )
            opendap__save_membership(conn, job$source_key, info$neighborhoods)
        }
    })
    invisible(NULL)
}
# }}}

# Record a source state with a conditional identity instead of mutating readers.
# opendap__job_state {{{
opendap__job_state <- function(
    store,
    key,
    signature,
    status,
    error = NA_character_,
    contract = NA_character_
) {
    conn <- store__conn(store)
    store_catalog__delete_in(conn, "subset_jobs", "source_key", key)
    expected <- if (status == "done") {
        as.character(jsonlite::toJSON(
            sort(opendap__valid_blocks(store, key)$block_id),
            auto_unbox = FALSE
        ))
    } else {
        NA_character_
    }
    ddb_append_table(
        conn,
        "subset_jobs",
        data.frame(
            source_key = key,
            signature = signature,
            status = status,
            error = error,
            contract = contract,
            expected_blocks = expected
        )
    )
}
# }}}

# Load persisted verified alternate replicas from the store catalog.
# opendap__load_verified_replicas {{{
opendap__load_verified_replicas <- function(conn, source_keys = NULL) {
    if (!"subset_verified_replicas" %in% ddb_list_tables(conn)) {
        return(NULL)
    }
    rows <- subset_store__read_table(
        conn,
        "subset_verified_replicas",
        source_keys
    )
    if (!nrow(rows)) {
        return(NULL)
    }
    data.table::as.data.table(rows)
}
# }}}

# Reconstruct candidate rows from subset_candidates and subset_content when
# resuming a store seeded without a saved EsgResultFile snapshot.
# opendap__saved_candidates {{{
opendap__saved_candidates <- function(conn, source_keys = NULL) {
    cand <- subset_store__read_table(conn, "subset_candidates", source_keys)
    if (!nrow(cand)) {
        if (
            !is.null(source_keys) &&
                nrow(ddb_query(conn, "SELECT 1 FROM subset_content LIMIT 1")) >
                    0L
        ) {
            cont_schema <- data.table::as.data.table(ddb_query(
                conn,
                "SELECT * FROM subset_content WHERE FALSE"
            ))
            add_cols <- setdiff(names(cont_schema), c(names(cand), "version"))
            for (col in add_cols) {
                data.table::set(cand, j = col, value = cont_schema[[col]][0L])
            }
            for (col in c("checksum_type", "checksum", "size")) {
                if (!col %in% names(cand)) {
                    data.table::set(cand, j = col, value = character())
                }
            }
            periods <- opendap__file_periods(character())
            dataset__set_cols(
                cand,
                c(periods, list(record_index = integer()))
            )
        }
        return(cand)
    }
    cont <- subset_store__read_source_rows(
        conn,
        "subset_content",
        collapse::funique(collapse::na_rm(cand$source_key), sort = FALSE)
    )
    if (nrow(cont)) {
        cont <- data.table::copy(collapse::funique(cont, cols = "source_key"))
        drop_ver <- intersect("version", names(cont))
        if (length(drop_ver)) {
            cont <- cont[, setdiff(names(cont), drop_ver), with = FALSE]
        }
        cand <- collapse::join(
            cand,
            cont,
            on = "source_key",
            how = "left",
            overid = 2L,
            verbose = 0L,
            multiple = FALSE
        )
    }
    for (col in c("checksum_type", "checksum", "size")) {
        if (!col %in% names(cand)) {
            data.table::set(cand, j = col, value = NA_character_)
        }
    }
    periods <- opendap__file_periods(cand$url)
    dataset__set_cols(
        cand,
        c(periods, list(record_index = seq_len(nrow(cand))))
    )
    cand
}
# }}}

# Reconstruct request rows from subset_links when resuming a store that has no
# saved requests payload (e.g., seeded via import_subset_blocks()).
# opendap__saved_requests {{{
opendap__saved_requests <- function(conn, source_keys = NULL) {
    links <- subset_store__read_table(conn, "subset_links", source_keys)
    if (!nrow(links)) {
        stop("No subset acquisition state found in this store.", call. = FALSE)
    }
    meta_cols <- c(
        "request_id",
        "case_id",
        "site_id",
        "lon",
        "lat",
        "time_start",
        "time_stop"
    )
    req <- unique(links[, meta_cols, with = FALSE])
    if (anyDuplicated(req$request_id)) {
        stop(
            "Saved subset links contain conflicting definitions for one request_id.",
            call. = FALSE
        )
    }
    g <- collapse::GRP(links$request_id, sort = FALSE)
    keys <- lapply(
        collapse::gsplit(links$source_key, g, use.g.names = FALSE),
        function(k) unique(k[!is.na(k)])
    )
    group_ids <- g$groups[[1L]]
    if (!identical(group_ids, req$request_id)) {
        keys <- keys[match(req$request_id, group_ids)]
    }
    # Preserve exact pinned (request_id, source_key) sets across multi-source
    # stores instead of dropping source_key and cross-matching candidates.
    if (all(lengths(keys) == 1L)) {
        data.table::set(
            req,
            j = "source_key",
            value = vapply(keys, `[[`, character(1L), 1L)
        )
    } else {
        data.table::set(req, j = "source_key", value = keys)
    }
    as.data.frame(req)
}
# }}}

# Write an immutable run provenance receipt hashing inputs and implementation.
# subset_store__record_run {{{
subset_store__record_run <- function(
    dest,
    requests,
    files,
    candidates,
    config
) {
    run_id <- basename(tempfile("run-", tmpdir = file.path(dest, "subsets")))
    ns <- environment(opendap__fetch)
    impl_names <- c(
        ls(ns, pattern = "^opendap__"),
        ls(ns, pattern = "^subset_store__"),
        ls(ns, pattern = "^subset_read__"),
        "dataset__read_neighborhood",
        "dataset__read_dap_weather",
        "dataset__boundary_calendar",
        "dataset__neighborhood_time_indices",
        "dataset__neighborhood_bounds",
        "dataset__native_bounds_rows",
        "dataset__read_slice",
        "dataset__set_cols"
    )
    store__extract_cache_write(
        file.path(dest, "subsets", paste0(run_id, ".rds")),
        list(
            requests = as.data.frame(requests),
            selection = if (!is.null(files)) files$selection() else NULL,
            candidates = candidates,
            observed_at = as.double(Sys.time()),
            configuration = config,
            runtime = R.version.string,
            package = as.character(utils::packageVersion("epwshiftr")),
            implementation = do.call(
                state__hash,
                lapply(impl_names, function(nm) body(get(nm, envir = ns))),
                quote = TRUE
            )
        )
    )
    run_id
}
# }}}

# Persist immutable run inputs (EsgResultFile snapshot + requests RDS) and
# register the run in subset_runs so EsgStore$resume_subset() can restart it.
# opendap__save_run {{{
opendap__save_run <- function(
    store,
    conn,
    dest,
    requests,
    files,
    candidates,
    config,
    directory_complete
) {
    subsets_dir <- file.path(dest, "subsets")
    dir.create(subsets_dir, recursive = TRUE, showWarnings = FALSE)
    files_path <- NA_character_
    files_sha256 <- NA_character_
    if (!is.null(files)) {
        tmp_files <- tempfile(
            ".epw-files-",
            tmpdir = subsets_dir,
            fileext = ".json"
        )
        on.exit(if (file.exists(tmp_files)) unlink(tmp_files), add = TRUE)
        files$save(tmp_files, pretty = FALSE)
        files_sha256 <- checksum_file(tmp_files)
        files_path <- file.path(
            subsets_dir,
            paste0("files-", files_sha256, ".json")
        )
        if (!file.exists(files_path)) {
            if (!file.rename(tmp_files, files_path)) {
                stop(
                    "Could not publish subset File catalog snapshot.",
                    call. = FALSE
                )
            }
        } else {
            unlink(tmp_files)
        }
        stopifnot(opendap__file_verified(files_path, files_sha256))
    }
    req_df <- as.data.frame(requests)
    req_sha <- checksum_bytes(serialize(req_df, NULL, version = 3L), "sha256")
    requests_path <- file.path(
        subsets_dir,
        paste0("requests-", req_sha, ".rds")
    )
    if (!store__extract_cache_available(requests_path)) {
        store__extract_cache_write(requests_path, req_df)
    }
    requests_sha256 <- checksum_file(requests_path)
    run_id <- subset_store__record_run(
        dest,
        req_df,
        files,
        candidates,
        config
    )
    config_json <- as.character(jsonlite::toJSON(
        config,
        auto_unbox = TRUE,
        null = "null"
    ))
    dir_complete <- if (length(directory_complete) == 1L) {
        as.logical(directory_complete)
    } else {
        NA
    }
    run_row <- data.frame(
        run_id = run_id,
        observed_at = as.double(Sys.time()),
        files_path = files_path,
        files_sha256 = files_sha256,
        requests_path = requests_path,
        requests_sha256 = requests_sha256,
        config_json = config_json,
        status = "running",
        complete = FALSE,
        directory_complete = dir_complete,
        stringsAsFactors = FALSE
    )
    store_catalog__replace_rows_tx(
        conn,
        list(list(
            table = "subset_runs",
            column = "run_id",
            keys = run_id,
            rows = run_row
        )),
        store = store
    )
    run_id
}
# }}}

# Update a subset_runs row status and completion flags transactionally.
# opendap__update_run_status {{{
opendap__update_run_status <- function(
    conn,
    run_id,
    status,
    complete,
    directory_complete
) {
    dir_literal <- if (
        length(directory_complete) == 1L && !is.na(directory_complete)
    ) {
        ddb_literal(conn, isTRUE(directory_complete))
    } else {
        "NULL"
    }
    store_catalog__with_tx(conn, {
        ddb_exec(
            conn,
            sprintf(
                paste(
                    "UPDATE subset_runs SET observed_at = %s,",
                    "status = %s, complete = %s, directory_complete = %s",
                    "WHERE run_id = %s"
                ),
                ddb_literal(conn, as.double(Sys.time())),
                ddb_literal(conn, status),
                ddb_literal(conn, isTRUE(complete)),
                dir_literal,
                ddb_literal(conn, run_id)
            )
        )
    })
    invisible(NULL)
}
# }}}

# Upsert CMIP6 DRS source metadata and HTTP download provenance for subset
# source keys while preserving existing non-empty fields on incremental runs.
# subset_store__record_sources {{{
subset_store__record_sources <- function(conn, sources, store = NULL) {
    if (is.null(sources) || !nrow(sources)) {
        return(invisible(NULL))
    }
    subset_store__ensure_table(conn, "subset_sources")
    cols <- c(
        "source_key",
        "logical_id",
        "source_id",
        "experiment_id",
        "variant_label",
        "grid_label",
        "table_id",
        "frequency",
        "variable_id",
        "activity_id",
        "institution_id",
        "version",
        "filename",
        "datetime_start",
        "datetime_end",
        "url_download",
        "acquisition_method",
        "dataset_id",
        "instance_id",
        "tracking_id",
        "calendar"
    )
    dt <- data.table::as.data.table(data.table::copy(sources))
    for (col in cols) {
        if (!col %in% names(dt)) {
            data.table::set(dt, j = col, value = NA_character_)
        } else {
            data.table::set(dt, j = col, value = as.character(dt[[col]]))
        }
    }
    dt <- unique(dt[, cols, with = FALSE], by = "source_key")
    dt <- dt[!is.na(dt$source_key) & nzchar(dt$source_key)]
    if (!nrow(dt)) {
        return(invisible(NULL))
    }
    existing <- subset_store__read_sources(conn, dt$source_key)
    if (nrow(existing)) {
        pos <- collapse::fmatch(dt$source_key, existing$source_key)
        matched <- collapse::whichNA(pos, invert = TRUE)
        if (length(matched)) {
            for (col in setdiff(cols, "source_key")) {
                inc_val <- dt[[col]][matched]
                old_val <- existing[[col]][pos[matched]]
                fill <- (is.na(inc_val) | !nzchar(inc_val)) &
                    !is.na(old_val) &
                    nzchar(old_val)
                if (any(fill)) {
                    data.table::set(
                        dt,
                        i = matched[fill],
                        j = col,
                        value = old_val[fill]
                    )
                }
            }
        }
    }
    store_catalog__replace_rows_tx(
        conn,
        list(list(
            table = "subset_sources",
            column = "source_key",
            keys = dt$source_key,
            rows = as.data.frame(dt, stringsAsFactors = FALSE)
        )),
        store = store
    )
    invisible(NULL)
}
# }}}

# Read subset_sources DRS metadata rows safely, returning an empty typed
# data.table when reading older stores that predate subset_sources.
# subset_store__read_sources {{{
subset_store__read_sources <- function(conn, source_keys = NULL) {
    empty <- data.table::data.table(
        source_key = character(),
        logical_id = character(),
        source_id = character(),
        experiment_id = character(),
        variant_label = character(),
        grid_label = character(),
        table_id = character(),
        frequency = character(),
        variable_id = character(),
        activity_id = character(),
        institution_id = character(),
        version = character(),
        filename = character(),
        datetime_start = character(),
        datetime_end = character(),
        url_download = character(),
        acquisition_method = character(),
        dataset_id = character(),
        instance_id = character(),
        tracking_id = character(),
        calendar = character()
    )
    if (!"subset_sources" %in% ddb_list_tables(conn)) {
        return(empty)
    }
    normalize_out <- function(dt) {
        if (!nrow(dt)) {
            return(empty)
        }
        missing_cols <- setdiff(names(empty), names(dt))
        if (length(missing_cols)) {
            dt <- data.table::copy(dt)
            for (col in missing_cols) {
                data.table::set(
                    dt,
                    j = col,
                    value = rep(NA_character_, nrow(dt))
                )
            }
        }
        dt
    }
    if (is.null(source_keys)) {
        out <- data.table::as.data.table(
            ddb_query(conn, "SELECT * FROM subset_sources")
        )
        return(normalize_out(out))
    }
    keys <- collapse::funique(
        collapse::na_rm(as.character(source_keys)),
        sort = FALSE
    )
    if (!length(keys)) {
        return(empty)
    }
    out <- store_catalog__read_in(conn, "subset_sources", "source_key", keys)
    normalize_out(out)
}
# }}}

# vim: fdm=marker :
