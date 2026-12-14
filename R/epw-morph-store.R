#' @include store.R state-primitives.R store-catalog.R utils.R
NULL

# Store-backed persistence, DuckDB table repository, Parquet chunk reader,
# and result/process-data manifest helpers for EpwMorpher.

# Identity, clock, JSON, and path helpers {{{

# Vectorize canonical SHA-256 hashing across equal-length or scalar arguments.
# morph_store__hash_rows {{{
morph_store__hash_rows <- function(...) {
    args <- list(...)
    n <- max(vapply(args, length, integer(1L)), 0L)
    if (!n) {
        return(character())
    }
    args <- lapply(args, function(x) {
        if (length(x) == n) {
            return(x)
        }
        if (length(x) == 1L) {
            return(rep(x, n))
        }
        cli::cli_abort(
            "Cannot recycle morphing hash input of length {length(x)} to {n}."
        )
    })
    vapply(
        seq_len(n),
        function(i) {
            do.call(state__hash, lapply(args, `[[`, i))
        },
        character(1L)
    )
}
# }}}

# Serialize a morphing value or epw_morph_recipe into deterministic JSON.
# morpher__json {{{
morpher__json <- function(x) {
    if (inherits(x, "epw_morph_recipe")) {
        rules <- data.table::copy(x$rules)
        for (col in intersect(
            c("required_variables", "optional_variables", "method_choices"),
            names(rules)
        )) {
            rules[[col]] <- vapply(
                rules[[col]],
                paste,
                character(1L),
                collapse = ","
            )
        }
        x <- list(
            name = x$name,
            backend = x$backend,
            profile = x$profile,
            options = unclass(x$options),
            # Named atomic vectors become JSON arrays and lose their step
            # identity. A named list deliberately serializes as an object so
            # queued and resumed jobs retain every method override.
            methods = as.list(x$methods),
            rules = as.data.frame(rules),
            recipe_spec = x$recipe_spec,
            recipe_version = x$recipe_version,
            policy = x$policy,
            components = x$components
        )
    }
    # Preserve full double precision (`digits = NA`) so small tolerances such as
    # `sqrt(.Machine$double.eps)` survive DuckDB recipe_json round-trips without
    # truncating to 0 and perturbing cross-entrypoint `product_id` hashes.
    jsonlite::toJSON(x, auto_unbox = TRUE, null = "null", digits = NA)
}
# }}}

# Decode a JSON integer array stored in manifest metadata.
# morpher__json_int_vector {{{
morpher__json_int_vector <- function(x) {
    as.integer(jsonlite::fromJSON(x))
}
# }}}

# Sanitize metadata tokens for filesystem-safe partition and output filenames.
# morpher__safe_path {{{
morpher__safe_path <- function(x) {
    x <- as.character(x)
    x[is.na(x) | !nzchar(x)] <- "unknown"
    gsub("[^A-Za-z0-9_.=-]+", "-", x)
}
# }}}

# Extract the backing file path from an internal EpwFile instance.
# morph_store__epw_path {{{
morph_store__epw_path <- function(epw) {
    path <- tryCatch(epw$path(), error = function(e) NULL)
    if (
        is.null(path) ||
            !length(path) ||
            is.na(path[[1L]]) ||
            !nzchar(path[[1L]])
    ) {
        cli::cli_abort(
            "An internal EPW object used by {.cls EpwMorpher} must have a file path."
        )
    }
    path[[1L]]
}
# }}}

# Resolve an EPW output directory and fail before any filesystem writes when
# the manifest cannot safely store the path relative to the EsgStore root.
# morph_store__epw_output_root {{{
morph_store__epw_output_root <- function(dir, store_path) {
    root <- store_abs_path(dir, root = store_path)
    tryCatch(
        {
            store_rel_path(root, root = store_path)
            root
        },
        error = function(e) {
            cli::cli_abort(c(
                "EPW output directory must be inside the epwshiftr store root.",
                "x" = "Requested directory: {.path {root}}",
                "i" = "Use a store under your desired output root, or pass a store-relative `dir` such as {.val outputs/future-epw}."
            ))
        }
    )
}
# }}}

# Build the store-internal Parquet path for one morphed case or sequence member.
# morph_store__result_path {{{
morph_store__result_path <- function(
    store_path,
    morph_id,
    case_id,
    output_type = "representative_year",
    sequence_id = NA_character_,
    weather_year = NA_integer_
) {
    root <- file.path(
        store_path,
        "outputs",
        "epw-morph",
        morph_id
    )
    if (identical(output_type, "representative_year")) {
        return(file.path(
            root,
            sprintf(
                "case=%s.parquet",
                morpher__safe_path(case_id)
            )
        ))
    }
    file.path(
        root,
        sprintf("case=%s", morpher__safe_path(case_id)),
        sprintf("sequence=%s", morpher__safe_path(sequence_id)),
        sprintf("year=%d.parquet", as.integer(weather_year))
    )
}
# }}}

# }}}

# DuckDB table primitives & keyed morph repository {{{

# Delete current diagnostics for exactly one morphing case via keyed SQL so
# other plans and cases keep their diagnostic evidence without a full scan.
# morph_store__delete_case_diagnostics {{{
morph_store__delete_case_diagnostics <- function(store, morph_id, case_id) {
    conn <- store__conn(store)
    morph_id <- state__chr1(morph_id)
    case_id <- state__chr1(case_id)
    if (is.na(morph_id) || is.na(case_id)) {
        return(invisible(NULL))
    }
    ddb_exec(
        conn,
        sprintf(
            "DELETE FROM %s WHERE %s = %s AND %s = %s",
            ddb_ident(conn, "epw_morph_diagnostic"),
            ddb_ident(conn, "morph_id"),
            ddb_literal(conn, morph_id),
            ddb_ident(conn, "case_id"),
            ddb_literal(conn, case_id)
        )
    )
    invisible(NULL)
}
# }}}

# Recover every extraction plan contributing to a climate summary. Current
# summaries use the normalized lineage table, while legacy summaries retain
# their source plan IDs directly on each statistic row.
# morpher__summary_plan_ids {{{
morpher__summary_plan_ids <- function(store, summary) {
    summary <- data.table::as.data.table(data.table::copy(summary))
    if (!nrow(summary) || !"summary_id" %in% names(summary)) {
        return(character())
    }

    summary_ids <- state__chr_nonempty(unique(summary$summary_id))
    if (length(summary_ids)) {
        lineage <- store_catalog__read_in(
            store__conn(store),
            "epw_climate_summary_plan",
            "summary_id",
            summary_ids
        )
        if (nrow(lineage)) {
            plan_ids <- state__chr_nonempty(unique(lineage[["plan_id"]]))
            if (length(plan_ids)) {
                return(sort(plan_ids))
            }
        }
    }

    if (!"plan_id" %in% names(summary)) {
        return(character())
    }
    sort(state__chr_nonempty(unique(summary$plan_id)))
}
# }}}

# Read rows from a morph manifest table using keyed SQL pushdown when morph_id
# is supplied, optionally normalizing result/output manifest defaults.
# morph_store__read_morph_rows {{{
morph_store__read_morph_rows <- function(
    store,
    table,
    morph_id = NULL,
    normalize = FALSE
) {
    rows <- if (is.null(morph_id)) {
        store__read_table(store, table)
    } else {
        store_catalog__read_in(
            store__conn(store),
            table,
            "morph_id",
            morph_id
        )
    }
    if (isTRUE(normalize)) {
        rows <- morph_store__normalize_result_manifest(rows)
        if (identical(table, "epw_output")) {
            rows <- morph_store__normalize_output_qa(rows)
        }
    }
    rows[]
}
# }}}

# Read rows from a keyed climate or baseline summary table with optional SQL
# stat filter pushdown.
# morph_store__read_stat_rows {{{
morph_store__read_stat_rows <- function(store, table, id_col, id, stat = NULL) {
    conn <- store__conn(store)
    extra_where <- NULL
    if (!is.null(stat)) {
        target_stat <- collapse::funique(as.character(stat), sort = FALSE)
        if (!length(target_stat)) {
            return(store_catalog__read_in(
                conn,
                table,
                id_col,
                character()
            ))
        }
        extra_where <- sprintf(
            "%s IN (%s)",
            ddb_ident(conn, "stat"),
            paste(ddb_literal(conn, target_stat), collapse = ",")
        )
    }
    store_catalog__read_in(
        conn,
        table,
        id_col,
        id,
        extra_where = extra_where
    )[]
}
# }}}

# Read rows for one climate summary ID with optional SQL stat filter pushdown.
# morph_store__summary_rows {{{
morph_store__summary_rows <- function(store, summary_id, stat = NULL) {
    morph_store__read_stat_rows(
        store,
        "epw_climate_summary",
        "summary_id",
        summary_id,
        stat = stat
    )
}
# }}}

# Read rows for one baseline summary ID with optional SQL stat filter pushdown.
# morph_store__baseline_rows {{{
morph_store__baseline_rows <- function(store, baseline_id, stat = NULL) {
    morph_store__read_stat_rows(
        store,
        "epw_baseline_summary",
        "baseline_id",
        baseline_id,
        stat = stat
    )
}
# }}}

# Read monthly mean rows for one summary or baseline ID and abort if empty.
# morph_store__read_summary_mean {{{
morph_store__read_summary_mean <- function(
    store,
    table,
    id_col,
    id,
    label,
    id_label
) {
    rows <- morph_store__read_stat_rows(
        store,
        table,
        id_col,
        id,
        stat = "mean"
    )
    if (!nrow(rows)) {
        cli::cli_abort(
            "No {label} rows were found for {id_label} {.val {id}}."
        )
    }
    rows[]
}
# }}}

# Fetch a single morphing plan row by morph_id, aborting when absent.
# morph_store__get_plan {{{
morph_store__get_plan <- function(store, morph_id) {
    plan <- morph_store__read_morph_rows(store, "epw_morph_plan", morph_id)
    if (!nrow(plan)) {
        cli::cli_abort(
            "Morphing plan ID {.val {morph_id}} was not found."
        )
    }
    plan[1L]
}
# }}}

# Return the observed-reference summary ID registered for one morph plan.
# morph_store__observed_summary_id {{{
morph_store__observed_summary_id <- function(store, morph_id) {
    rows <- morph_store__read_morph_rows(
        store,
        "epw_morph_observed_reference",
        morph_id
    )
    if (!nrow(rows)) {
        return(NULL)
    }
    state__nonempty_chr1(rows$observed_summary_id[[1L]], default = NULL)
}
# }}}

# Read extraction result file paths for a set of plan IDs in (plan_id, year)
# order using chunked keyed DuckDB queries.
# morph_store__extraction_rows {{{
morph_store__extraction_rows <- function(store, plan_id) {
    conn <- store__conn(store)
    ids <- collapse::funique(as.character(plan_id), sort = FALSE)
    ids <- collapse::na_rm(ids)
    n <- length(ids)
    if (!n) {
        return(data.table::data.table(
            plan_id = character(),
            output_path = character()
        ))
    }
    q_table <- ddb_ident(conn, "extraction_result")
    q_plan <- ddb_ident(conn, "plan_id")
    chunk_size <- 2000L
    if (n <= chunk_size) {
        sql <- sprintf(
            paste(
                "SELECT DISTINCT plan_id, output_path",
                "FROM %s",
                "WHERE %s IN (%s)",
                "ORDER BY plan_id, output_path"
            ),
            q_table,
            q_plan,
            paste(ddb_literal(conn, ids), collapse = ",")
        )
        return(data.table::as.data.table(ddb_query(conn, sql)))
    }
    starts <- seq.int(1L, n, by = chunk_size)
    parts <- lapply(starts, function(s) {
        e <- min(s + chunk_size - 1L, n)
        sql <- sprintf(
            paste(
                "SELECT DISTINCT plan_id, output_path",
                "FROM %s",
                "WHERE %s IN (%s)"
            ),
            q_table,
            q_plan,
            paste(ddb_literal(conn, ids[s:e]), collapse = ",")
        )
        data.table::as.data.table(ddb_query(conn, sql))
    })
    out <- unique(
        data.table::rbindlist(parts, use.names = TRUE),
        by = c("plan_id", "output_path")
    )
    if (nrow(out)) {
        data.table::setorderv(out, c("plan_id", "output_path"), na.last = TRUE)
    }
    out[]
}
# }}}

# Read deduplicated file_catalog metadata columns for the referenced file keys.
# morph_store__file_catalog_metadata {{{
morph_store__file_catalog_metadata <- function(store, file_keys) {
    catalog <- store_catalog__read_in(
        store__conn(store),
        "file_catalog",
        "file_key",
        file_keys
    )
    catalog_cols <- intersect(
        c(
            "file_key",
            "activity_id",
            "institution_id",
            "variable_long_name"
        ),
        names(catalog)
    )
    if (!"file_key" %in% catalog_cols) {
        return(NULL)
    }
    data.table::copy(collapse::funique(collapse::ss(
        catalog,
        j = catalog_cols,
        check = FALSE
    )))
}
# }}}

# Query plan, result, and output counts for one baseline EPW in EpwMorpher$print().
# morph_store__print_counts {{{
morph_store__print_counts <- function(store, epw_id) {
    conn <- store__conn(store)
    has_epw <- !is.null(epw_id) && !is.na(epw_id) && nzchar(epw_id)
    if (!isTRUE(has_epw)) {
        return(list(
            plans = 0L,
            results = 0L,
            outputs = 0L,
            statuses = data.frame(
                status = character(),
                n = integer()
            )
        ))
    }
    epw_lit <- ddb_literal(conn, epw_id)
    summary_row <- ddb_query(
        conn,
        sprintf(
            paste(
                "SELECT",
                "(SELECT COUNT(*) FROM epw_morph_plan WHERE epw_id = %s) AS plans,",
                "(SELECT COUNT(*) FROM epw_morph_result WHERE morph_id IN (SELECT morph_id FROM epw_morph_plan WHERE epw_id = %s)) AS results,",
                "(SELECT COUNT(*) FROM epw_output WHERE morph_id IN (SELECT morph_id FROM epw_morph_plan WHERE epw_id = %s)) AS outputs"
            ),
            epw_lit,
            epw_lit,
            epw_lit
        )
    )
    statuses <- ddb_query(
        conn,
        sprintf(
            "SELECT status, COUNT(*) AS n FROM epw_morph_plan WHERE epw_id = %s GROUP BY status ORDER BY status",
            epw_lit
        )
    )
    list(
        plans = as.integer(summary_row$plans[[1L]]),
        results = as.integer(summary_row$results[[1L]]),
        outputs = as.integer(summary_row$outputs[[1L]]),
        statuses = statuses
    )
}
# }}}

# }}}

# Single chunked Parquet reader & writer {{{

# Read one Parquet file via the store's DuckDB connection.
# morph_store__parquet_read {{{
morph_store__parquet_read <- function(store, path) {
    conn <- store__conn(store)
    data.table::as.data.table(ddb_query(
        conn,
        sprintf(
            "SELECT * FROM read_parquet(%s)",
            ddb_literal(conn, path)
        )
    ))
}
# }}}

# Format a character vector of file paths as a DuckDB SQL list literal.
# morph_store__parquet_sql_list {{{
morph_store__parquet_sql_list <- function(conn, paths) {
    sprintf("[%s]", paste(ddb_literal(conn, paths), collapse = ", "))
}
# }}}

# Inspect Parquet column schemas across many files using metadata footers only.
# morph_store__parquet_schema {{{
morph_store__parquet_schema <- function(conn, paths, chunk_size = 1000L) {
    paths <- collapse::funique(as.character(paths), sort = FALSE)
    if (!length(paths)) {
        return(data.table::data.table(
            file_name = character(),
            name = character()
        ))
    }
    chunks <- split(
        paths,
        ceiling(seq_along(paths) / as.integer(chunk_size))
    )
    parts <- lapply(chunks, function(chunk) {
        data.table::as.data.table(ddb_query(
            conn,
            sprintf(
                "SELECT file_name, name FROM parquet_schema(%s)",
                morph_store__parquet_sql_list(conn, chunk)
            )
        ))
    })
    data.table::rbindlist(parts, use.names = TRUE, fill = TRUE)
}
# }}}

# Build a DuckDB SQL expression matching morpher__resolve_calendar_columns()
# precedence across modern and legacy extraction Parquet schemas.
# morph_store__parquet_calendar_sql {{{
morph_store__parquet_calendar_sql <- function(
    cols,
    field = c("year", "month")
) {
    field <- match.arg(field)
    canonical <- paste0("cf_", field)
    terms <- character()
    if (canonical %in% cols) {
        terms <- c(terms, sprintf("CAST(%s AS INTEGER)", canonical))
    }
    if (field %in% cols) {
        terms <- c(terms, sprintf("CAST(%s AS INTEGER)", field))
    }
    if ("time" %in% cols) {
        terms <- c(
            terms,
            sprintf(
                "CAST(EXTRACT(%s FROM TRY_CAST(time AS TIMESTAMP)) AS INTEGER)",
                field
            )
        )
    }
    if (!length(terms)) {
        return(NULL)
    }
    if (length(terms) == 1L) {
        return(terms[[1L]])
    }
    sprintf("COALESCE(%s)", paste(terms, collapse = ", "))
}
# }}}

# Execute a chunked DuckDB read_parquet(..., union_by_name = true) query across
# many Parquet files with optional year predicate pushdown and custom SELECT
# clause construction, delegating chunk execution to store_parquet__read_chunks().
# morph_store__parquet_read_chunks {{{
morph_store__parquet_read_chunks <- function(
    conn,
    paths,
    select_builder = function(cols) "*",
    years = NULL,
    schema = NULL,
    filename_col = NULL,
    distinct_combine = FALSE,
    chunk_size = 1000L
) {
    unique_paths <- collapse::funique(as.character(paths), sort = FALSE)
    if (!length(unique_paths)) {
        return(data.table::data.table())
    }
    filter_years <- NULL
    if (!is.null(years)) {
        filter_years <- collapse::funique(
            collapse::na_rm(as.integer(years)),
            sort = FALSE
        )
    }
    need_schema <- !is.null(schema) ||
        (!is.null(years) && length(filter_years) > 0L)
    if (isTRUE(need_schema) && is.null(schema)) {
        schema <- morph_store__parquet_schema(
            conn,
            unique_paths,
            chunk_size = chunk_size
        )
    }
    cols_by_file <- if (!is.null(schema)) {
        split(schema[["name"]], schema[["file_name"]])
    } else {
        NULL
    }
    chunk_cols_fn <- function(chunk) {
        if (is.null(cols_by_file)) {
            return(character())
        }
        raw_cols <- unlist(cols_by_file[chunk], use.names = FALSE)
        if (length(raw_cols)) {
            collapse::funique(as.character(raw_cols), sort = FALSE)
        } else {
            character()
        }
    }
    select_fn <- function(chunk) {
        select_builder(chunk_cols_fn(chunk))
    }
    where_arg <- if (is.null(years)) {
        NULL
    } else if (!length(filter_years)) {
        "FALSE"
    } else {
        years_sql_list <- paste(filter_years, collapse = ", ")
        function(chunk) {
            year_sql <- morph_store__parquet_calendar_sql(
                chunk_cols_fn(chunk),
                "year"
            )
            if (is.null(year_sql)) {
                return(NULL)
            }
            sprintf("%s IN (%s)", year_sql, years_sql_list)
        }
    }
    combined <- store_parquet__read_chunks(
        conn = conn,
        paths = unique_paths,
        where = where_arg,
        chunk_size = chunk_size,
        include_source_file = !is.null(filename_col),
        source_file_col = if (is.null(filename_col)) {
            "__source_file"
        } else {
            filename_col
        },
        union_by_name = TRUE,
        select_sql = select_fn
    )
    if (
        isTRUE(distinct_combine) &&
            length(unique_paths) > as.integer(chunk_size)
    ) {
        combined <- collapse::funique(combined, sort = FALSE)
    }
    combined
}
# }}}

# Read many extraction Parquet files through DuckDB's multi-file reader with
# optional SQL year predicate pushdown, preserving plan_id lineage per file.
# morph_store__parquet_read_many {{{
morph_store__parquet_read_many <- function(
    store,
    paths,
    plan_ids = NULL,
    years = NULL,
    chunk_size = 1000L
) {
    paths <- as.character(paths)
    if (!length(paths)) {
        return(data.table::data.table())
    }
    conn <- store__conn(store)
    file_col <- "__epwshiftr_file__"
    use_filename <- !is.null(plan_ids)
    dt <- morph_store__parquet_read_chunks(
        conn = conn,
        paths = paths,
        select_builder = function(cols) "*",
        years = years,
        filename_col = if (isTRUE(use_filename)) file_col else NULL,
        chunk_size = chunk_size
    )
    if (isTRUE(use_filename)) {
        plan_ids <- as.character(plan_ids)
        if (!anyDuplicated(paths)) {
            mapped <- if (nrow(dt)) {
                plan_ids[collapse::fmatch(dt[[file_col]], paths)]
            } else {
                character()
            }
            data.table::set(dt, j = "plan_id", value = mapped)
            if (file_col %in% names(dt)) {
                data.table::set(dt, j = file_col, value = NULL)
            }
        } else {
            if ("plan_id" %in% names(dt)) {
                data.table::set(dt, j = "plan_id", value = NULL)
            }
            map_dt <- unique(data.table::data.table(
                `__epwshiftr_file__` = paths,
                plan_id = plan_ids
            ))
            dt <- dt[
                map_dt,
                on = file_col,
                nomatch = 0L,
                allow.cartesian = TRUE
            ]
            if (file_col %in% names(dt)) {
                data.table::set(dt, j = file_col, value = NULL)
            }
        }
    }
    dt[]
}
# }}}

# Read and combine extracted Parquet files for one set of plan IDs.
# morph_store__read_extraction_parquet {{{
morph_store__read_extraction_parquet <- function(
    store,
    plan_id,
    empty_message,
    ensure_units = FALSE,
    years = NULL
) {
    result <- morph_store__extraction_rows(store, plan_id)
    if (!nrow(result)) {
        cli::cli_abort(empty_message)
    }
    paths <- vapply(
        result$output_path,
        store_abs_path,
        character(1L),
        root = store$path
    )
    dt <- morph_store__parquet_read_many(
        store,
        paths = paths,
        plan_ids = result$plan_id,
        years = years
    )
    if (isTRUE(ensure_units) && !"units" %in% names(dt)) {
        data.table::set(
            dt,
            j = "units",
            value = rep.int(NA_character_, nrow(dt))
        )
    }
    dt[]
}
# }}}

# Validate extraction Parquet schemas from metadata footers and extract distinct
# (variable_id, year, month) tuples through the shared chunked Parquet reader;
# fall back per file only if any file is unreadable so each corrupt plan still
# reports its exact diagnostic.
# morph_store__inspect_extraction_parquet {{{
morph_store__inspect_extraction_parquet <- function(
    store,
    result,
    target_years,
    required_cols = c("time", "variable_id", "value")
) {
    result <- unique(
        data.table::as.data.table(result),
        by = c("plan_id", "output_path")
    )
    paths <- vapply(
        result$output_path,
        store_abs_path,
        character(1L),
        root = store$path
    )
    conn <- store__conn(store)
    schema <- tryCatch(
        morph_store__parquet_schema(conn, paths),
        error = function(e) e
    )
    diagnostics <- vector("list", nrow(result))
    diag_count <- 0L
    climate <- NULL
    if (!inherits(schema, "error")) {
        cols_by_file <- split(schema[["name"]], schema[["file_name"]])
        valid_mask <- logical(nrow(result))
        for (i in seq_len(nrow(result))) {
            file_cols <- cols_by_file[[paths[[i]]]]
            if (is.null(file_cols) || !all(required_cols %in% file_cols)) {
                diag_count <- diag_count + 1L
                diagnostics[[diag_count]] <- morpher__diagnostic(
                    stage = "extraction",
                    severity = "error",
                    code = "invalid_extraction_schema",
                    message = "Extraction result is missing required columns.",
                    plan_id = result$plan_id[[i]],
                    action = "Re-run extraction with the current package version."
                )
            } else {
                valid_mask[[i]] <- TRUE
            }
        }
        if (!any(valid_mask)) {
            return(list(
                climate = NULL,
                diagnostics = diagnostics[seq_len(diag_count)],
                stop = TRUE
            ))
        }
        valid_paths <- collapse::funique(paths[valid_mask], sort = FALSE)
        climate <- tryCatch(
            morph_store__parquet_read_chunks(
                conn = conn,
                paths = valid_paths,
                select_builder = function(chunk_cols) {
                    sprintf(
                        "DISTINCT variable_id, %s AS year, %s AS month",
                        morph_store__parquet_calendar_sql(chunk_cols, "year"),
                        morph_store__parquet_calendar_sql(chunk_cols, "month")
                    )
                },
                years = target_years,
                schema = schema,
                distinct_combine = TRUE
            ),
            error = function(e) e
        )
    }
    if (is.null(climate) || inherits(climate, "error")) {
        diagnostics <- vector("list", nrow(result))
        diag_count <- 0L
        pieces <- vector("list", nrow(result))
        piece_count <- 0L
        for (i in seq_len(nrow(result))) {
            dt <- tryCatch(
                morph_store__parquet_read(store, paths[[i]]),
                error = function(e) e
            )
            if (inherits(dt, "error")) {
                diag_count <- diag_count + 1L
                diagnostics[[diag_count]] <- morpher__diagnostic(
                    stage = "extraction",
                    severity = "error",
                    code = "parquet_unreadable",
                    message = sprintf(
                        "Extraction result cannot be read: %s.",
                        conditionMessage(dt)
                    ),
                    plan_id = result$plan_id[[i]],
                    action = "Re-run extraction for this plan."
                )
                next
            }
            if (!all(required_cols %in% names(dt))) {
                diag_count <- diag_count + 1L
                diagnostics[[diag_count]] <- morpher__diagnostic(
                    stage = "extraction",
                    severity = "error",
                    code = "invalid_extraction_schema",
                    message = "Extraction result is missing required columns.",
                    plan_id = result$plan_id[[i]],
                    action = "Re-run extraction with the current package version."
                )
                next
            }
            data.table::set(dt, j = "plan_id", value = result$plan_id[[i]])
            piece_count <- piece_count + 1L
            pieces[[piece_count]] <- dt
        }
        if (!piece_count) {
            return(list(
                climate = NULL,
                diagnostics = diagnostics[seq_len(diag_count)],
                stop = TRUE
            ))
        }
        climate <- data.table::rbindlist(
            pieces[seq_len(piece_count)],
            use.names = TRUE,
            fill = TRUE
        )
        climate <- morpher__resolve_calendar_columns(climate, month = TRUE)
    }
    list(
        climate = climate,
        diagnostics = diagnostics[seq_len(diag_count)],
        stop = FALSE
    )
}
# }}}

# Persist a morphed member table via the store's atomic DuckDB Parquet writer.
# morpher__parquet_write {{{
morpher__parquet_write <- function(store, dt, path) {
    if (!inherits(store, "EsgStore")) {
        cli::cli_abort("`store` must be an {.cls EsgStore} object.")
    }
    store__write_parquet(store, dt = dt, path = path, overwrite = TRUE)
}
# }}}

# }}}

# Morph entity persistence & manifest lifecycle {{{

# Copy a baseline EPW into the store, register its source artifact, and upsert
# its epw_source catalog row.
# morph_store__register_epw {{{
morph_store__register_epw <- function(
    store,
    epw,
    site_id = NULL,
    label = NULL
) {
    if (inherits(epw, "EpwFile") || epw_file_is_external(epw)) {
        # Normalize every object input at the engine boundary; external
        # Epw implementations never leak into morphing internals.
        epw_obj <- epw_file_coerce(epw)
        epw_path <- morph_store__epw_path(epw_obj)
    } else {
        checkmate::assert_string(epw, min.chars = 1L)
        checkmate::assert_file_exists(epw)
        epw_path <- epw
        epw_obj <- epw_file_read(epw_path)
    }
    checksum <- store_hash_file(epw_path, "sha256")
    epw_id <- state__hash("epw", checksum, site_id, label)
    target_dir <- file.path(store$path, "sources", "epw")
    dir.create(target_dir, recursive = TRUE, showWarnings = FALSE)
    target <- file.path(
        target_dir,
        sprintf("%s-%s", substr(epw_id, 1L, 12L), basename(epw_path))
    )
    if (!file.exists(target)) {
        ok <- file.copy(epw_path, target, overwrite = TRUE)
        if (!isTRUE(ok)) {
            cli::cli_abort("Failed to copy baseline EPW into the store.")
        }
    }
    artifact_id <- store$register_artifact(
        kind = "source",
        path = target,
        role = "source",
        project = "CMIP6",
        checksum = checksum,
        checksum_type = "sha256",
        metadata = list(site_id = site_id, label = label)
    )
    now <- state__now_utc()
    row <- data.frame(
        epw_id = epw_id,
        artifact_id = artifact_id,
        label = state__chr1(label),
        site_id = state__chr1(site_id),
        path = store_rel_path(target, root = store$path),
        checksum = checksum,
        created_at = now,
        updated_at = now,
        stringsAsFactors = FALSE
    )
    store__replace_rows(store, "epw_source", row, "epw_id")
    list(epw_id = epw_id, epw = epw_file_read(target))
}
# }}}

# Replace persisted climate summary rows and their extraction-plan lineage.
# morph_store__save_climate_summary {{{
morph_store__save_climate_summary <- function(
    store,
    summary_id,
    rows,
    lineage
) {
    store__delete_by_key(
        store,
        "epw_climate_summary",
        "summary_id",
        summary_id
    )
    store__delete_by_key(
        store,
        "epw_climate_summary_plan",
        "summary_id",
        summary_id
    )
    store__replace_rows(store, "epw_climate_summary", rows, "summary_row_id")
    if (nrow(lineage)) {
        store__replace_rows(
            store,
            "epw_climate_summary_plan",
            lineage,
            "summary_plan_id"
        )
    }
    invisible(rows)
}
# }}}

# Replace persisted baseline EPW summary rows for one baseline_id.
# morph_store__save_baseline_summary {{{
morph_store__save_baseline_summary <- function(store, baseline_id, rows) {
    store__delete_by_key(
        store,
        "epw_baseline_summary",
        "baseline_id",
        baseline_id
    )
    store__replace_rows(
        store,
        "epw_baseline_summary",
        rows,
        "baseline_row_id"
    )
    invisible(rows)
}
# }}}

# Persist a morphing plan, its monthly factor rows, and any observed-reference
# link for morph_id.
# morph_store__save_plan {{{
morph_store__save_plan <- function(
    store,
    morph_id,
    plan,
    factors,
    observed_summary_id = NULL
) {
    store__delete_by_key(store, "epw_morph_factor", "morph_id", morph_id)
    store__delete_by_key(
        store,
        "epw_morph_observed_reference",
        "morph_id",
        morph_id
    )
    store__replace_rows(store, "epw_morph_plan", plan, "morph_id")
    store__replace_rows(store, "epw_morph_factor", factors, "factor_id")
    if (!is.null(observed_summary_id)) {
        observed_row <- data.table::data.table(
            morph_id = morph_id,
            observed_summary_id = observed_summary_id,
            created_at = state__now_utc()
        )
        store__replace_rows(
            store,
            "epw_morph_observed_reference",
            observed_row,
            "morph_id"
        )
    }
    invisible(plan)
}
# }}}

# Update the status, timestamp, and optional error message on a morphing plan.
# morph_store__set_plan_status {{{
morph_store__set_plan_status <- function(
    store,
    morph_id,
    status,
    error = NA_character_,
    plan = NULL
) {
    if (is.null(plan)) {
        plan <- morph_store__get_plan(store, morph_id)
    } else {
        plan <- data.table::copy(plan)
    }
    plan$status <- status
    plan$updated_at <- state__now_utc()
    plan$last_error <- state__chr1(error)
    store__replace_rows(store, "epw_morph_plan", plan, "morph_id")
    invisible(NULL)
}
# }}}

# Build one normalized case-state row from the scientific identity used by the
# current morphing plan.
# morph_store__case_status_row {{{
morph_store__case_status_row <- function(
    morph_id,
    case,
    status,
    error = NULL
) {
    case <- data.table::as.data.table(case)
    case_id <- case$case_id[[1L]]
    pick <- function(name) {
        if (name %in% names(case)) {
            state__chr1(case[[name]][[1L]])
        } else {
            NA_character_
        }
    }
    data.frame(
        morph_case_id = state__hash(morph_id, case_id),
        morph_id = morph_id,
        case_id = case_id,
        source_id = pick("source_id"),
        experiment_id = pick("experiment_id"),
        variant_label = pick("variant_label"),
        period = pick("period"),
        status = status,
        error_class = if (is.null(error)) {
            NA_character_
        } else {
            class(error)[[1L]]
        },
        last_error = if (is.null(error)) {
            NA_character_
        } else {
            conditionMessage(error)
        },
        updated_at = state__now_utc(),
        stringsAsFactors = FALSE
    )
}
# }}}

# Initialize one durable state row per morphing case. Completed result
# manifests are authoritative during resume; every other case starts as ready
# and is updated independently after its own attempt.
# morph_store__reset_case_statuses {{{
morph_store__reset_case_statuses <- function(
    store,
    morph_id,
    cases,
    complete_cases
) {
    cases <- data.table::as.data.table(data.table::copy(cases))
    n <- nrow(cases)
    rows <- vector("list", n)
    for (i in seq_len(n)) {
        case <- cases[i]
        case_id <- case$case_id[[1L]]
        rows[[i]] <- morph_store__case_status_row(
            morph_id,
            case,
            status = if (case_id %in% complete_cases) "completed" else "ready"
        )
    }
    store__delete_by_key(store, "epw_morph_case", "morph_id", morph_id)
    if (length(rows)) {
        store__replace_rows(
            store,
            "epw_morph_case",
            data.table::rbindlist(rows, use.names = TRUE, fill = TRUE),
            "morph_case_id"
        )
    }
    invisible(NULL)
}
# }}}

# Replace only the selected case row so a failure cannot overwrite the state of
# completed or not-yet-attempted siblings.
# morph_store__set_case_status {{{
morph_store__set_case_status <- function(
    store,
    morph_id,
    case,
    status,
    error = NULL
) {
    row <- morph_store__case_status_row(morph_id, case, status, error = error)
    store__replace_rows(store, "epw_morph_case", row, "morph_case_id")
    invisible(row)
}
# }}}

# Persist deduplicated runtime diagnostics for morphing cases.
# morph_store__persist_case_diagnostics {{{
morph_store__persist_case_diagnostics <- function(store, diagnostics) {
    diagnostics <- morpher__bind_diagnostics(diagnostics)
    if (!nrow(diagnostics)) {
        return(invisible(diagnostics))
    }
    # Components can report the same case-level warning more than once.
    # Its content-derived identity denotes one diagnostic, so retain a
    # single exact row before inserting primary keys. Distinct actions,
    # variables, months and cases remain separate records.
    diagnostics <- unique(diagnostics)
    rows <- data.table::copy(diagnostics)
    data.table::set(
        rows,
        j = "diagnostic_id",
        value = vapply(
            seq_len(nrow(rows)),
            function(i) state__hash(as.list(rows[i])),
            character(1L)
        )
    )
    data.table::setcolorder(
        rows,
        c("diagnostic_id", morpher__diagnostic_columns())
    )
    store__replace_rows(
        store,
        "epw_morph_diagnostic",
        rows,
        "diagnostic_id"
    )
    invisible(diagnostics)
}
# }}}

# Replace persisted result manifest rows for one morphing plan.
# morph_store__save_results {{{
morph_store__save_results <- function(store, morph_id, results) {
    store__delete_by_key(store, "epw_morph_result", "morph_id", morph_id)
    store__replace_rows(store, "epw_morph_result", results, "result_id")
    invisible(results)
}
# }}}

# Replace persisted EPW output manifest rows for one morphing plan.
# morph_store__save_outputs {{{
morph_store__save_outputs <- function(store, morph_id, outputs) {
    store__delete_by_key(store, "epw_output", "morph_id", morph_id)
    store__replace_rows(store, "epw_output", outputs, "output_id")
    invisible(outputs)
}
# }}}

# Persist only backend-owned scientific products, without serializing the EPW
# object, component functions or store connection. Content-addressed files keep
# earlier result references valid if a later execution stops partway through.
# morph_store__process_write {{{
morph_store__process_write <- function(store, result, plan, case, diagnostics) {
    sequence <- S7::S7_inherits(result, WeatherSequenceResult)
    plan <- data.table::copy(plan)
    data.table::set(
        plan,
        j = intersect(
            c("status", "updated_at", "last_error"),
            names(plan)
        ),
        value = NULL
    )
    payload <- list(
        schema_version = 1L,
        morph_id = plan$morph_id[[1L]],
        case_id = case$case_id[[1L]],
        plan = as.data.frame(plan),
        case = as.data.frame(case),
        package_version = as.character(utils::packageVersion("epwshiftr")),
        runtime_options = list(
            epwshiftr.threshold_alpha = getOption("epwshiftr.threshold_alpha")
        ),
        factors = if (sequence) result@factors else result$factors,
        parts = if (sequence) result@parts else result$parts,
        diagnostics = unique(diagnostics),
        provenance = if (sequence) result@provenance else list()
    )
    root <- file.path(
        store$path,
        "outputs",
        "epw-morph",
        payload$morph_id,
        paste0("case=", morpher__safe_path(payload$case_id))
    )
    dir.create(root, recursive = TRUE, showWarnings = FALSE)
    temporary <- tempfile("process-", tmpdir = root)
    on.exit(unlink(temporary), add = TRUE)
    saveRDS(payload, temporary, version = 3L)
    sha256 <- checksum_file(temporary)
    path <- file.path(root, paste0("process-", sha256, ".rds"))
    if (!file.exists(path) || !identical(checksum_file(path), sha256)) {
        if (!file.rename(temporary, path)) {
            cli::cli_abort("Could not save morphing process data.")
        }
    }
    artifact_id <- store$register_artifact(
        kind = "output",
        path = path,
        role = "derived",
        checksum = sha256,
        metadata = list(
            morph_id = payload$morph_id,
            case_id = payload$case_id,
            content = "morph_process_data",
            schema_version = 1L
        )
    )
    list(
        path = store_rel_path(path, root = store$path),
        sha256 = sha256,
        artifact_id = artifact_id,
        schema_version = 1L
    )
}
# }}}

# Resolve a case's shared process reference and verify its content before either
# resuming results or exposing data. Old results remain usable as weather files
# but their missing scientific products must never be reconstructed as actuals.
# morph_store__process_reference {{{
morph_store__process_reference <- function(rows, store_root, required = TRUE) {
    references <- lapply(rows$provenance_json, function(value) {
        jsonlite::fromJSON(value, simplifyVector = FALSE)$process_data
    })
    absent <- vapply(references, is.null, logical(1L))
    if (all(absent) && !required) {
        return(NULL)
    }
    if (any(absent)) {
        cli::cli_abort(
            "Process data were not saved for this case. Rerun with `overwrite = TRUE` to capture actual execution data."
        )
    }
    reference <- references[[1L]]
    if (!all(vapply(references, identical, logical(1L), reference))) {
        cli::cli_abort("Result members reference different process data.")
    }
    path <- store_abs_path(reference$path, root = store_root)
    if (
        !file.exists(path) ||
            !identical(checksum_file(path), reference$sha256)
    ) {
        cli::cli_abort(
            "Morphing process data are missing or damaged. Restore the saved artifact or rerun with `overwrite = TRUE`."
        )
    }
    reference
}
# }}}

# Normalize nullable legacy columns on epw_morph_result and epw_output tables.
# morph_store__normalize_result_manifest {{{
morph_store__normalize_result_manifest <- function(rows) {
    rows <- data.table::as.data.table(data.table::copy(rows))
    n_rows <- nrow(rows)
    defaults <- list(
        output_type = "representative_year",
        sequence_id = NA_character_,
        weather_year = NA_integer_,
        calendar = NA_character_,
        stochastic_seed = NA_integer_,
        member_count = 1L,
        provenance_json = "[]"
    )
    for (name in names(defaults)) {
        if (!name %in% names(rows)) {
            data.table::set(
                rows,
                j = name,
                value = rep(defaults[[name]], n_rows)
            )
            next
        }
        if (
            !n_rows ||
                name %in%
                    c(
                        "sequence_id",
                        "weather_year",
                        "calendar",
                        "stochastic_seed"
                    )
        ) {
            next
        }
        missing <- is.na(rows[[name]])
        if (is.character(rows[[name]])) {
            missing <- missing | !nzchar(rows[[name]])
        }
        if (any(missing)) {
            data.table::set(
                rows,
                i = which(missing),
                j = name,
                value = defaults[[name]]
            )
        }
    }
    # Representative-year rows written before member manifests were added can
    # contain a non-positive count. Their one-file contract is unambiguous and
    # can be upgraded without rerunning the scientific method kernel.
    if (n_rows > 0L) {
        representative <- rows[["output_type"]] == "representative_year" &
            (is.na(rows[["member_count"]]) | rows[["member_count"]] < 1L)
        if (any(representative)) {
            data.table::set(
                rows,
                i = which(representative),
                j = "member_count",
                value = 1L
            )
        }
    }
    store_catalog__normalize_storage_state(
        rows,
        default_state = "internal",
        include_export = FALSE,
        copy = FALSE
    )
}
# }}}

# Ensure nullable write-time QA and provenance columns exist with stable types
# on epw_output manifest rows while preserving NA for legacy records and keeping
# 0-row (including 0-column) tables at 0 rows.
# morph_store__normalize_output_qa {{{
morph_store__normalize_output_qa <- function(rows) {
    rows <- data.table::as.data.table(data.table::copy(rows))
    n_rows <- nrow(rows)
    qa_defaults <- list(
        qa_status = NA_character_,
        readback_verified = NA,
        qa_json = NA_character_,
        package_version = NA_character_
    )
    for (name in names(qa_defaults)) {
        if (!name %in% names(rows)) {
            data.table::set(
                rows,
                j = name,
                value = rep(qa_defaults[[name]], n_rows)
            )
        } else if (identical(name, "package_version") && n_rows > 0L) {
            col <- as.character(rows[[name]])
            blank <- !is.na(col) & !nzchar(col)
            if (any(blank)) {
                col[blank] <- NA_character_
            }
            if (!identical(col, rows[[name]])) {
                data.table::set(rows, j = name, value = col)
            }
        }
    }
    store_catalog__normalize_storage_state(
        rows,
        default_state = "internal",
        include_export = TRUE,
        copy = FALSE
    )
}
# }}}

# A resumed case is complete only when every member promised by its manifest
# still exists; one surviving year must not hide a missing sibling year.
# morph_store__result_case_complete {{{
morph_store__result_case_complete <- function(rows, store_root = NULL) {
    if (!nrow(rows)) {
        return(FALSE)
    }
    if (!is.null(store_root)) {
        paths <- vapply(
            rows[["output_path"]],
            store_abs_path,
            character(1L),
            root = store_root
        )
        if (any(!file.exists(paths))) {
            return(FALSE)
        }
        # New results promise durable process data as well as hourly weather.
        morph_store__process_reference(rows, store_root, required = FALSE)
    }
    expected <- collapse::funique(as.integer(rows$member_count), sort = FALSE)
    member_keys <- paste(
        rows$output_type,
        rows$sequence_id,
        rows$weather_year,
        sep = "\r"
    )
    length(expected) == 1L &&
        !is.na(expected) &&
        expected > 0L &&
        nrow(rows) == expected &&
        !anyDuplicated(member_keys) &&
        !anyDuplicated(rows$output_path)
}
# }}}

# Restore deterministic case and member order after reading rows from DuckDB,
# whose physical row order is not a persistence contract.
# morph_store__order_result_rows {{{
morph_store__order_result_rows <- function(rows, cases) {
    rows <- data.table::as.data.table(data.table::copy(rows))
    if (!nrow(rows)) {
        return(rows[])
    }
    data.table::set(
        rows,
        j = ".case_order",
        value = collapse::fmatch(rows[["case_id"]], cases)
    )
    data.table::setorderv(
        rows,
        c(".case_order", "sequence_id", "weather_year", "output_path"),
        na.last = TRUE
    )
    data.table::set(rows, j = ".case_order", value = NULL)
    rows[]
}
# }}}

# }}}

# vim: fdm=marker :
