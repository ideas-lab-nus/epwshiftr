# Reject contradictory frozen-source identity fields across multiple URLs for one source_key.
opendap_recovery__check_source_identity <- function(dt, message) {
    if (nrow(dt) <= 1L) {
        return(invisible(NULL))
    }
    g <- collapse::GRP(dt$source_key, sort = FALSE)
    for (col in c("logical_version", "tracking_id", "size")) {
        if (
            any(
                collapse::fndistinct(dt[[col]], g = g, use.g.names = FALSE) > 1L
            )
        ) {
            stop(message, call. = FALSE)
        }
    }
    if (
        any(
            collapse::fndistinct(
                tolower(dt$checksum),
                g = g,
                use.g.names = FALSE
            ) >
                1L
        )
    ) {
        stop(message, call. = FALSE)
    }
    invisible(NULL)
}

# Validate verified replica evidence shape and cryptographic invariants.
opendap_recovery__validate_replicas <- function(replicas) {
    if (is.null(replicas)) {
        return(NULL)
    }
    fields <- c(
        "source_key",
        "url",
        "logical_version",
        "physical_version",
        "tracking_id",
        "checksum",
        "size",
        "receipt_sha256"
    )
    checkmate::assert_data_frame(replicas)
    checkmate::assert_names(names(replicas), must.include = fields)
    if (!nrow(replicas)) {
        return(NULL)
    }
    for (field in fields) {
        checkmate::assert_character(
            replicas[[field]],
            any.missing = FALSE,
            min.chars = 1L
        )
    }
    dt <- data.table::copy(
        data.table::as.data.table(replicas)[, fields, with = FALSE]
    )
    stopifnot(
        !anyDuplicated(dt, by = c("source_key", "url")),
        all(grepl("^[[:xdigit:]]{64}$", dt$checksum)),
        all(grepl("^[[:xdigit:]]{64}$", dt$receipt_sha256)),
        all(grepl("^https?://[^/?#@]+/", dt$url)),
        all(grepl("^[0-9]+$", dt$size))
    )
    opendap_recovery__check_source_identity(
        dt,
        "Verified replica has conflicting identity for the same source_key."
    )
    dt
}

# Merge persisted and incoming verified replicas without silent identity drift.
opendap_recovery__merge_replicas <- function(saved, incoming) {
    saved_dt <- opendap_recovery__validate_replicas(saved)
    incoming_dt <- opendap_recovery__validate_replicas(incoming)
    if (is.null(saved_dt)) {
        return(incoming_dt)
    }
    if (is.null(incoming_dt)) {
        return(saved_dt)
    }
    common <- collapse::join(
        incoming_dt,
        saved_dt,
        on = c("source_key", "url"),
        how = "inner",
        multiple = TRUE,
        suffix = c(".incoming", ".saved"),
        verbose = 0L,
        overid = 2L
    )
    if (nrow(common)) {
        for (col in c(
            "logical_version",
            "physical_version",
            "tracking_id",
            "size"
        )) {
            if (
                any(
                    common[[paste0(col, ".incoming")]] !=
                        common[[paste0(col, ".saved")]]
                )
            ) {
                stop(
                    "Verified replica conflicts with saved verified replica.",
                    call. = FALSE
                )
            }
        }
        for (col in c("checksum", "receipt_sha256")) {
            if (
                any(
                    tolower(common[[paste0(col, ".incoming")]]) !=
                        tolower(common[[paste0(col, ".saved")]])
                )
            ) {
                stop(
                    "Verified replica conflicts with saved verified replica.",
                    call. = FALSE
                )
            }
        }
    }
    merged <- unique(
        data.table::rbindlist(list(saved_dt, incoming_dt), use.names = TRUE),
        by = c("source_key", "url")
    )
    opendap_recovery__check_source_identity(
        merged,
        "Verified replica conflicts with saved verified replica."
    )
    merged
}

# Validate portable endpoint evidence against the original File catalogue.
# The published physical version describes the URL, not the frozen logical key.
opendap_recovery__add_replicas <- function(files, candidates, replicas) {
    replicas <- opendap_recovery__validate_replicas(replicas)
    if (is.null(replicas)) {
        return(candidates)
    }
    docs <- if (!is.null(files)) {
        files$to_data_table(fields = c("tracking_id", "title"))
    } else {
        NULL
    }
    filename <- basename(sub("[?#].*$", "", replicas$url))
    additions <- lapply(seq_len(nrow(replicas)), function(i) {
        entry <- replicas[i, , drop = FALSE]
        ok <- candidates$source_key == entry$source_key &
            candidates$version == entry$logical_version &
            toupper(candidates$checksum_type) == "SHA256" &
            tolower(candidates$checksum) == tolower(entry$checksum) &
            candidates$size == entry$size
        if (!is.null(docs)) {
            ok <- ok &
                docs$tracking_id[candidates$record_index] == entry$tracking_id &
                docs$title[candidates$record_index] == filename[[i]]
        }
        match <- which(ok)
        if (!length(match)) {
            stop(
                "Verified replica does not match the frozen File identity.",
                call. = FALSE
            )
        }
        row <- data.table::copy(candidates[match[1L]])
        data.table::set(row, j = "url", value = entry$url)
        data.table::set(
            row,
            j = "data_node",
            value = sub("^https?://([^/]+).*", "\\1", entry$url)
        )
        data.table::set(
            row,
            j = "candidate_id",
            value = state__hash(entry$source_key, entry$url)
        )
        data.table::set(
            row,
            j = "priority",
            value = max(candidates$priority) + i
        )
        row
    })
    unique(
        data.table::rbindlist(c(list(candidates), additions)),
        by = "candidate_id"
    )
}

# Retain the verified physical source independently of the candidate's logical identity.
opendap_recovery__record_replicas <- function(conn, replicas) {
    if (is.null(replicas) || !nrow(replicas)) {
        return(invisible(NULL))
    }
    subset_store__ensure_table(conn, "subset_verified_replicas")
    prior <- subset_store__read_source_rows(
        conn,
        "subset_verified_replicas",
        unique(replicas$source_key)
    )
    rows <- data.table::as.data.table(replicas)[, names(prior), with = FALSE]
    new <- data.table::fsetdiff(rows, prior)
    if (nrow(new)) {
        ddb_append_table(conn, "subset_verified_replicas", as.data.frame(new))
    }
    invisible(NULL)
}

# Copy and verify a bounded, explicitly selected manifest artifact before any
# manifest transaction registers its new location.
opendap_recovery__copy_artifacts <- function(records, path, hash, from, to) {
    if (!nrow(records)) {
        return(records)
    }
    paths <- unique(records[, c(path, hash), with = FALSE])
    stopifnot(!anyDuplicated(paths[[path]]))
    targets <- vapply(
        seq_len(nrow(paths)),
        function(i) {
            source <- normalizePath(
                paths[[path]][[i]],
                winslash = "/",
                mustWork = TRUE
            )
            expected <- paths[[hash]][[i]]
            stopifnot(
                startsWith(source, paste0(from, "/")),
                identical(checksum_file(source), expected)
            )
            dest <- file.path(to, "subsets", basename(source))
            if (!file.exists(dest)) {
                pending <- tempfile(".epw-", tmpdir = dirname(dest))
                on.exit(unlink(pending), add = TRUE)
                stopifnot(
                    file.copy(source, pending),
                    identical(checksum_file(pending), expected)
                )
                if (!file.rename(pending, dest)) {
                    stop(
                        "Could not publish imported subset artifact.",
                        call. = FALSE
                    )
                }
            }
            if (!identical(checksum_file(dest), expected)) {
                stop(
                    "Imported subset artifact conflicts with destination bytes.",
                    call. = FALSE
                )
            }
            dest
        },
        ""
    )
    data.table::set(
        records,
        j = path,
        value = targets[match(records[[path]], paths[[path]])]
    )
    records
}

# Merge content, history, and keyed rows without silently replacing a valid
# committed block or window. Delegates to subset_store__merge_table_rows().
# opendap_recovery__merge_import {{{
opendap_recovery__merge_import <- function(
    target,
    table,
    incoming,
    prior,
    keys
) {
    subset_store__merge_table_rows(
        target = target,
        table = table,
        incoming = incoming,
        prior = prior,
        keys = keys
    )
}
# }}}

#' Transfer verified native subset blocks between closed Stores
#'
#' Copy blocks and the associated native metadata, demand receipts, request
#' links and replica observations for selected source keys. SHA-256 checks
#' precede registration and a manifest transaction commits the imported rows.
#' Repeating the import reuses identical files and rows.
#'
#' @param from Path to an existing closed local subset Store.
#' @param dest Path to the destination local subset Store.
#' @param source_keys Character vector of exact frozen File keys.
#' @param artifact_root Directory containing the source manifest's artifacts.
#'   Defaults to the Store's subsets directory. An explicit root can identify
#'   the immutable object directory used by an older transfer receipt.
#' @return A named integer vector with the number of rows imported per table.
#' @keywords internal
import_subset_blocks <- function(
    from,
    dest,
    source_keys,
    artifact_root = file.path(
        if (inherits(from, "EsgStore")) from$path else from,
        "subsets"
    )
) {
    checkmate::assert_character(
        source_keys,
        min.len = 1L,
        any.missing = FALSE,
        unique = TRUE
    )
    from_path <- if (inherits(from, "EsgStore")) from$path else from
    from <- normalizePath(from_path, winslash = "/", mustWork = TRUE)
    artifact_root <- normalizePath(
        artifact_root,
        winslash = "/",
        mustWork = TRUE
    )
    stopifnot(dir.exists(artifact_root))
    dest_store <- if (inherits(dest, "EsgStore")) dest else NULL
    dest_path <- if (!is.null(dest_store)) {
        dest_store$path
    } else {
        store_abs_path(path.expand(dest), getwd())
    }
    stopifnot(!identical(from, dest_path))
    dir.create(
        file.path(dest_path, "subsets"),
        recursive = TRUE,
        showWarnings = FALSE
    )
    run_import <- function(store, close_store = FALSE) {
        if (isTRUE(close_store)) {
            on.exit(store$close(), add = TRUE)
        }
        source <- ddb_connect(
            file.path(from, "manifest.duckdb"),
            read_only = TRUE
        )
        on.exit(ddb_disconnect(source), add = TRUE)
        target <- store__conn(store)
        tables <- subset_store__import_table_keys()
        source_tables <- ddb_list_tables(source)
        tables <- tables[names(tables) %in% source_tables]
        stopifnot(all(
            subset_store__import_required_tables() %in% names(tables)
        ))
        incoming <- lapply(names(tables), function(table) {
            subset_store__read_source_rows(source, table, source_keys)
        })
        names(incoming) <- names(tables)
        prior <- lapply(names(tables), function(table) {
            subset_store__read_source_rows(target, table, source_keys)
        })
        names(prior) <- names(tables)
        counts <- stats::setNames(integer(length(tables)), names(tables))
        if (!all(source_keys %in% incoming$subset_blocks$source_key)) {
            stop(
                "A selected source has no committed blocks to import.",
                call. = FALSE
            )
        }
        for (key in source_keys) {
            blocks <- incoming$subset_blocks[
                incoming$subset_blocks$source_key == key
            ]
            contracts <- unique(c(
                blocks$contract,
                incoming$subset_metadata$contract[
                    incoming$subset_metadata$source_key == key
                ],
                opendap__saved_identity(target, key)$contract
            ))
            if (length(contracts) > 1L) {
                stop(
                    "Imported blocks conflict with the destination native contract.",
                    call. = FALSE
                )
            }
            opendap_recovery__check_overlap(
                blocks,
                prior$subset_blocks[prior$subset_blocks$source_key == key]
            )
        }
        for (table in names(incoming)) {
            for (field in intersect(
                c("path", "metadata_path", "receipt_path"),
                names(incoming[[table]])
            )) {
                checksum <- if (field == "path") {
                    "sha256"
                } else {
                    sub("_path$", "_sha256", field)
                }
                incoming[[table]] <- opendap_recovery__copy_artifacts(
                    incoming[[table]],
                    field,
                    checksum,
                    artifact_root,
                    dest_path
                )
            }
        }
        store_catalog__with_tx(target, {
            opendap__record_content(target, incoming$subset_content)
            counts[["subset_content"]] <- nrow(data.table::fsetdiff(
                incoming$subset_content,
                prior$subset_content
            ))
            for (table in setdiff(names(incoming), "subset_content")) {
                counts[[table]] <- opendap_recovery__merge_import(
                    target,
                    table,
                    incoming[[table]],
                    prior[[table]],
                    tables[[table]]
                )
            }
            if ("subset_verified_replicas" %in% source_tables) {
                incoming_replicas <- subset_store__read_source_rows(
                    source,
                    "subset_verified_replicas",
                    source_keys
                )
                saved_replicas <- opendap__load_verified_replicas(
                    target,
                    source_keys
                )
                merged_replicas <- opendap_recovery__merge_replicas(
                    saved_replicas,
                    incoming_replicas
                )
                opendap_recovery__record_replicas(target, merged_replicas)
            }
        })
        counts
    }
    if (!is.null(dest_store) && isTRUE(dest_store$is_open)) {
        return(store__with_store_lock(dest_store, {
            opendap__adopt_pending(dest_store, dest_path)
            run_import(dest_store, close_store = FALSE)
        }))
    }
    state__with_lock(
        file.path(dest_path, "manifest.duckdb"),
        run_import(opendap__open(dest_path), close_store = TRUE)
    )
}

# A distinct block ID covering existing native indices must be reconciled
# before import. Registering both would make offline reads ambiguous.
opendap_recovery__check_overlap <- function(incoming, prior) {
    for (i in which(!incoming$block_id %in% prior$block_id)) {
        row <- incoming[i]
        overlap <- rep(TRUE, nrow(prior))
        starts <- c("ind_lat", "ind_lon", "time_start_index")
        counts <- c("lat_count", "lon_count", "time_count")
        for (j in seq_along(starts)) {
            begin <- starts[[j]]
            count <- counts[[j]]
            overlap <- overlap &
                prior[[begin]] < row[[begin]] + row[[count]] &
                row[[begin]] < prior[[begin]] + prior[[count]]
        }
        if (any(overlap)) {
            stop(
                "Imported blocks overlap different committed native blocks.",
                call. = FALSE
            )
        }
    }
}

# vim: fdm=marker :
