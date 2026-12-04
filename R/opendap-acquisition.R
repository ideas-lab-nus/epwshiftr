#' @include data-node-ranking.R
NULL

# Check both immutable artifacts without changing manifest or reader state.
opendap__block_valid <- function(block) {
    opendap__file_verified(block$path, block$sha256) &&
        opendap__file_verified(block$metadata_path, block$metadata_sha256)
}

# Preserve all available published evidence before cache reuse or inventory
# inheritance. Different declared digest algorithms remain incomparable.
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
    prior <- store_catalog__subset_source_rows(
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

# Selection receipts include the CF decoder revision as well as the physical
# window. Older derived selections must be checked again against the native
# axis, while unchanged raw block contracts still permit exact weather reuse.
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
            store__hash(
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

# Publish independently checked native selection receipts, including an empty
# selection. Empty windows must never borrow another window's completed blocks.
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
        prior <- data.table::as.data.table(ddb_query(
            conn,
            sprintf(
                "SELECT * FROM subset_demands WHERE demand_id IN (%s)",
                paste(ddb_literal(conn, records$demand_id), collapse = ",")
            )
        ))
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

# Load the most recent checked selection for this demand. It can describe the
# native denominator before the writer publishes the target's demand receipt.
opendap__pending_selection <- function(selections, key, id) {
    pending <- selections[list(key), on = "source_key", nomatch = 0L]
    pending <- pending[order(pending$observed_at, decreasing = TRUE)]
    for (i in seq_len(nrow(pending))) {
        path <- pending$metadata_path[[i]]
        if (!opendap__file_verified(path, pending$metadata_sha256[[i]])) {
            next
        }
        info <- readRDS(path)
        selected <- info$demands[info$demands$demand_id == id, , drop = FALSE]
        if (nrow(selected) == 1L) {
            return(list(descriptor = selected, corners = info$neighborhoods))
        }
    }
    NULL
}

# Evaluate each physical demand once, using only blocks the caller has already
# verified and is allowed to reuse. Pending selections can describe a native
# window but only a committed demand can authorize using its existing blocks.
opendap__coverage <- function(
    links,
    demands,
    membership,
    blocks,
    selections = NULL
) {
    ids <- opendap__demand_ids(links)
    if (!length(ids)) {
        return(data.table::data.table(
            demand_id = character(),
            complete = logical(),
            axis_known = logical(),
            expected_native_values = numeric(),
            available_native_values = numeric(),
            corner_count = integer()
        ))
    }
    g_id <- collapse::GRP(ids, sort = FALSE)
    unique_ids <- g_id$groups[[1L]]
    first_pos <- g_id$group.starts
    rows <- collapse::ss(links, first_pos, check = FALSE)
    n_unique <- length(unique_ids)

    axis_known <- complete <- logical(n_unique)
    expected <- available <- rep(NA_real_, n_unique)
    corner_count <- integer(n_unique)

    # Pre-index demands, membership, and blocks once instead of scanning/joining
    # per demand inside the loop.
    dem_keys <- character()
    dem_splits <- list()
    if (nrow(demands)) {
        d_ok <- collapse::whichNA(demands$demand_id, invert = TRUE)
        if (length(d_ok)) {
            g_dem <- collapse::GRP(demands$demand_id[d_ok], sort = FALSE)
            dem_keys <- g_dem$groups[[1L]]
            dem_splits <- collapse::gsplit(d_ok, g_dem, use.g.names = FALSE)
        }
    }
    dem_pos <- collapse::fmatch(unique_ids, dem_keys)

    mem_keys <- character()
    mem_splits <- list()
    if (nrow(membership)) {
        m_ok <- collapse::whichNA(membership$source_key, invert = TRUE)
        if (length(m_ok)) {
            g_mem <- collapse::GRP(membership$source_key[m_ok], sort = FALSE)
            mem_keys <- g_mem$groups[[1L]]
            mem_splits <- collapse::gsplit(m_ok, g_mem, use.g.names = FALSE)
        }
    }

    blk_keys <- character()
    blk_splits <- list()
    if (nrow(blocks)) {
        b_ok <- collapse::whichNA(blocks$source_key, invert = TRUE)
        if (length(b_ok)) {
            g_blk <- collapse::GRP(blocks$source_key[b_ok], sort = FALSE)
            blk_keys <- g_blk$groups[[1L]]
            blk_splits <- collapse::gsplit(b_ok, g_blk, use.g.names = FALSE)
        }
    }

    row_sk <- rows$source_key
    sk_ok <- !is.na(row_sk)
    mem_pos <- rep(NA_integer_, n_unique)
    blk_pos <- rep(NA_integer_, n_unique)
    if (any(sk_ok)) {
        if (length(mem_keys)) {
            mem_pos[sk_ok] <- collapse::fmatch(row_sk[sk_ok], mem_keys)
        }
        if (length(blk_keys)) {
            blk_pos[sk_ok] <- collapse::fmatch(row_sk[sk_ok], blk_keys)
        }
    }

    for (i in seq_len(n_unique)) {
        id <- unique_ids[[i]]
        sk <- row_sk[[i]]
        if (is.na(sk)) {
            next
        }
        dp <- dem_pos[[i]]
        receipt_idx <- if (is.na(dp)) integer() else dem_splits[[dp]]
        committed <- length(receipt_idx) == 1L &&
            opendap__file_verified(
                demands$receipt_path[[receipt_idx]],
                demands$receipt_sha256[[receipt_idx]]
            )
        if (committed) {
            descriptor <- readRDS(demands$receipt_path[[receipt_idx]])
            mp <- mem_pos[[i]]
            corners <- if (is.na(mp)) {
                membership[0L]
            } else {
                collapse::ss(membership, mem_splits[[mp]], check = FALSE)
            }
        } else if (!is.null(selections)) {
            pending <- opendap__pending_selection(selections, sk, id)
            if (is.null(pending)) {
                next
            }
            descriptor <- pending$descriptor
            corners <- data.table::as.data.table(pending$corners)
        } else {
            next
        }
        if (
            nrow(descriptor) != 1L ||
                !identical(opendap__demand_ids(descriptor), id)
        ) {
            next
        }

        required <- jsonlite::fromJSON(
            descriptor$native_ranges[[1L]],
            simplifyVector = FALSE
        )
        # Receipt runs are disjoint and contain native start/count pairs.
        # Each original corner must cover every selected native position.
        per_corner <- sum(vapply(required, function(x) as.double(x[[2L]]), 0))
        axis_known[[i]] <- TRUE
        expected[[i]] <- 4 * per_corner
        c_idx <- collapse::whichv(
            corners$target_lon == rows$lon[[i]] &
                corners$target_lat == rows$lat[[i]],
            TRUE
        )
        corners <- if (length(c_idx)) {
            collapse::funique(
                collapse::ss(
                    corners,
                    c_idx,
                    c("ind_lat", "ind_lon"),
                    check = FALSE
                ),
                sort = FALSE
            )
        } else {
            corners[0L, c("ind_lat", "ind_lon"), with = FALSE]
        }
        corner_count[[i]] <- nrow(corners)
        available[[i]] <- 0
        if (committed && per_corner > 0 && nrow(corners)) {
            bp <- blk_pos[[i]]
            source <- if (is.na(bp)) {
                blocks[0L]
            } else {
                collapse::ss(blocks, blk_splits[[bp]], check = FALSE)
            }
            # Publication and import pin one native contract per climate file.
            # Report contradictory saved evidence explicitly if encountered.
            if (collapse::fnunique(source$contract) > 1L) {
                stop(
                    "Saved blocks have conflicting native identities.",
                    call. = FALSE
                )
            }
            values <- vapply(
                seq_len(nrow(corners)),
                function(j) {
                    piece <- source[
                        source$ind_lat <= corners$ind_lat[[j]] &
                            source$ind_lat + source$lat_count >
                                corners$ind_lat[[j]] &
                            source$ind_lon <= corners$ind_lon[[j]] &
                            source$ind_lon + source$lon_count >
                                corners$ind_lon[[j]]
                    ]
                    opendap__range_values(required, piece)
                },
                0
            )
            available[[i]] <- sum(values)
            complete[[i]] <- nrow(corners) == 4L && all(values == per_corner)
        }
    }
    # Restore aliases such as case and request labels in the caller's order.
    result <- data.table::data.table(
        demand_id = unique_ids,
        complete = complete,
        axis_known = axis_known,
        expected_native_values = expected,
        available_native_values = available,
        corner_count = corner_count
    )
    result[g_id$group.id]
}

# Read normalized previously required interval observations from checked local
# metadata only. Weather Parquet payloads need not be read for this comparison.
opendap__saved_bounds <- function(blocks) {
    if (!nrow(blocks)) {
        return(NULL)
    }
    pieces <- lapply(blocks$metadata_path, function(path) readRDS(path)$bounds)
    unique(data.table::rbindlist(pieces, fill = TRUE))
}

# Preserve the original File directory's collection status independently of
# later deliberate row selections or same-File Replica discovery.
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

# Older manifests have no directory evidence. Keep that uncertainty explicit
# rather than certifying completeness from the presence of weather blocks.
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
        saved <- ddb_read_table(conn, "subset_directory")
        rows <- match(out$request_id, saved$request_id)
        for (column in names(out)[-1L]) {
            data.table::set(out, j = column, value = saved[[column]][rows])
        }
    }
    out
}

# Compare calendar fields lexically, rather than treating catalogue dates as
# Gregorian instants. Padding a published coarse upper bound with nines covers
# the whole final month/day/hour/minute/second in every supported CF calendar.
# Requests use zero clock padding, matching the raw neighborhood selector.
opendap__time_keys <- function(value, upper = FALSE) {
    compact <- gsub("[-T :Z]", "", value)
    valid <- !is.na(compact) &
        grepl(
            "^(?:[0-9]{4}|[0-9]{6}|[0-9]{8}|[0-9]{10}|[0-9]{12}|[0-9]{14}(?:[.][0-9]+)?)$",
            compact
        )
    whole <- sub("[.].*$", "", compact)
    widths <- nchar(whole)
    # Field limits are calendar-neutral: day 31 is a valid bounding tuple even
    # when the source calendar's last day is 30. Truly malformed metadata must
    # not exclude a File before a native read can establish its actual extent.
    for (field in list(
        c(5L, 6L, 1L, 12L),
        c(7L, 8L, 1L, 31L),
        c(9L, 10L, 0L, 23L),
        c(11L, 12L, 0L, 59L),
        c(13L, 14L, 0L, 59L)
    )) {
        present <- !is.na(widths) & widths >= field[[2L]]
        number <- suppressWarnings(as.integer(substr(
            whole,
            field[[1L]],
            field[[2L]]
        )))
        valid <- valid &
            (!present |
                (!is.na(number) &
                    number >= field[[3L]] &
                    number <= field[[4L]]))
    }
    padding <- if (upper) "99999999999999" else "00000000000000"
    # Published DRS endpoints have at most whole-second precision. Comparing
    # only those fields is conservative for fractional request endpoints;
    # the native CF selector subsequently applies the full fractional value.
    keys <- paste0(whole, substring(padding, widths + 1L))
    keys[!valid] <- NA_character_
    keys
}

# Preserve published File precision independently of the legacy POSIX-based
# catalogue summary. Unparseable or reversed periods remain unknown, so they
# cannot silently remove a source that may contain the requested native data.
opendap__file_periods <- function(labels) {
    labels <- basename(sub("[.]html$", "", sub("[?#].*$", "", labels)))
    fields <- utils::strcapture(
        "_([0-9]{4}|[0-9]{6}|[0-9]{8}|[0-9]{10}|[0-9]{12}|[0-9]{14})-([0-9]{4}|[0-9]{6}|[0-9]{8}|[0-9]{10}|[0-9]{12}|[0-9]{14})(?:[.]nc)?$",
        labels,
        proto = list(start = character(), stop = character()),
        perl = TRUE
    )
    start <- opendap__time_keys(fields$start)
    stop <- opendap__time_keys(fields$stop, upper = TRUE)
    invalid <- is.na(start) |
        is.na(stop) |
        nchar(fields$start) != nchar(fields$stop) |
        start > stop
    start[invalid] <- stop[invalid] <- NA_character_
    data.frame(
        file_start_year = as.integer(substr(start, 1L, 4L)),
        file_stop_year = as.integer(substr(stop, 1L, 4L)),
        file_start_key = start,
        file_stop_key = stop
    )
}

# Keep endpoint inventory separate from immutable climate content identity.
opendap__access_plan <- function(files, expand = TRUE) {
    checkmate::assert_flag(expand)
    directory <- opendap__directory(files$selection())
    if (expand) {
        files <- files$expand_replicas(service = "OPENDAP", all = TRUE)
    }
    docs <- query_result__docs(files)
    if (!nrow(docs)) {
        out <- data.table::data.table()
        attr(out, "selection") <- files$selection()
        attr(out, "directory_complete") <- directory$directory_complete
        return(out)
    }
    # Public parsed services retain every address; the legacy single-URL getter
    # deliberately selects only one and must keep that behavior for old callers.
    services <- files$url
    urls <- lapply(seq_len(nrow(docs)), function(i) {
        service <- services[[i]]
        matches <- service$url[service$service == "OPENDAP"]
        if (!length(matches)) NA_character_ else sub("[.]html$", "", matches)
    })
    groups <- query_result__compatible_file_groups(docs)
    logical <- query_result__file_key(data.table::as.data.table(docs))
    fields <- c(
        "source_id",
        "experiment_id",
        "member_id",
        "grid_label",
        "table_id",
        "variable_id",
        "version",
        "checksum_type",
        "checksum",
        "size",
        "data_node"
    )
    out <- data.table::as.data.table(lapply(fields, function(field) {
        as.character(query_result__col(docs, field))
    }))
    data.table::setnames(out, fields)
    periods <- opendap__file_periods(query_result__drs_labels(docs)$value)
    # Use the strongest available version within an already compatible group.
    # Known contradictory groups are not silently merged into a source.
    keys <- character(nrow(out))
    g_grp <- collapse::GRP(groups, sort = FALSE)
    grp_splits <- collapse::gsplit(
        seq_len(nrow(out)),
        g_grp,
        use.g.names = FALSE
    )
    for (rows in grp_splits) {
        version <- collapse::funique(out$version[rows], sort = FALSE)
        version <- version[!is.na(version) & nzchar(version)]
        keys[rows] <- store__hash(
            "raw-subset-source-v1",
            logical[rows[[1L]]],
            version
        )
    }
    dataset__set_cols(
        out,
        c(
            list(
                logical_id = logical,
                content_group = groups,
                source_key = keys
            ),
            periods
        )
    )

    pairs <- unique(out[, c("source_key", "content_group"), with = FALSE])
    if (anyDuplicated(pairs$source_key)) {
        stop(
            "Conflicting replica content metadata for one source identity.",
            call. = FALSE
        )
    }
    # Flatten once after content checks, preserving each originating File row.
    # A missing service keeps one NA candidate so its demand remains an explicit
    # gap. Repeated normalized addresses are deduplicated by candidate identity.
    data.table::set(out, j = "record_index", value = seq_len(nrow(docs)))
    out <- out[rep(seq_len(nrow(out)), lengths(urls))]
    data.table::set(out, j = "url", value = unlist(urls, use.names = FALSE))
    missing_node <- is.na(out$data_node) | !nzchar(out$data_node)
    data.table::set(
        out,
        i = collapse::whichv(missing_node, TRUE),
        j = "data_node",
        value = sub("^https?://([^/]+).*$", "\\1", out$url[missing_node])
    )
    g_cand <- collapse::GRP(
        list(out$source_key, out$url),
        sort = FALSE,
        return.order = FALSE
    )
    u_cids <- vapply(
        seq_len(g_cand$N.groups),
        function(i) {
            store__hash(
                g_cand$groups[[1L]][[i]],
                g_cand$groups[[2L]][[i]]
            )
        },
        character(1L)
    )
    dataset__set_cols(
        out,
        list(
            priority = seq_len(nrow(out)),
            candidate_id = u_cids[g_cand$group.id]
        )
    )
    out <- unique(out, by = "candidate_id")
    data.table::setcolorder(
        out,
        c(
            fields,
            "url",
            setdiff(names(out), c(fields, "url", "record_index")),
            "record_index"
        )
    )
    attr(out, "selection") <- files$selection()
    attr(out, "directory_complete") <- directory$directory_complete
    out[]
}

# Save corner membership with each durable block, so partial failed sources
# remain readable and a later replica cannot hide already acquired data.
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
    existing <- store_catalog__subset_source_rows(
        conn,
        "subset_neighborhoods",
        source_key
    )
    additions <- data.table::fsetdiff(membership, existing)
    if (nrow(additions)) {
        ddb_append_table(conn, "subset_neighborhoods", as.data.frame(additions))
    }
}

# Register only new candidate identities and return the selected prior inventory.
# Existing pinned candidates win, matching the former first-row deduplication.
opendap__register_candidates <- function(conn, candidates) {
    prior <- store_catalog__subset_source_rows(
        conn,
        "subset_candidates",
        unique(candidates$source_key)
    )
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

# Initialize subset schema on an open Store and adopt any verified pending
# block publication receipts left behind by an interrupted owner.
opendap__adopt_pending <- function(store, dest = store$path) {
    dir.create(
        file.path(dest, "subsets"),
        recursive = TRUE,
        showWarnings = FALSE
    )
    conn <- store_catalog__init_subset_schema(store)
    # A checked publication receipt survives a process exit between the atomic
    # artifact rename and manifest commit. Only fully verified pairs are adopted.
    pending <- list.files(
        file.path(dest, "subsets"),
        pattern = "^pending-.*[.]rds$",
        full.names = TRUE
    )
    for (path in pending) {
        if (!store__extract_cache_available(path)) {
            next
        }
        row <- readRDS(path)
        if (!opendap__block_valid(row)) {
            next
        }
        prior <- ddb_query(
            conn,
            sprintf(
                "SELECT contract FROM subset_blocks WHERE source_key = %s",
                ddb_literal(conn, row$source_key)
            )
        )
        if (nrow(prior) && any(prior$contract != row$contract)) {
            stop(
                "Pending Replica publication conflicts with native identity.",
                call. = FALSE
            )
        }
        # A refreshed block can retain its native ID while publishing a new
        # target descriptor. Adopt its complete receipt in one transaction,
        # including replacement of an older reference to that same block ID.
        store_catalog__with_tx(conn, {
            store_catalog__delete_in(
                conn,
                "subset_blocks",
                "block_id",
                row$block_id
            )
            ddb_append_table(conn, "subset_blocks", row)
            info <- readRDS(row$metadata_path)
            opendap__save_membership(conn, row$source_key, info$neighborhoods)
            opendap__save_demands(conn, info$demands, dest, transaction = FALSE)
        })
        unlink(c(path, paste0(path, ".json")))
    }
    conn
}

# Create only additive raw-subset tables in the existing single-owner Store.
opendap__open <- function(dest) {
    store <- EsgStore$new(dest)
    opened <- FALSE
    on.exit(if (!opened) store$close(), add = TRUE)
    opendap__adopt_pending(store, dest)
    opened <- TRUE
    store
}

# Match each explicit demand without broadening a zero-result selector.
opendap__requests <- function(requests, candidates) {
    checkmate::assert_data_frame(requests, min.rows = 1L)
    requests <- data.table::as.data.table(data.table::copy(requests))
    required <- c(
        "request_id",
        "site_id",
        "lon",
        "lat",
        "time_start",
        "time_stop"
    )
    checkmate::assert_names(names(requests), must.include = required)
    checkmate::assert_character(
        requests$request_id,
        unique = TRUE,
        any.missing = FALSE
    )
    checkmate::assert_character(requests$site_id, any.missing = FALSE)
    checkmate::assert_numeric(
        requests$lon,
        lower = -180,
        upper = 360,
        any.missing = FALSE,
        finite = TRUE
    )
    checkmate::assert_numeric(
        requests$lat,
        lower = -90,
        upper = 90,
        any.missing = FALSE,
        finite = TRUE
    )
    for (name in c("time_start", "time_stop")) {
        checkmate::assert_character(
            requests[[name]],
            any.missing = FALSE,
            min.chars = 1L
        )
    }
    if (!"case_id" %in% names(requests)) {
        data.table::set(requests, j = "case_id", value = NA_character_)
    }
    selectors <- intersect(
        c(
            "source_id",
            "experiment_id",
            "member_id",
            "grid_label",
            "table_id",
            "variable_id",
            "version",
            "source_key"
        ),
        names(requests)
    )
    n_req <- nrow(requests)
    if (!n_req) {
        out <- data.table::as.data.table(data.table::copy(
            collapse::ss(requests, j = c(required, "case_id"), check = FALSE)
        ))
        data.table::set(out, j = "source_key", value = character())
        return(out[])
    }
    has_list_sk <- "source_key" %in% selectors && is.list(requests$source_key)
    scalar_selectors <- if (has_list_sk) {
        setdiff(selectors, "source_key")
    } else {
        selectors
    }

    # Validate all selector values and time windows upfront before indexing.
    req_sel_cols <- vector("list", length(scalar_selectors))
    for (j in seq_along(scalar_selectors)) {
        col <- requests[[scalar_selectors[[j]]]]
        if (is.list(col)) {
            bad <- vapply(
                col,
                function(x) {
                    v <- as.character(x)
                    length(v) != 1L || is.na(v)
                },
                logical(1L)
            )
            if (any(bad)) {
                stop(
                    "Explicit request selectors cannot be missing.",
                    call. = FALSE
                )
            }
            req_sel_cols[[j]] <- as.character(unlist(
                col,
                recursive = FALSE,
                use.names = FALSE
            ))
        } else {
            vals_chr <- as.character(col)
            if (anyNA(vals_chr)) {
                stop(
                    "Explicit request selectors cannot be missing.",
                    call. = FALSE
                )
            }
            req_sel_cols[[j]] <- vals_chr
        }
    }
    if (has_list_sk) {
        bad_sk <- vapply(
            requests$source_key,
            function(v) anyNA(as.character(v)),
            logical(1L)
        )
        if (any(bad_sk)) {
            stop(
                "Explicit request selectors cannot be missing.",
                call. = FALSE
            )
        }
    }

    starts <- opendap__time_keys(requests$time_start)
    stops <- opendap__time_keys(requests$time_stop)
    if (anyNA(starts) || anyNA(stops) || any(starts > stops)) {
        stop(
            "Request windows must have ordered native ISO date endpoints.",
            call. = FALSE
        )
    }

    if (!nrow(candidates)) {
        out <- data.table::as.data.table(data.table::copy(
            collapse::ss(requests, j = c(required, "case_id"), check = FALSE)
        ))
        data.table::set(out, j = "source_key", value = NA_character_)
        return(out[])
    }

    cand_cols <- unique(c(
        "source_key",
        selectors,
        "file_start_key",
        "file_stop_key"
    ))
    cand_uniq <- collapse::funique(
        collapse::ss(candidates, j = cand_cols, check = FALSE),
        sort = FALSE
    )

    cand_sk <- cand_uniq$source_key
    f_start <- cand_uniq$file_start_key
    f_stop <- cand_uniq$file_stop_key

    keys_list <- vector("list", n_req)
    if (length(scalar_selectors)) {
        ok_sc <- !collapse::missing_cases(cand_uniq, scalar_selectors)
        if (!any(ok_sc)) {
            keys_list <- rep(list(NA_character_), n_req)
        } else {
            sc_idx <- collapse::whichv(ok_sc, TRUE)
            cand_sc_cols <- lapply(scalar_selectors, function(f) {
                as.character(cand_uniq[[f]][sc_idx])
            })
            cand_grp <- collapse::GRP(cand_sc_cols, sort = FALSE)
            cand_by_sel <- collapse::gsplit(
                sc_idx,
                cand_grp,
                use.g.names = FALSE
            )
            sel_pos <- collapse::fmatch(
                req_sel_cols,
                cand_grp$groups,
                overid = 2L
            )
            sk_col <- if (has_list_sk) requests$source_key else NULL
            for (i in seq_len(n_req)) {
                sp <- sel_pos[[i]]
                if (is.na(sp)) {
                    keys_list[[i]] <- NA_character_
                    next
                }
                m <- cand_by_sel[[sp]]
                if (has_list_sk) {
                    vals <- as.character(sk_col[[i]])
                    m <- m[!is.na(cand_sk[m]) & cand_sk[m] %in% vals]
                }
                if (!length(m)) {
                    keys_list[[i]] <- NA_character_
                    next
                }
                # DRS precision can be monthly, daily or subdaily. Native tuple
                # keys retain that precision without normalizing February 30.
                keep <- (is.na(f_start[m]) | f_start[m] <= stops[[i]]) &
                    (is.na(f_stop[m]) | f_stop[m] >= starts[[i]])
                keys <- collapse::funique(cand_sk[m[keep]], sort = FALSE)
                keys_list[[i]] <- if (length(keys)) keys else NA_character_
            }
        }
    } else if (has_list_sk) {
        sk_ok <- collapse::whichNA(cand_sk, invert = TRUE)
        if (!length(sk_ok)) {
            keys_list <- rep(list(NA_character_), n_req)
        } else {
            g_sk <- collapse::GRP(cand_sk[sk_ok], sort = FALSE)
            sk_splits <- collapse::gsplit(sk_ok, g_sk, use.g.names = FALSE)
            sk_keys <- g_sk$groups[[1L]]
            sk_col <- requests$source_key
            for (i in seq_len(n_req)) {
                vals <- collapse::funique(
                    as.character(sk_col[[i]]),
                    sort = FALSE
                )
                sk_pos <- collapse::fmatch(vals, sk_keys)
                sk_pos <- sk_pos[!is.na(sk_pos)]
                if (!length(sk_pos)) {
                    keys_list[[i]] <- NA_character_
                    next
                }
                m <- if (length(sk_pos) == 1L) {
                    sk_splits[[sk_pos]]
                } else {
                    sort(unlist(sk_splits[sk_pos], use.names = FALSE))
                }
                keep <- (is.na(f_start[m]) | f_start[m] <= stops[[i]]) &
                    (is.na(f_stop[m]) | f_stop[m] >= starts[[i]])
                keys <- collapse::funique(cand_sk[m[keep]], sort = FALSE)
                keys_list[[i]] <- if (length(keys)) keys else NA_character_
            }
        }
    } else {
        all_m <- seq_len(nrow(cand_uniq))
        for (i in seq_len(n_req)) {
            keep <- (is.na(f_start) | f_start <= stops[[i]]) &
                (is.na(f_stop) | f_stop >= starts[[i]])
            keys <- collapse::funique(cand_sk[all_m[keep]], sort = FALSE)
            keys_list[[i]] <- if (length(keys)) keys else NA_character_
        }
    }

    rep_idx <- rep.int(seq_len(n_req), lengths(keys_list))
    out <- data.table::as.data.table(data.table::copy(
        collapse::ss(requests, rep_idx, c(required, "case_id"), check = FALSE)
    ))
    data.table::set(
        out,
        j = "source_key",
        value = unlist(keys_list, use.names = FALSE)
    )
    out[]
}

# Restrict source-local history in DuckDB before materializing it in R. A resumed
# File must not copy every unrelated File's accumulated blocks or receipts.
opendap__source_rows <- function(conn, table, source_key) {
    store_catalog__subset_source_rows(conn, table, source_key)
}

# Keep scientific identity independent of reusable weather coverage. A damaged
# Parquet file invalidates its values, but its committed contract and any still
# verified metadata remain evidence for checking a replacement endpoint.
opendap__saved_identity <- function(conn, source_key) {
    tables <- c(
        "subset_blocks",
        "subset_invalid_blocks",
        if ("subset_metadata" %in% ddb_list_tables(conn)) "subset_metadata"
    )
    evidence <- data.table::rbindlist(
        lapply(
            tables,
            store_catalog__subset_source_rows,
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
        bounds = opendap__saved_bounds(metadata[checked])
    )
}

# Reuse committed blocks only after both artifacts pass local integrity checks.
opendap__valid_blocks <- function(store, source_key = NULL) {
    conn <- store__conn(store)
    blocks <- as.data.frame(store_catalog__subset_read_table(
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

# Choose a content-version path without replacing any previously published
# bytes. A damaged file keeps its name for audit; repaired bytes get a new one.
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

# Publish a single received block through the Store's atomic Parquet writer.
# The calling process alone registers it in the manifest transaction.
opendap__commit <- function(store, job, path, progress, received = NULL) {
    receipt <- paste0(path, ".json")
    if (!file.exists(receipt)) {
        return(FALSE)
    }
    if (is.null(received)) {
        if (!store__extract_cache_available(path)) {
            return(FALSE)
        }
        chunk <- readRDS(path)
    } else {
        # Inbox filenames are immutable publications; fail closed if bytes change
        # between their checked decode and the manifest-owning commit.
        record <- tryCatch(
            jsonlite::read_json(receipt, simplifyVector = TRUE),
            error = function(error) NULL
        )
        if (
            !is.list(record) ||
                !identical(record$sha256, received$sha256) ||
                !identical(checksum_file(path), received$sha256)
        ) {
            stop("A received raw block changed before commit.", call. = FALSE)
        }
        chunk <- received$chunk
    }
    conn <- store__conn(store)
    slice <- chunk$read_slices
    block_id <- store__hash(
        job$source_key,
        chunk$contract,
        slice$ind_lat,
        slice$ind_lon,
        slice$lat_count,
        slice$lon_count,
        slice$time_start_index,
        slice$time_count
    )
    # Materialize Parquet through the existing Store writer into a unique
    # staging path. Its final name depends on actual bytes, not only native ID.
    staged <- tempfile(
        tmpdir = file.path(job$dest, "subsets"),
        fileext = ".parquet"
    )
    on.exit(if (file.exists(staged)) unlink(staged), add = TRUE)
    values <- merge(
        chunk$values,
        chunk$time,
        by = c(
            "file_index",
            "time_index",
            if ("variable" %in% names(chunk$time)) "variable"
        ),
        all.x = TRUE,
        sort = FALSE
    )
    data.table::set(values, j = "source_key", value = job$source_key)
    store__write_parquet(store, values, staged, overwrite = FALSE)
    sha256 <- checksum_file(staged)
    target <- opendap__block_artifact_path(
        job$dest,
        block_id,
        sha256,
        ".parquet"
    )
    if (!file.exists(target) && !file.rename(staged, target)) {
        stop("Could not publish immutable raw subset values.", call. = FALSE)
    }
    info <- chunk[c(
        "contract",
        "neighborhoods",
        "read_slices",
        "bounds",
        "demands"
    )]
    # saveRDS(compress = FALSE) and this serialization share exact bytes.
    # Reuse only verified content; a changed descriptor publishes a new file
    # before the pending receipt or any manifest reference can be switched.
    metadata_sha256 <- checksum_bytes(
        serialize(info, NULL, version = 3L),
        "sha256"
    )
    metadata <- opendap__block_artifact_path(
        job$dest,
        block_id,
        metadata_sha256,
        ".rds"
    )
    if (!file.exists(metadata)) {
        store__extract_cache_write(metadata, info)
    }
    row <- data.frame(
        block_id = block_id,
        source_key = job$source_key,
        contract = chunk$contract,
        ind_lat = slice$ind_lat,
        ind_lon = slice$ind_lon,
        lat_count = slice$lat_count,
        lon_count = slice$lon_count,
        time_start_index = slice$time_start_index,
        time_count = slice$time_count,
        path = target,
        sha256 = sha256,
        metadata_path = metadata,
        metadata_sha256 = metadata_sha256,
        url = job$url,
        data_node = job$data_node,
        observed_at = as.double(Sys.time())
    )
    prior <- ddb_query(
        conn,
        sprintf(
            "SELECT DISTINCT contract FROM subset_blocks WHERE source_key = %s",
            ddb_literal(conn, job$source_key)
        )
    )
    if (nrow(prior) && !all(prior$contract == chunk$contract)) {
        stop(
            "Received replica conflicts with committed native coordinate identity.",
            call. = FALSE
        )
    }
    pending <- file.path(
        job$dest,
        "subsets",
        paste0("pending-", block_id, ".rds")
    )
    store__extract_cache_write(pending, row)
    store_catalog__with_tx(conn, {
        store_catalog__delete_in(conn, "subset_blocks", "block_id", block_id)
        ddb_append_table(conn, "subset_blocks", row)
        opendap__save_membership(conn, job$source_key, chunk$neighborhoods)
        opendap__save_demands(
            conn,
            chunk$demands,
            job$dest,
            transaction = FALSE
        )
    })
    # Only a durable owned commit can authorize reuse when resume is disabled.
    progress[[block_id]] <- TRUE
    unlink(c(path, receipt, pending, paste0(pending, ".json")))
    TRUE
}

# One source reader keeps its connection while writing bounded transfer files.
# These are transport artifacts; only the parent commits durable public results.
opendap__read_source <- function(job) {
    began <- proc.time()[["elapsed"]]
    # netCDF-C otherwise prefetches small variables during nc_open(), before
    # any requested hyperslab. These client options affect only this new path:
    # https://docs.unidata.ucar.edu/nug/current/dap2.html
    separator <- if (grepl("#", job$url, fixed = TRUE)) "&" else "#"
    ds <- EsgDataset$new(paste0(job$url, separator, "noprefetch&nocache"))
    on.exit(ds$close(), add = TRUE)
    ds$open(progress = FALSE)
    if (!is.null(job$replica_identity)) {
        # The URL and index receipt are checked by the parent. Recheck the
        # endpoint's own native identity before planning or reading weather.
        for (field in names(job$replica_identity)) {
            actual <- tryCatch(
                ds$att_get("NC_GLOBAL", field),
                error = function(error) NULL
            )
            if (!identical(actual, job$replica_identity[[field]])) {
                stop(
                    "Verified replica native identity mismatch: ",
                    field,
                    call. = FALSE
                )
            }
        }
    }
    opened <- proc.time()[["elapsed"]] - began
    counter <- 0L
    native_values <- 0
    neighborhoods <- NULL
    completed <- dataset__coverage_index(job$completed, job$variable_id)
    expected <- job$contract
    targets <- unique(job$links[,
        c("lon", "lat", "time_start", "time_stop"),
        with = FALSE
    ])
    axis <- dataset__time_axis(ds, 1L)
    demands <- dataset__set_cols(
        data.table::copy(targets),
        list(source_key = job$source_key)
    )
    dataset__set_cols(
        demands,
        list(
            demand_id = opendap__demand_ids(demands),
            native_ranges = vapply(
                seq_len(nrow(demands)),
                function(i) {
                    selected <- dataset__neighborhood_time_indices(
                        axis$values,
                        axis$coordinates,
                        c(demands$time_start[[i]], demands$time_stop[[i]])
                    )
                    runs <- dataset__region_runs(selected, .Machine$integer.max)
                    as.character(jsonlite::toJSON(
                        lapply(runs, function(run) c(run[[1L]], length(run))),
                        auto_unbox = FALSE
                    ))
                },
                character(1L)
            )
        )
    )
    data.table::setcolorder(
        demands,
        c(
            "demand_id",
            "source_key",
            "lon",
            "lat",
            "time_start",
            "time_stop",
            "native_ranges"
        )
    )
    planning_seconds <- proc.time()[["elapsed"]] - began - opened
    metadata_count <- 0L
    locations <- unique(targets[, c("lon", "lat"), with = FALSE])
    neighborhoods <- vector("list", nrow(locations))
    # Different site windows stay separate. Overlapping corners can reuse the
    # coverage just saved by a preceding site without fetching it a second time.
    for (i in seq_len(nrow(locations))) {
        site <- locations[i]
        rows <- targets[
            targets$lon == site$lon[[1L]] & targets$lat == site$lat[[1L]]
        ]
        windows <- lapply(seq_len(nrow(rows)), function(k) {
            c(rows$time_start[[k]], rows$time_stop[[k]])
        })
        ids <- unique(job$links$site_id[
            job$links$lon == site$lon[[1L]] & job$links$lat == site$lat[[1L]]
        ])
        sites <- data.frame(
            site_id = ids,
            lon = site$lon[[1L]],
            lat = site$lat[[1L]]
        )
        receive <- function(chunk) {
            counter <<- counter + 1L
            native_values <<- native_values + nrow(chunk$values)
            chunk$open_seconds <- if (counter == 1L) opened else 0
            path <- file.path(job$inbox, sprintf("block-%08d.rds", counter))
            if (counter == 1L) {
                chunk$demands <- demands
            }
            store__extract_cache_write(path, chunk)
            expected <<- chunk$contract
            store_write_json_atomic(
                list(blocks = counter),
                job$subset_progress,
                auto_unbox = TRUE
            )
        }
        # Only metadata work since this site's start belongs to this phase;
        # previous weather reads must never be charged again as metadata.
        metadata_began <- proc.time()[["elapsed"]]
        receive_metadata <- function(info) {
            metadata_count <<- metadata_count + 1L
            # This site's descriptor cannot certify another city's selection.
            # Publish only its demands here; first-block and final receipts still
            # retain the complete source plan for interrupted/forced refreshes.
            info$demands <- demands[
                demands$lon == site$lon[[1L]] & demands$lat == site$lat[[1L]]
            ]
            info$open_seconds <- if (metadata_count == 1L) opened else 0
            info$metadata_seconds <- proc.time()[["elapsed"]] -
                metadata_began +
                if (metadata_count == 1L) planning_seconds else 0
            store__extract_cache_write(
                file.path(
                    job$inbox,
                    sprintf("selection-%08d.rds", metadata_count)
                ),
                info
            )
        }
        selection <- dataset__read_neighborhood(
            ds,
            job$variable_id,
            sites,
            windows,
            receive,
            completed = completed,
            expected_contract = expected,
            # Verify the endpoint against all prior required intervals once.
            # Further cities share this same open, immutable source connection.
            expected_bounds = if (i == 1L) job$expected_bounds else NULL,
            max_values = job$max_values,
            on_metadata = receive_metadata,
            split_dap_read = !is.null(job$replica_identity)
        )
        neighborhoods[[i]] <- selection$neighborhoods
    }
    list(
        open_seconds = opened,
        elapsed_seconds = proc.time()[["elapsed"]] - began,
        native_values = native_values,
        blocks = counter,
        demands = demands,
        contract = expected,
        neighborhoods = unique(data.table::rbindlist(
            neighborhoods,
            fill = TRUE
        ))
    )
}

# Select candidates from recent actual demand reads on this client only.
opendap__rank <- function(
    candidates,
    attempts,
    client,
    now = as.double(Sys.time())
) {
    data_node_ranking__rank_opendap_candidates(
        candidates = candidates,
        attempts = attempts,
        client = client,
        now = now
    )
}

# Compute a finite deadline from actual failed reads after the last success.
# Native DAP and I/O errors are ambiguous for one File. Corroborate them across
# three distinct Files before cooling a node, excluding known File absences.
opendap__cooldown_deadline <- function(
    rows,
    seconds,
    node = FALSE,
    now = as.double(Sys.time())
) {
    data_node_ranking__cooldown_deadline(
        rows = rows,
        seconds = seconds,
        node = node,
        now = now
    )
}

# Return one eligibility deadline per candidate in its original order. The
# existing attempt ledger is the durable, client-specific source of truth;
# transport partition sizes never become part of raw data or cooldown identity.
opendap__cooling_until <- function(
    candidates,
    attempts,
    client,
    seconds,
    now = as.double(Sys.time())
) {
    data_node_ranking__cooling_until(
        candidates = candidates,
        attempts = attempts,
        client = client,
        seconds = seconds,
        now = now
    )
}

# Allow one recovery read on a corroborated failed node until actual native
# values succeed. Reconstruct the last failure cycle at its own observation
# time so expiration does not erase the evidence needed for recovery admission.
opendap__recovery_limits <- function(
    candidates,
    attempts,
    client,
    seconds,
    workers,
    now = as.double(Sys.time())
) {
    data_node_ranking__recovery_limits(
        candidates = candidates,
        attempts = attempts,
        client = client,
        seconds = seconds,
        workers = workers,
        now = now
    )
}

# Separate transport failures from metadata conflicts and implementation errors.
# Only actual transport failures contribute to data-node reliability ranking.
opendap__failure_kind <- function(error) {
    message <- if (inherits(error, "condition")) {
        conditionMessage(error)
    } else {
        error
    }
    if (length(message) != 1L || is.na(message)) {
        return("completion")
    }
    # Keep the native parser's exact rejection retryable without accepting
    # its invalid values or masking unrelated implementation/identity errors.
    if (identical(message, "Invalid offsets for CF time coordinate.")) {
        return("source_coordinate")
    }
    if (
        grepl(
            "Replica|identity|unsupported|require rectilinear|Variable.*absent|not expose|missing required",
            message,
            ignore.case = TRUE
        )
    ) {
        return("source_metadata")
    }
    if (
        grepl(
            "NetCDF:|curl|OPeNDAP connection|execution deadline|timed out|connection reset|Could not connect|Failed to connect|Could not resolve",
            message,
            ignore.case = TRUE
        )
    ) {
        return("transport")
    }
    "internal"
}

# A source job result or failure becomes a small observation, never a new case.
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
    error_kind = opendap__failure_kind(error)
) {
    row <- data.frame(
        source_key = job$source_key,
        url = job$url,
        data_node = job$data_node,
        client = client,
        observed_at = as.double(Sys.time()),
        open_seconds = open_seconds,
        elapsed_seconds = elapsed_seconds,
        native_values = native_values,
        success = success,
        error = error,
        error_kind = error_kind
    )
    ddb_append_table(store__conn(store), "subset_attempts", row)
}

# Commit immutable native selection evidence independently of weather blocks.
# The caller remains the single writer; a failed transaction preserves all
# earlier demand receipts, raw blocks and pinned native identities.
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
    existing <- store_catalog__subset_source_rows(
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

# Publish caller-owned completed blocks and their real data-read observations.
opendap__drain <- function(store, state, client) {
    if (is.null(state$job)) {
        return(invisible(FALSE))
    }
    changed <- FALSE
    selections <- list.files(
        state$job$inbox,
        "^selection-[0-9]+[.]rds$",
        full.names = TRUE
    )
    for (path in selections) {
        if (!file.exists(paste0(path, ".json"))) {
            next
        }
        if (!store__extract_cache_available(path)) {
            stop(
                "A received native selection failed its local checksum.",
                call. = FALSE
            )
        }
        opendap__save_metadata(store, state$job, readRDS(path))
        if (isTRUE(state$job$publish_metadata)) {
            state$coverage_changed <- TRUE
        }
        unlink(c(path, paste0(path, ".json")))
    }
    paths <- list.files(
        state$job$inbox,
        pattern = "^block-[0-9]+[.]rds$",
        full.names = TRUE
    )
    for (path in paths) {
        if (!file.exists(paste0(path, ".json"))) {
            next
        }
        receipt <- tryCatch(
            jsonlite::read_json(paste0(path, ".json"), simplifyVector = TRUE),
            error = function(error) NULL
        )
        if (
            !is.list(receipt) || !identical(receipt$sha256, checksum_file(path))
        ) {
            stop(
                "A received raw block failed its local checksum.",
                call. = FALSE
            )
        }
        chunk <- readRDS(path)
        received <- list(chunk = chunk, sha256 = receipt$sha256)
        if (opendap__commit(store, state$job, path, state$progress, received)) {
            changed <- state$coverage_changed <- TRUE
            opendap__attempt(
                store,
                state$job,
                client,
                TRUE,
                open_seconds = chunk$open_seconds,
                elapsed_seconds = chunk$read_slices$elapsed_seconds,
                native_values = nrow(chunk$values),
                error_kind = "data"
            )
        }
    }
    invisible(changed)
}

# Record a source state with a conditional identity instead of mutating readers.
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

# Use a dedicated source-pool job for supplementary directory lookup, so a slow
# index never blocks the owner's result collection or worker deadline checks.
opendap__discover <- function(job) {
    opendap__access_plan(job$files, expand = TRUE)
}

# Complete only the original unsliced File query, reusing normal pagination
# and its unchanged constraints. The owned pool bounds unavailable indexes.
opendap__complete_directory <- function(job) {
    files <- job$files
    files_node <- query_result__index_node(files)
    files_param <- query_result__parameter(files)
    result <- query_result__collect_batched(
        files_node,
        files_param,
        facet = "dataset_id",
        required_fields = EsgResultFile$private_fields$required_fields,
        all = TRUE,
        limit = query_param__value(files_param$limit()),
        progress = FALSE
    )
    result$response$response$docs <- result$docs
    list(
        index_node = files_node,
        parameter = result$parameter$state(),
        response = result$response,
        context = result$context
    )
}

# A completed directory must retain every known pinned source and its content
# evidence. An index that drops or replaces known inputs cannot certify scope.
opendap__completed_files <- function(record, known) {
    files <- query_result__new(
        EsgResultFile,
        record$index_node,
        query_param__as_store(record$parameter),
        record$response,
        context = record$context
    )
    if (
        !isTRUE(opendap__directory(files$selection())$directory_complete) ||
            anyDuplicated(files$id) ||
            files$count() < known$selection()$source_num_found
    ) {
        return(NULL)
    }
    prior <- opendap__access_plan(known, expand = FALSE)
    current <- opendap__access_plan(files, expand = FALSE)
    if (nrow(prior)) {
        g_p <- collapse::GRP(prior$source_key, sort = FALSE)
        g_c <- if (nrow(current)) {
            collapse::GRP(current$source_key, sort = FALSE)
        } else {
            NULL
        }
        c_keys <- if (is.null(g_c)) character() else g_c$groups[[1L]]
        c_pos <- collapse::fmatch(g_p$groups[[1L]], c_keys)
        if (anyNA(c_pos)) {
            return(NULL)
        }
        p_first <- g_p$group.starts
        c_splits <- collapse::gsplit(
            seq_len(nrow(current)),
            g_c,
            use.g.names = FALSE
        )

        p_ver <- as.character(prior$version)
        p_csum <- tolower(as.character(prior$checksum))
        p_calgo <- tolower(as.character(prior$checksum_type))
        p_sz <- suppressWarnings(as.numeric(prior$size))

        c_ver <- as.character(current$version)
        c_csum <- tolower(as.character(current$checksum))
        c_calgo <- tolower(as.character(current$checksum_type))
        c_sz <- suppressWarnings(as.numeric(current$size))

        for (k in seq_along(p_first)) {
            if (
                any(
                    !query_result__compatible_vecs(
                        p_first[[k]],
                        c_splits[[c_pos[[k]]]],
                        p_ver,
                        p_csum,
                        p_calgo,
                        p_sz,
                        c_ver,
                        c_csum,
                        c_calgo,
                        c_sz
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
    files
}

opendap__file_verified <- function(path, sha256) {
    file.exists(path) && identical(checksum_file(path), sha256)
}

opendap__env_has <- function(keys, env) {
    vapply(keys, exists, logical(1L), envir = env, inherits = FALSE)
}

opendap__source_complete <- function(
    conn,
    links,
    key,
    blocks,
    demands = store_catalog__subset_source_rows(conn, "subset_demands", key),
    membership = store_catalog__subset_source_rows(
        conn,
        "subset_neighborhoods",
        key
    )
) {
    all(opendap__coverage(links, demands, membership, blocks)$complete)
}

opendap__resolve_directory <- function(files, dest, discover) {
    needed <- discover &&
        isTRUE(query_result__raw_context(files)$directory_collection) &&
        identical(
            opendap__directory(files$selection())$directory_complete,
            FALSE
        )
    path <- NULL
    if (needed) {
        # This cache belongs to the original query and exact initial records.
        # A repeat of that original partial input reuses its frozen completion.
        # Live S7 class environments can change after unrelated dispatch; only
        # the existing plain persistence payload identifies query constraints.
        identity <- checksum_bytes(
            serialize(
                list(
                    query_result__index_node(files),
                    query_result__parameter(files)$serialize(type = "list"),
                    as.data.frame(files$to_data_table()),
                    files$selection()
                ),
                NULL,
                version = 3L
            ),
            "sha256"
        )
        path <- file.path(
            dest,
            "subsets",
            paste0("directory-", identity, ".rds")
        )
        if (store__extract_cache_available(path)) {
            completed <- opendap__completed_files(readRDS(path), files)
            if (!is.null(completed)) {
                files <- completed
                needed <- FALSE
            } else {
                cli::cli_warn(
                    "Ignoring a saved File directory that does not preserve the original query scope."
                )
            }
        } else if (file.exists(path)) {
            cli::cli_warn(
                "Ignoring invalid saved File directory: checksum verification failed."
            )
        }
    }
    list(files = files, needed = needed, path = path)
}

# Load persisted verified alternate replicas from the store catalog.
opendap__load_verified_replicas <- function(conn, source_keys = NULL) {
    if (!"subset_verified_replicas" %in% ddb_list_tables(conn)) {
        return(NULL)
    }
    rows <- store_catalog__subset_read_table(
        conn,
        "subset_verified_replicas",
        source_keys
    )
    if (!nrow(rows)) {
        return(NULL)
    }
    data.table::as.data.table(rows)
}

# Reconstruct candidate rows from subset_candidates and subset_content when
# resuming a store seeded without a saved EsgResultFile snapshot.
opendap__saved_candidates <- function(conn) {
    cand <- data.table::as.data.table(ddb_read_table(conn, "subset_candidates"))
    if (!nrow(cand)) {
        return(cand)
    }
    cont <- data.table::as.data.table(ddb_read_table(conn, "subset_content"))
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

# Reconstruct request rows from subset_links when resuming a store that has no
# saved requests payload (e.g., seeded via import_subset_blocks()).
opendap__saved_requests <- function(conn) {
    links <- data.table::as.data.table(ddb_read_table(conn, "subset_links"))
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

opendap__record_run <- function(dest, requests, files, candidates, config) {
    run_id <- basename(tempfile("run-", tmpdir = file.path(dest, "subsets")))
    ns <- environment(opendap__fetch)
    impl_names <- c(
        ls(ns, pattern = "^opendap__"),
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
                store__hash,
                lapply(impl_names, function(nm) body(get(nm, envir = ns))),
                quote = TRUE
            )
        )
    )
    run_id
}

# Persist immutable run inputs (EsgResultFile snapshot + requests RDS) and
# register the run in subset_runs so EsgStore$resume_subset() can restart it.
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
    run_id <- opendap__record_run(dest, req_df, files, candidates, config)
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

# Update a subset_runs row status and completion flags transactionally.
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

opendap__init_states <- function(ctx, keys, links, prior_candidates) {
    # This startup snapshot precedes source work and is immutable during state
    # initialization. Read the selected sources once, then use GRP+gsplit slices;
    # later read completions query their own newly committed source rows afresh.
    states <- stats::setNames(vector("list", length(keys)), keys)
    if (!length(keys)) {
        return(states)
    }

    saved_blocks <- ctx$reusable(opendap__valid_blocks(ctx$store, keys))
    saved_demands <- store_catalog__subset_source_rows(
        ctx$conn,
        "subset_demands",
        keys
    )
    saved_membership <- store_catalog__subset_source_rows(
        ctx$conn,
        "subset_neighborhoods",
        keys
    )

    valid_url_idx <- collapse::whichv(
        !is.na(ctx$candidates$url) & grepl("^https?://", ctx$candidates$url),
        TRUE
    )
    valid_cands <- if (length(valid_url_idx)) {
        collapse::ss(ctx$candidates, valid_url_idx, check = FALSE)
    } else {
        ctx$candidates[0L]
    }

    group_by_sk <- function(tbl) {
        if (is.null(tbl) || !nrow(tbl)) {
            return(list(keys = character(), splits = list(), empty = tbl))
        }
        ok <- collapse::whichNA(tbl$source_key, invert = TRUE)
        if (!length(ok)) {
            return(list(keys = character(), splits = list(), empty = tbl[0L]))
        }
        g <- collapse::GRP(tbl$source_key[ok], sort = FALSE)
        list(
            keys = g$groups[[1L]],
            splits = collapse::gsplit(ok, g, use.g.names = FALSE),
            empty = tbl[0L]
        )
    }
    slice_grp <- function(tbl, g_info, pos) {
        if (is.na(pos)) {
            data.table::as.data.table(data.table::copy(g_info$empty))
        } else {
            data.table::as.data.table(data.table::copy(
                collapse::ss(tbl, g_info$splits[[pos]], check = FALSE)
            ))
        }
    }

    g_links <- group_by_sk(links)
    g_cands <- group_by_sk(valid_cands)
    g_prior <- group_by_sk(prior_candidates)
    g_blocks <- group_by_sk(saved_blocks)
    g_demands <- group_by_sk(saved_demands)
    g_member <- group_by_sk(saved_membership)

    p_links <- collapse::fmatch(keys, g_links$keys)
    p_cands <- collapse::fmatch(keys, g_cands$keys)
    p_prior <- collapse::fmatch(keys, g_prior$keys)
    p_blocks <- collapse::fmatch(keys, g_blocks$keys)
    p_demands <- collapse::fmatch(keys, g_demands$keys)
    p_member <- collapse::fmatch(keys, g_member$keys)

    rec_idx <- if (!is.null(ctx$files)) {
        cand_sk_ok <- collapse::whichNA(
            ctx$candidates$source_key,
            invert = TRUE
        )
        if (length(cand_sk_ok)) {
            m <- collapse::fmatch(keys, ctx$candidates$source_key[cand_sk_ok])
            ctx$candidates$record_index[cand_sk_ok[m]]
        } else {
            rep(NA_integer_, length(keys))
        }
    } else {
        NULL
    }

    for (i in seq_along(keys)) {
        key <- keys[[i]]
        state <- new.env(parent = emptyenv())
        state$key <- key
        state$progress <- ctx$progress
        state$links <- slice_grp(links, g_links, p_links[[i]])
        demand <- data.table::as.data.table(data.table::copy(
            collapse::funique(
                collapse::ss(
                    state$links,
                    j = c("lon", "lat", "time_start", "time_stop"),
                    check = FALSE
                ),
                sort = FALSE
            )
        ))
        data.table::setorderv(demand, names(demand))
        state$signature <- store__hash(
            "raw-demand-v1",
            key,
            as.data.frame(demand)
        )
        state$candidates <- slice_grp(valid_cands, g_cands, p_cands[[i]])
        # Reuse previously discovered endpoint inventory only under the exact
        # pinned source identity; directory rows never create a new demand.
        known <- slice_grp(prior_candidates, g_prior, p_prior[[i]])
        if (nrow(known) && nrow(state$candidates)) {
            inherited <- dataset__set_cols(
                data.table::as.data.table(data.table::copy(
                    state$candidates[rep.int(1L, nrow(known))]
                )),
                as.list(known)
            )
            state$candidates <- unique(
                data.table::rbindlist(
                    list(state$candidates, inherited),
                    fill = TRUE
                ),
                by = "candidate_id"
            )
        }
        state$record <- if (!is.null(ctx$files)) {
            ctx$files$slice(rec_idx[[i]])
        } else {
            NULL
        }
        state$ticket <- state$job <- state$result <- state$error <- NULL
        state$tried <- new.env(hash = TRUE, parent = emptyenv())
        state$ranked <- NULL
        state$history_revision <- -1L
        state$round <- 0L
        state$discovered <- !ctx$discover
        state$finished <- state$complete <- FALSE
        complete <- slice_grp(saved_blocks, g_blocks, p_blocks[[i]])
        if (nrow(complete)) {
            state$complete <- opendap__source_complete(
                ctx$conn,
                state$links,
                key,
                complete,
                demands = slice_grp(saved_demands, g_demands, p_demands[[i]]),
                membership = slice_grp(
                    saved_membership,
                    g_member,
                    p_member[[i]]
                )
            )
            state$finished <- state$complete
        }
        # A checked publication can finish after the prior owner exited while
        # its job still said running. Receipt coverage is authoritative locally.
        if (state$finished) {
            opendap__job_state(
                ctx$store,
                key,
                state$signature,
                "done",
                contract = if (nrow(complete)) {
                    complete$contract[[1L]]
                } else {
                    NA_character_
                }
            )
        }
        states[[key]] <- state
    }
    states
}

opendap__collect_ticket <- function(ctx, state) {
    if (inherits(state$ticket$error, "error")) {
        stop(state$ticket$error)
    }
    on.exit({
        state$ticket <- state$job <- NULL
    })
    if (identical(state$job$kind, "discover")) {
        state$discovered <- TRUE
        if (is.null(state$error) && nrow(state$result)) {
            additions <- state$result[state$result$source_key == state$key]
            opendap__record_content(ctx$conn, additions)
            opendap__register_candidates(ctx$conn, additions)
            state$candidates <- unique(
                data.table::rbindlist(
                    list(state$candidates, additions),
                    fill = TRUE
                ),
                by = "candidate_id"
            )
            state$ranked <- NULL
        }
        return(FALSE)
    }
    err_msg <- if (is.null(state$error)) {
        NA_character_
    } else {
        conditionMessage(state$error)
    }
    opendap__attempt(
        ctx$store,
        state$job,
        ctx$client,
        is.null(state$error),
        err_msg,
        state$result
    )
    if (
        !is.null(state$error) &&
            opendap__failure_kind(state$error) == "internal"
    ) {
        stop(state$error)
    }
    if (is.null(state$error)) {
        opendap__save_demands(ctx$conn, state$result$demands, ctx$dest)
        opendap__save_membership(
            ctx$conn,
            state$key,
            state$result$neighborhoods
        )
    }
    # Recheck a failed attempt only if it published coverage evidence.
    # This also recognizes a transport failure after the last commit.
    blocks <- NULL
    if (is.null(state$error) || state$coverage_changed) {
        blocks <- ctx$reusable(opendap__valid_blocks(ctx$store, state$key))
        state$complete <- opendap__source_complete(
            ctx$conn,
            state$links,
            state$key,
            blocks
        )
    }
    if (!is.null(state$error) && state$complete) {
        opendap__job_state(
            ctx$store,
            state$key,
            state$signature,
            "failed",
            err_msg
        )
        state$finished <- TRUE
    } else if (is.null(state$error)) {
        if (!state$complete) {
            opendap__job_state(
                ctx$store,
                state$key,
                state$signature,
                "failed",
                "No native values in the requested windows."
            )
            state$finished <- TRUE
            return(TRUE)
        }
        contract <- if (nrow(blocks)) {
            unique(blocks$contract)[[1L]]
        } else {
            NA_character_
        }
        store__extract_cache_write(
            file.path(
                ctx$dest,
                "subsets",
                paste0("sites-", state$signature, ".rds")
            ),
            list(neighborhoods = state$result$neighborhoods)
        )
        opendap__job_state(
            ctx$store,
            state$key,
            state$signature,
            "done",
            contract = contract
        )
        state$finished <- TRUE
    }
    TRUE
}

opendap__select_candidate <- function(ctx, state, states) {
    available <- state$candidates[
        !opendap__env_has(state$candidates$candidate_id, state$tried)
    ]
    if (!nrow(available)) {
        if (!state$discovered) {
            return(list(kind = "discover", row = state$candidates[0L]))
        }
        if (state$round < ctx$retries && nrow(state$candidates)) {
            state$round <- state$round + 1L
            state$tried <- new.env(hash = TRUE, parent = emptyenv())
            return(NULL)
        }
        err <- if (is.null(state$error)) {
            "No compatible OPeNDAP candidate."
        } else {
            conditionMessage(state$error)
        }
        opendap__job_state(ctx$store, state$key, state$signature, "failed", err)
        state$finished <- TRUE
        return(NULL)
    }
    occupied <- vapply(
        Filter(
            function(s) {
                !is.null(s$ticket) &&
                    s$ticket$status == "pending" &&
                    identical(s$job$kind, "read")
            },
            states
        ),
        function(s) s$job$data_node,
        character(1L)
    )
    slots <- vapply(
        available$data_node,
        function(node) sum(occupied == node),
        integer(1L)
    )
    attempts <- ctx$attempt_history()
    # Recovery limits change only when evidence changes. Node-slot
    # waits must not rescan every failed task for every queued File.
    if (ctx$recovery_revision != ctx$history_revision) {
        nodes <- data.table::data.table(
            data_node = unique(c(ctx$candidates$data_node, attempts$data_node))
        )
        ctx$recovery_nodes <- stats::setNames(
            opendap__recovery_limits(
                nodes,
                attempts,
                ctx$client,
                ctx$replica_cooldown,
                ctx$node_workers
            ),
            nodes$data_node
        )
        ctx$recovery_revision <- ctx$history_revision
    }
    limits <- unname(ctx$recovery_nodes[available$data_node])
    limits[is.na(limits)] <- as.integer(ctx$node_workers)
    available <- available[slots < limits]
    if (!nrow(available)) {
        return(NULL)
    }
    if (
        is.null(state$ranked) || state$history_revision != ctx$history_revision
    ) {
        state$ranked <- opendap__rank(state$candidates, attempts, ctx$client)
        state$cooling_until <- opendap__cooling_until(
            state$ranked,
            attempts,
            ctx$client,
            ctx$replica_cooldown
        )
        state$history_revision <- ctx$history_revision
    }
    untried <- !opendap__env_has(state$ranked$candidate_id, state$tried)
    ready <- state$cooling_until <= as.double(Sys.time())
    if (!any(untried & ready)) {
        if (!state$discovered) {
            # Cooling known URLs is not evidence that no other
            # compatible Replica exists in the published catalogue.
            return(list(kind = "discover", row = state$candidates[0L]))
        }
        # No worker sleeps through cooling. Keep the missing
        # source explicit for a later call after the deadline.
        deadline <- format(
            as.POSIXct(
                min(state$cooling_until[untried]),
                origin = "1970-01-01",
                tz = "UTC"
            ),
            usetz = TRUE
        )
        opendap__job_state(
            ctx$store,
            state$key,
            state$signature,
            "failed",
            paste0(
                "Compatible OPeNDAP replicas are cooling until ",
                deadline,
                "."
            )
        )
        state$finished <- TRUE
        return(NULL)
    }
    available <- state$ranked[
        untried & ready & state$ranked$candidate_id %in% available$candidate_id
    ]
    if (!nrow(available)) {
        return(NULL)
    }
    list(kind = "read", row = available[1L])
}

opendap__submit_job <- function(ctx, pool, state, choice) {
    kind <- choice$kind
    row <- choice$row
    has_row <- nrow(row) > 0L
    inbox <- tempfile(pattern = "attempt-", tmpdir = file.path(ctx$dest, "tmp"))
    dir.create(inbox)
    identity <- opendap__saved_identity(ctx$conn, state$key)
    job <- list(
        source_key = state$key,
        publish_metadata = ctx$resume ||
            !nrow(store_catalog__subset_source_rows(
                ctx$conn,
                "subset_blocks",
                state$key
            )),
        kind = kind,
        dest = ctx$dest,
        url = if (has_row) row$url[[1L]] else NA_character_,
        data_node = if (has_row) row$data_node[[1L]] else NA_character_,
        variable_id = if (has_row) row$variable_id[[1L]] else NA_character_,
        links = state$links,
        completed = ctx$reusable(opendap__valid_blocks(ctx$store, state$key)),
        max_values = ctx$max_values,
        expected_bounds = identity$bounds,
        contract = identity$contract,
        inbox = inbox,
        subset_progress = file.path(inbox, "progress.json"),
        began = as.double(Sys.time()),
        files = if (kind == "discover") state$record else NULL
    )
    if (kind == "read") {
        state$tried[[row$candidate_id[[1L]]]] <- TRUE
        proof <- if (!is.null(ctx$verified_replicas)) {
            which(
                ctx$verified_replicas$source_key == state$key &
                    ctx$verified_replicas$url == job$url
            )
        } else {
            integer()
        }
        if (length(proof)) {
            col_or_na <- function(df, name) {
                if (name %in% names(df)) {
                    as.character(df[[name]][[1L]])
                } else {
                    NA_character_
                }
            }
            replica_id <- c(
                source_id = col_or_na(row, "source_id"),
                experiment_id = col_or_na(row, "experiment_id"),
                variant_label = col_or_na(row, "member_id"),
                grid_label = col_or_na(row, "grid_label"),
                table_id = col_or_na(row, "table_id"),
                tracking_id = ctx$verified_replicas$tracking_id[[proof[[1L]]]]
            )
            job$replica_identity <- replica_id[
                !is.na(replica_id) & nzchar(replica_id)
            ]
        }
    }
    state$job <- job
    state$result <- state$error <- NULL
    state$ticket <- local({
        target <- state
        pool$submit(
            list(job),
            if (kind == "read") opendap__read_source else opendap__discover,
            collect = function(job, value) target$result <- value,
            on_error = function(job, error) target$error <- error
        )
    })
    state$coverage_changed <- FALSE
    opendap__job_state(ctx$store, state$key, state$signature, "running")
}

opendap__run_pool <- function(
    ctx,
    states,
    resolved,
    files,
    workers,
    timeout,
    session
) {
    pool <- directory_ticket <- directory_result <- directory_error <- NULL
    completed_call <- FALSE
    on.exit(
        if (!is.null(pool)) {
            if (is.null(session)) {
                pool$close(force = TRUE)
            } else if (!completed_call) {
                session$reset()
            }
        },
        add = TRUE
    )
    has_pending <- function() {
        any(!vapply(states, function(s) s$finished, logical(1L)))
    }
    if (resolved$needed || has_pending()) {
        pool <- if (is.null(session)) {
            source__pool(workers, timeout = timeout)
        } else {
            session$acquire(workers, timeout)
        }
    }
    # Each state has at most one active attempt. Queue only available worker
    # slots rather than serializing every File record into an unbounded queue.
    while (
        has_pending() ||
            (resolved$needed &&
                (is.null(directory_ticket) ||
                    directory_ticket$status == "pending"))
    ) {
        active <- 0L
        for (state in states) {
            if (!is.null(state$ticket)) {
                ctx$history_dirty <- isTRUE(opendap__drain(
                    ctx$store,
                    state,
                    ctx$client
                )) ||
                    ctx$history_dirty
            }
        }
        pool$poll()
        for (state in states) {
            if (is.null(state$ticket)) {
                next
            }
            ctx$history_dirty <- isTRUE(opendap__drain(
                ctx$store,
                state,
                ctx$client
            )) ||
                ctx$history_dirty
            if (state$ticket$status == "pending") {
                active <- active + 1L
                next
            }
            ctx$history_dirty <- opendap__collect_ticket(ctx, state) ||
                ctx$history_dirty
        }
        for (state in states[order(vapply(
            states,
            function(s) s$round,
            integer(1L)
        ))]) {
            if (active >= workers) {
                break
            }
            if (state$finished || !is.null(state$ticket)) {
                next
            }
            choice <- opendap__select_candidate(ctx, state, states)
            if (is.null(choice)) {
                next
            }
            opendap__submit_job(ctx, pool, state, choice)
            active <- active + 1L
        }
        # Known reads enter the existing queue first. With one worker the
        # index waits behind them; spare workers can complete pages concurrently.
        if (resolved$needed && is.null(directory_ticket)) {
            directory_ticket <- pool$submit(
                list(list(source_key = "directory", files = files)),
                opendap__complete_directory,
                collect = function(job, value) directory_result <<- value,
                on_error = function(job, error) directory_error <<- error
            )
        }
        Sys.sleep(.02)
    }
    if (!is.null(pool)) {
        if (is.null(session)) {
            pool$close()
            pool <- NULL
        } else {
            stopifnot(pool$idle())
        }
    }
    completed_call <- TRUE
    list(directory_result = directory_result, directory_error = directory_error)
}

# Validate shared OPeNDAP subset acquisition arguments before locking or opening.
opendap__validate_fetch_args <- function(
    workers,
    resume,
    timeout,
    retries,
    discover,
    network_id,
    node_workers,
    max_values,
    replica_cooldown,
    session
) {
    checkmate::assert_int(max_values, lower = 4L)
    checkmate::assert_number(
        replica_cooldown,
        lower = 0,
        upper = 3600,
        finite = TRUE
    )
    checkmate::assert_count(workers, positive = TRUE)
    checkmate::assert_count(node_workers, positive = TRUE)
    checkmate::assert_flag(resume)
    checkmate::assert_count(retries)
    checkmate::assert_flag(discover)
    checkmate::assert_string(network_id)
    if (!is.null(session)) {
        stopifnot(inherits(session, "epwshiftr_subset_session"))
        session$validate(workers, timeout)
    }
    invisible(NULL)
}

# Keep the public orchestration small by reusing Store writes and source__pool.
opendap__fetch <- function(
    files,
    requests,
    dest,
    workers = 4L,
    resume = TRUE,
    timeout = 180,
    retries = 2L,
    discover = TRUE,
    network_id = "default",
    node_workers = 2L,
    progress = NULL,
    max_values = DATASET_REQUEST_MAX_VALUES,
    replica_cooldown = 0,
    session = NULL,
    verified_replicas = NULL
) {
    opendap__validate_fetch_args(
        workers = workers,
        resume = resume,
        timeout = timeout,
        retries = retries,
        discover = discover,
        network_id = network_id,
        node_workers = node_workers,
        max_values = max_values,
        replica_cooldown = replica_cooldown,
        session = session
    )
    if (is.null(progress)) {
        progress <- new.env(hash = TRUE, parent = emptyenv())
    }
    dest <- store_abs_path(path.expand(dest), getwd())
    dir.create(
        file.path(dest, "subsets"),
        recursive = TRUE,
        showWarnings = FALSE
    )
    state__with_lock(
        file.path(dest, "manifest.duckdb"),
        local({
            store <- opendap__open(dest)
            on.exit(store$close(), add = TRUE)
            opendap__fetch_locked(
                files = files,
                requests = requests,
                dest = dest,
                store = store,
                workers = workers,
                resume = resume,
                timeout = timeout,
                retries = retries,
                discover = discover,
                network_id = network_id,
                node_workers = node_workers,
                progress = progress,
                max_values = max_values,
                replica_cooldown = replica_cooldown,
                session = session,
                verified_replicas = verified_replicas
            )
        })
    )
}

# Execute subset acquisition under an already-held manifest lock, reusing the
# open EsgStore across directory-completion phases without lock re-acquisition.
opendap__fetch_locked <- function(
    files,
    requests,
    dest,
    store,
    workers = 4L,
    resume = TRUE,
    timeout = 180,
    retries = 2L,
    discover = TRUE,
    network_id = "default",
    node_workers = 2L,
    progress = NULL,
    max_values = DATASET_REQUEST_MAX_VALUES,
    replica_cooldown = 0,
    session = NULL,
    verified_replicas = NULL
) {
    # With resume=FALSE, a new public invocation ignores earlier coverage.
    # Its own committed block identities survive endpoint retries and
    # directory-completion phases.
    if (is.null(progress)) {
        progress <- new.env(hash = TRUE, parent = emptyenv())
    }
    conn <- store__conn(store)
    resolved <- if (!is.null(files)) {
        opendap__resolve_directory(files, dest, discover)
    } else {
        list(files = NULL, needed = FALSE, path = NULL)
    }
    files <- resolved$files
    incoming_replicas <- opendap_recovery__validate_replicas(verified_replicas)
    if (!is.null(files)) {
        base_candidates <- opendap__access_plan(files, expand = FALSE)
        if (!is.null(incoming_replicas)) {
            opendap_recovery__add_replicas(
                files,
                base_candidates,
                incoming_replicas
            )
        }
        saved_replicas <- opendap__load_verified_replicas(
            conn,
            unique(base_candidates$source_key)
        )
        effective_replicas <- opendap_recovery__merge_replicas(
            saved_replicas,
            incoming_replicas
        )
        candidates <- opendap_recovery__add_replicas(
            files,
            base_candidates,
            effective_replicas
        )
    } else {
        base_candidates <- opendap__saved_candidates(conn)
        checkmate::assert_data_frame(requests, min.rows = 1L)
        if (!nrow(base_candidates)) {
            stop(
                "No subset acquisition state found in this store.",
                call. = FALSE
            )
        }
        req_selectors <- intersect(
            c(
                "source_id",
                "experiment_id",
                "member_id",
                "grid_label",
                "table_id",
                "variable_id",
                "version",
                "source_key"
            ),
            names(requests)
        )
        missing_selectors <- setdiff(req_selectors, names(base_candidates))
        if (length(missing_selectors)) {
            stop(
                sprintf(
                    "Resuming with request selector column(s) (%s) requires `files` or a saved EsgResultFile snapshot.",
                    paste(missing_selectors, collapse = ", ")
                ),
                call. = FALSE
            )
        }
        saved_replicas <- opendap__load_verified_replicas(
            conn,
            unique(base_candidates$source_key)
        )
        if (!is.null(incoming_replicas)) {
            if (is.null(saved_replicas)) {
                stop(
                    "Verified replica requires an EsgResultFile catalog when not already recorded in the store.",
                    call. = FALSE
                )
            }
            saved_keys <- paste(
                saved_replicas$source_key,
                saved_replicas$url,
                sep = "\r"
            )
            incoming_keys <- paste(
                incoming_replicas$source_key,
                incoming_replicas$url,
                sep = "\r"
            )
            if (any(!incoming_keys %in% saved_keys)) {
                stop(
                    "Verified replica requires an EsgResultFile catalog when not already recorded in the store.",
                    call. = FALSE
                )
            }
        }
        effective_replicas <- opendap_recovery__merge_replicas(
            saved_replicas,
            incoming_replicas
        )
        candidates <- opendap_recovery__add_replicas(
            NULL,
            base_candidates,
            effective_replicas
        )
    }
    links <- opendap__requests(requests, candidates)
    opendap__record_content(conn, candidates)
    opendap_recovery__record_replicas(conn, effective_replicas)
    tx <- function(table, column, keys, rows) {
        list(table = table, column = column, keys = keys, rows = rows)
    }
    if (!is.null(files)) {
        directory <- opendap__directory(files$selection())
        directory_rows <- dataset__set_cols(
            data.table::data.table(request_id = requests$request_id),
            directory
        )
        # Publish provenance and links together: an interrupted replacement must not
        # pair a new directory claim with an earlier request's association rows.
        # Each request retains its originating directory, so a later complete but
        # unrelated selection cannot erase an earlier request's directory gap.
        store_catalog__replace_rows_tx(
            conn,
            list(
                tx(
                    "subset_directory",
                    "request_id",
                    directory_rows$request_id,
                    directory_rows
                ),
                tx(
                    "subset_links",
                    "request_id",
                    requests$request_id,
                    unique(links)
                )
            ),
            store = store
        )
    } else {
        saved_dir <- opendap__saved_directory(conn, requests$request_id)
        directory <- list(
            source_count = NA_integer_,
            source_num_found = NA_integer_,
            directory_complete = if (
                nrow(saved_dir) && !anyNA(saved_dir$directory_complete)
            ) {
                all(saved_dir$directory_complete)
            } else {
                NA
            }
        )
        store_catalog__replace_rows_tx(
            conn,
            list(
                tx(
                    "subset_links",
                    "request_id",
                    requests$request_id,
                    unique(links)
                )
            ),
            store = store
        )
    }
    prior_candidates <- opendap__register_candidates(conn, candidates)
    # Preserve the caller's exact selection and configuration independently of
    # mutable case links. Each run has checked provenance, including code identity.
    config <- list(
        workers = workers,
        node_workers = node_workers,
        max_values = max_values,
        replica_cooldown = replica_cooldown,
        resume = resume,
        timeout = timeout,
        retries = retries,
        discover = discover,
        network_id = network_id
    )
    run_id <- opendap__save_run(
        store = store,
        conn = conn,
        dest = dest,
        requests = requests,
        files = files,
        candidates = candidates,
        config = config,
        directory_complete = directory$directory_complete
    )
    run_finalized <- FALSE
    on.exit(
        if (!run_finalized && ddb_is_valid(conn)) {
            try(
                opendap__update_run_status(
                    conn,
                    run_id,
                    "failed",
                    FALSE,
                    directory$directory_complete
                ),
                silent = TRUE
            )
        },
        add = TRUE
    )
    ctx <- list2env(
        c(
            config,
            list(
                store = store,
                conn = conn,
                dest = dest,
                client = store__hash(Sys.info()[["nodename"]], network_id),
                candidates = candidates,
                files = files,
                progress = progress,
                verified_replicas = effective_replicas,
                history = NULL,
                history_dirty = TRUE,
                history_revision = 0L,
                recovery_revision = -1L,
                recovery_nodes = NULL,
                reusable = function(blocks) {
                    if (resume || !nrow(blocks)) {
                        blocks
                    } else {
                        blocks[opendap__env_has(blocks$block_id, progress)]
                    }
                }
            )
        ),
        parent = emptyenv()
    )
    # Reload persisted observations only after this owner appends new evidence.
    # Waiting on a node's occupied slots must not rematerialize the full ledger.
    ctx$attempt_history <- function() {
        if (ctx$history_dirty) {
            ctx$history <- ddb_read_table(conn, "subset_attempts")
            ctx$history_revision <- ctx$history_revision + 1L
            ctx$history_dirty <- FALSE
        }
        ctx$history
    }
    keys <- unique(links$source_key[!is.na(links$source_key)])
    # Save the source-local caller policy so closed-writer inspection can
    # compute eligibility from durable observations instead of parsing errors.
    store_catalog__replace_rows_tx(
        conn,
        list(tx(
            "subset_controls",
            "source_key",
            keys,
            data.frame(
                source_key = keys,
                client = rep(ctx$client, length(keys)),
                replica_cooldown = rep(replica_cooldown, length(keys)),
                observed_at = rep(as.double(Sys.time()), length(keys))
            )
        )),
        silent_rollback = TRUE
    )
    states <- opendap__init_states(ctx, keys, links, prior_candidates)
    pool_out <- opendap__run_pool(
        ctx,
        states,
        resolved,
        files,
        workers,
        timeout,
        session
    )
    # Only index transport failures remain directory gaps. Invalid metadata,
    # implementation errors and caller-owned publication errors stay explicit.
    if (
        !is.null(pool_out$directory_error) &&
            opendap__failure_kind(pool_out$directory_error) != "transport"
    ) {
        stop(pool_out$directory_error)
    }
    if (
        !is.null(pool_out$directory_result) && is.null(pool_out$directory_error)
    ) {
        completed <- opendap__completed_files(pool_out$directory_result, files)
        if (!is.null(completed)) {
            store__extract_cache_write(resolved$path, pool_out$directory_result)
            opendap__update_run_status(
                conn,
                run_id,
                "superseded",
                FALSE,
                directory$directory_complete
            )
            run_finalized <- TRUE
            # Reuse the same acquisition implementation and held lock for newly
            # found sources. Carry only this invocation's durable block
            # identities across phases; an attempted source never authorizes
            # reuse of its earlier cache.
            return(opendap__fetch_locked(
                files = completed,
                requests = requests,
                dest = dest,
                store = store,
                workers = workers,
                resume = resume,
                timeout = timeout,
                retries = retries,
                discover = discover,
                network_id = network_id,
                node_workers = node_workers,
                progress = progress,
                max_values = max_values,
                replica_cooldown = replica_cooldown,
                session = session,
                verified_replicas = verified_replicas
            ))
        }
    }
    complete_flag <- all(vapply(states, function(s) s$complete, logical(1L))) &&
        !anyNA(links$source_key)
    opendap__update_run_status(
        conn,
        run_id,
        if (complete_flag) "complete" else "incomplete",
        complete_flag,
        directory$directory_complete
    )
    run_finalized <- TRUE
    list(
        dest = dest,
        jobs = ddb_read_table(conn, "subset_jobs"),
        unmatched_requests = links[is.na(links$source_key)],
        directory_complete = directory$directory_complete,
        complete = complete_flag
    )
}

# Resume an interrupted or partial OPeNDAP subset acquisition from an open
# EsgStore using persisted subset_runs inputs or imported subset catalog tables.
opendap__resume_store <- function(
    store,
    files = NULL,
    requests = NULL,
    workers = NULL,
    resume = TRUE,
    timeout = NULL,
    retries = NULL,
    discover = NULL,
    network_id = NULL,
    node_workers = NULL,
    max_values = NULL,
    replica_cooldown = NULL,
    verified_replicas = NULL,
    session = NULL
) {
    checkmate::assert_r6(store, "EsgStore")
    checkmate::assert_flag(resume)
    if (!is.null(files) && !inherits(files, "EsgResultFile")) {
        stop("`files` must be an EsgResultFile object.", call. = FALSE)
    }
    discover_arg <- discover
    store__with_store_lock(store, {
        dest <- store$path
        conn <- opendap__adopt_pending(store, dest)
        latest_run <- data.table::as.data.table(ddb_query(
            conn,
            "SELECT * FROM subset_runs ORDER BY observed_at DESC, rowid DESC LIMIT 1"
        ))
        saved_cfg <- list()
        if (
            nrow(latest_run) == 1L &&
                !is.na(latest_run$config_json[[1L]]) &&
                nzchar(latest_run$config_json[[1L]])
        ) {
            saved_cfg <- jsonlite::fromJSON(
                latest_run$config_json[[1L]],
                simplifyVector = TRUE
            )
        }
        if (
            is.null(files) &&
                nrow(latest_run) == 1L &&
                !is.na(latest_run$files_path[[1L]]) &&
                nzchar(latest_run$files_path[[1L]])
        ) {
            if (
                is.na(latest_run$files_sha256[[1L]]) ||
                    !opendap__file_verified(
                        latest_run$files_path[[1L]],
                        latest_run$files_sha256[[1L]]
                    )
            ) {
                stop(
                    sprintf(
                        "Saved subset File catalog failed checksum verification: '%s'.",
                        latest_run$files_path[[1L]]
                    ),
                    call. = FALSE
                )
            }
            files <- esg_result("file")$load(latest_run$files_path[[1L]])
        }
        if (is.null(requests)) {
            if (
                nrow(latest_run) == 1L &&
                    !is.na(latest_run$requests_path[[1L]]) &&
                    nzchar(latest_run$requests_path[[1L]])
            ) {
                if (
                    !store__extract_cache_available(
                        latest_run$requests_path[[1L]]
                    ) ||
                        !identical(
                            checksum_file(latest_run$requests_path[[1L]]),
                            latest_run$requests_sha256[[1L]]
                        )
                ) {
                    stop(
                        sprintf(
                            "Saved subset requests failed checksum verification: '%s'.",
                            latest_run$requests_path[[1L]]
                        ),
                        call. = FALSE
                    )
                }
                requests <- readRDS(latest_run$requests_path[[1L]])
            } else {
                requests <- opendap__saved_requests(conn)
            }
        }
        pick_cfg <- function(val, name, default) {
            if (!is.null(val)) {
                val
            } else if (!is.null(saved_cfg[[name]])) {
                saved_cfg[[name]]
            } else {
                default
            }
        }
        workers_val <- pick_cfg(workers, "workers", 4L)
        timeout_val <- pick_cfg(timeout, "timeout", 180)
        retries_val <- pick_cfg(retries, "retries", 2L)
        network_val <- pick_cfg(network_id, "network_id", "default")
        node_workers_val <- pick_cfg(node_workers, "node_workers", 2L)
        max_values_val <- pick_cfg(
            max_values,
            "max_values",
            DATASET_REQUEST_MAX_VALUES
        )
        cooldown_val <- pick_cfg(replica_cooldown, "replica_cooldown", 0)
        if (is.null(files)) {
            if (isTRUE(discover_arg)) {
                stop(
                    "Replica or directory discovery requires an EsgResultFile catalog.",
                    call. = FALSE
                )
            }
            discover_val <- FALSE
        } else {
            discover_val <- pick_cfg(discover_arg, "discover", TRUE)
        }
        opendap__validate_fetch_args(
            workers = workers_val,
            resume = resume,
            timeout = timeout_val,
            retries = retries_val,
            discover = discover_val,
            network_id = network_val,
            node_workers = node_workers_val,
            max_values = max_values_val,
            replica_cooldown = cooldown_val,
            session = session
        )
        opendap__fetch_locked(
            files = files,
            requests = requests,
            dest = dest,
            store = store,
            workers = workers_val,
            resume = resume,
            timeout = timeout_val,
            retries = retries_val,
            discover = discover_val,
            network_id = network_val,
            node_workers = node_workers_val,
            progress = new.env(hash = TRUE, parent = emptyenv()),
            max_values = max_values_val,
            replica_cooldown = cooldown_val,
            session = session,
            verified_replicas = verified_replicas
        )
    })
}

# Translate package-owned deferred receipts and native errors into retry policy.
# A nonterminal job never becomes a terminal failure through this classifier.
opendap__gap_reason <- function(error) {
    out <- list(kind = NA_character_, retryable = TRUE, retry_after = NA_real_)
    if (length(error) != 1L || is.na(error) || !nzchar(error)) {
        return(out)
    }
    if (startsWith(error, "Compatible OPeNDAP replicas are cooling until ")) {
        time <- sub(
            "Compatible OPeNDAP replicas are cooling until ",
            "",
            error,
            fixed = TRUE
        )
        out$kind <- "deferred"
        out$retry_after <- as.double(as.POSIXct(
            time,
            format = "%Y-%m-%d %H:%M:%S",
            tz = "UTC"
        ))
    } else if (
        grepl("No native values|empty native", error, ignore.case = TRUE)
    ) {
        out$kind <- "empty_selection"
        out$retryable <- FALSE
    } else if (identical(opendap__failure_kind(error), "source_metadata")) {
        out$kind <- "source_metadata"
        out$retryable <- FALSE
    } else if (
        grepl(
            "file not found|no such file|HTTP(/[0-9]+([.][0-9]+)?)?[^0-9]*(404|410)([^0-9]|$)",
            error,
            ignore.case = TRUE
        )
    ) {
        out$kind <- "file_absent"
    } else if (grepl("No compatible OPeNDAP candidate", error, fixed = TRUE)) {
        out$kind <- "no_candidate"
    } else {
        out$kind <- opendap__failure_kind(error)
        out$retryable <- out$kind %in% c("transport", "source_coordinate")
    }
    out
}

# Count each covered native index once even when old/new transport partitions
# overlap. Required selections are the checked, disjoint native receipt runs.
opendap__range_values <- function(required, available) {
    if (!length(required) || !nrow(available)) {
        return(0)
    }
    available <- available[order(available$time_start_index)]
    total <- 0
    for (range in required) {
        cursor <- as.double(range[[1L]])
        last <- cursor + as.double(range[[2L]]) - 1
        for (i in seq_len(nrow(available))) {
            start <- max(cursor, available$time_start_index[[i]])
            stop <- min(
                last,
                available$time_start_index[[i]] + available$time_count[[i]] - 1
            )
            if (stop >= start) {
                total <- total + stop - start + 1
                cursor <- stop + 1
            }
            if (cursor > last) break
        }
    }
    total
}

# Derive per-File retry times from its last caller policy and client-specific
# node/endpoint observations. Legacy current-format stores without that policy
# keep unknown eligibility rather than inventing an interval.
opendap__retry_times <- function(conn, keys, now = as.double(Sys.time())) {
    out <- stats::setNames(rep(NA_real_, length(keys)), keys)
    if (!"subset_controls" %in% ddb_list_tables(conn) || !length(keys)) {
        return(out)
    }
    controls <- store_catalog__subset_source_rows(
        conn,
        "subset_controls",
        keys
    )
    candidates <- store_catalog__subset_source_rows(
        conn,
        "subset_candidates",
        keys
    )
    if (!nrow(controls) || !nrow(candidates)) {
        return(out)
    }
    # Disabled cooling requires no timing evidence. Read only histories that
    # can affect these endpoints or their shared nodes, once for all Files.
    controls <- controls[
        is.finite(controls$replica_cooldown) & controls$replica_cooldown > 0
    ]
    if (!nrow(controls)) {
        return(out)
    }
    candidates <- candidates[candidates$source_key %in% controls$source_key]
    nodes <- unique(stats::na.omit(candidates$data_node))
    node_filter <- if (length(nodes)) {
        sprintf(
            "data_node IN (%s)",
            paste(ddb_literal(conn, nodes), collapse = ",")
        )
    } else {
        "FALSE"
    }
    history <- data.table::as.data.table(ddb_query(
        conn,
        sprintf(
            "SELECT * FROM subset_attempts WHERE observed_at >= %s AND observed_at <= %s AND client IN (%s) AND (source_key IN (%s) OR %s)",
            ddb_literal(conn, now - 86400),
            ddb_literal(conn, now),
            paste(ddb_literal(conn, unique(controls$client)), collapse = ","),
            paste(ddb_literal(conn, controls$source_key), collapse = ","),
            node_filter
        )
    ))
    policies <- unique(controls[,
        c("client", "replica_cooldown"),
        with = FALSE
    ])
    # Shared node evidence is regrouped once per caller policy, never once per
    # File. Candidate deadlines then collapse to each File's earliest ready URL.
    for (i in seq_len(nrow(policies))) {
        policy <- policies[i]
        rows <- controls[
            controls$client == policy$client &
                controls$replica_cooldown == policy$replica_cooldown
        ]
        selected <- candidates[candidates$source_key %in% rows$source_key]
        if (!nrow(selected)) {
            next
        }
        times <- opendap__cooling_until(
            selected,
            history,
            policy$client,
            policy$replica_cooldown,
            now
        )
        deadlines <- data.table::data.table(
            source_key = selected$source_key,
            deadline = times
        )
        eligibility <- deadlines[,
            list(
                retry_after = if (all(.SD[["deadline"]] > now)) {
                    min(.SD[["deadline"]])
                } else {
                    NA_real_
                }
            ),
            by = "source_key",
            .SDcols = "deadline"
        ]
        out[eligibility$source_key] <- eligibility$retry_after
    }
    out
}

# Inspect checked physical demand coverage without writing to the manifest.
# Unknown/empty native axes, corrupt receipts and stale job labels are explicit;
# acquisition coverage does not certify scientific quality of native missing data.
opendap__coverage_status <- function(conn, source_key = NULL) {
    # Restrict before materialization and hashing for a closed batch update.
    links <- store_catalog__subset_read_table(conn, "subset_links", source_key)
    jobs <- store_catalog__subset_read_table(conn, "subset_jobs", source_key)
    demands <- store_catalog__subset_read_table(
        conn,
        "subset_demands",
        source_key
    )
    membership <- store_catalog__subset_read_table(
        conn,
        "subset_neighborhoods",
        source_key
    )
    selections <- if ("subset_metadata" %in% ddb_list_tables(conn)) {
        store_catalog__subset_read_table(conn, "subset_metadata", source_key)
    } else {
        data.table::data.table()
    }
    blocks <- store_catalog__subset_read_table(
        conn,
        "subset_blocks",
        source_key
    )
    valid <- vapply(
        seq_len(nrow(blocks)),
        function(i) opendap__block_valid(blocks[i]),
        logical(1L)
    )
    blocks <- blocks[valid]
    data.table::setindexv(blocks, "source_key")
    data.table::setindexv(membership, "source_key")
    coverage <- opendap__coverage(
        links,
        demands,
        membership,
        blocks,
        if (nrow(selections)) selections
    )
    ids <- coverage$demand_id
    retry_times <- opendap__retry_times(
        conn,
        unique(stats::na.omit(links$source_key))
    )
    job_pos <- rep(NA_integer_, nrow(links))
    link_sk_ok <- collapse::whichNA(links$source_key, invert = TRUE)
    job_sk_ok <- collapse::whichNA(jobs$source_key, invert = TRUE)
    if (length(link_sk_ok) && length(job_sk_ok)) {
        job_pos[link_sk_ok] <- job_sk_ok[collapse::fmatch(
            links$source_key[link_sk_ok],
            jobs$source_key[job_sk_ok]
        )]
    }
    out <- dataset__set_cols(
        data.table::copy(links),
        c(
            as.list(coverage),
            list(
                status = rep("pending", nrow(links)),
                gap_kind = rep(NA_character_, nrow(links)),
                retryable = rep(TRUE, nrow(links)),
                retry_after = rep(NA_real_, nrow(links)),
                job_status = jobs$status[job_pos],
                error = jobs$error[job_pos]
            )
        )
    )
    if (!nrow(out)) {
        return(out[])
    }

    n_out <- nrow(out)
    status_vec <- rep("pending", n_out)
    gap_vec <- rep(NA_character_, n_out)
    retry_vec <- rep(TRUE, n_out)
    retry_after_vec <- rep(NA_real_, n_out)

    id_grp <- collapse::GRP(ids, sort = FALSE)
    id_pos_list <- collapse::gsplit(
        seq_len(n_out),
        id_grp,
        use.g.names = FALSE
    )
    for (positions in id_pos_list) {
        pos1 <- positions[[1L]]
        sk <- out$source_key[[pos1]]
        err <- out$error[[pos1]]
        jstatus <- out$job_status[[pos1]]
        reason <- opendap__gap_reason(err)
        if (
            !is.na(sk) &&
                reason$retryable &&
                is.finite(retry_times[[sk]])
        ) {
            reason$kind <- "deferred"
            reason$retry_after <- retry_times[[sk]]
        }
        cov_complete <- coverage$complete[[pos1]]
        cov_axis <- coverage$axis_known[[pos1]]
        cov_exp <- coverage$expected_native_values[[pos1]]
        cov_avail <- coverage$available_native_values[[pos1]]
        if (is.na(sk)) {
            status <- "unmatched"
            reason <- list(
                kind = "unmatched",
                retryable = FALSE,
                retry_after = NA_real_
            )
        } else {
            if (isTRUE(cov_exp == 0)) {
                reason <- list(
                    kind = "empty_selection",
                    retryable = FALSE,
                    retry_after = NA_real_
                )
            }
            status <- if (cov_complete) {
                "complete"
            } else if (isTRUE(cov_avail > 0)) {
                "partial"
            } else if (identical(reason$kind, "deferred")) {
                "deferred"
            } else if (isTRUE(jstatus == "failed")) {
                "failed"
            } else {
                "pending"
            }
            if (!cov_axis && is.na(reason$kind)) {
                reason$kind <- "unknown_selection"
            }
        }
        if (cov_complete) {
            reason <- list(
                kind = NA_character_,
                retryable = FALSE,
                retry_after = NA_real_
            )
        }
        status_vec[positions] <- status
        gap_vec[positions] <- reason$kind
        retry_vec[positions] <- reason$retryable
        retry_after_vec[positions] <- reason$retry_after
    }
    dataset__set_cols(
        out,
        list(
            status = status_vec,
            gap_kind = gap_vec,
            retryable = retry_vec,
            retry_after = retry_after_vec
        )
    )
    out[]
}

# Report disjoint recorded read phases alongside whole failed-task durations.
# Failed tasks may contain useful blocks; their elapsed times are not added to
# read/metadata time or labelled pure waste. Missing historical phases stay NA.
opendap__timing_status <- function(conn, source_key = NULL) {
    # Phase rows are source-local; unrelated Files are never scanned for a batch.
    jobs <- store_catalog__subset_read_table(conn, "subset_jobs", source_key)
    if (!nrow(jobs)) {
        return(data.table::data.table(
            source_key = character(),
            recorded_open_seconds = numeric(),
            recorded_metadata_seconds = numeric(),
            successful_read_seconds = numeric(),
            successful_native_values = numeric(),
            failed_task_seconds = numeric(),
            failed_tasks = integer()
        ))
    }

    attempts <- store_catalog__subset_read_table(
        conn,
        "subset_attempts",
        source_key
    )
    metadata <- if ("subset_metadata" %in% ddb_list_tables(conn)) {
        store_catalog__subset_read_table(conn, "subset_metadata", source_key)
    } else {
        NULL
    }
    # Phase evidence is trusted only while its immutable descriptor validates.
    if (!is.null(metadata) && nrow(metadata)) {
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
        metadata <- metadata[checked]
    }

    keys <- jobs$source_key
    n_jobs <- length(keys)
    rec_open <- rep(NA_real_, n_jobs)
    rec_meta <- rep(NA_real_, n_jobs)
    if (!is.null(metadata) && nrow(metadata)) {
        m_ok <- collapse::whichNA(metadata$source_key, invert = TRUE)
        if (length(m_ok)) {
            g_m <- collapse::GRP(
                metadata$source_key[m_ok],
                sort = FALSE,
                return.order = FALSE
            )
            m_open <- collapse::fsum(
                as.numeric(metadata$open_seconds[m_ok]),
                g = g_m,
                na.rm = FALSE,
                use.g.names = FALSE
            )
            m_meta <- collapse::fsum(
                as.numeric(metadata$metadata_seconds[m_ok]),
                g = g_m,
                na.rm = FALSE,
                use.g.names = FALSE
            )
            m_pos <- collapse::fmatch(keys, g_m$groups[[1L]])
            has_m <- collapse::whichNA(m_pos, invert = TRUE)
            if (length(has_m)) {
                rec_open[has_m] <- m_open[m_pos[has_m]]
                rec_meta[has_m] <- m_meta[m_pos[has_m]]
            }
        }
    }

    read_sec <- numeric(n_jobs)
    read_val <- numeric(n_jobs)
    fail_sec <- numeric(n_jobs)
    fail_cnt <- integer(n_jobs)
    if (nrow(attempts)) {
        is_read <- collapse::whichv(
            !is.na(attempts$source_key) &
                attempts$success %in% TRUE &
                !is.na(attempts$native_values) &
                attempts$native_values > 0,
            TRUE
        )
        if (length(is_read)) {
            g_r <- collapse::GRP(
                attempts$source_key[is_read],
                sort = FALSE,
                return.order = FALSE
            )
            r_sec <- collapse::fsum(
                as.numeric(attempts$elapsed_seconds[is_read]),
                g = g_r,
                na.rm = FALSE,
                use.g.names = FALSE
            )
            r_val <- collapse::fsum(
                as.numeric(attempts$native_values[is_read]),
                g = g_r,
                na.rm = FALSE,
                use.g.names = FALSE
            )
            r_pos <- collapse::fmatch(keys, g_r$groups[[1L]])
            has_r <- collapse::whichNA(r_pos, invert = TRUE)
            if (length(has_r)) {
                read_sec[has_r] <- r_sec[r_pos[has_r]]
                read_val[has_r] <- r_val[r_pos[has_r]]
            }
        }

        is_fail <- collapse::whichv(
            !is.na(attempts$source_key) &
                attempts$success %in% FALSE &
                !is.na(attempts$error_kind) &
                attempts$error_kind == "transport",
            TRUE
        )
        if (length(is_fail)) {
            g_f <- collapse::GRP(
                attempts$source_key[is_fail],
                sort = FALSE,
                return.order = FALSE
            )
            f_sec <- collapse::fsum(
                as.numeric(attempts$elapsed_seconds[is_fail]),
                g = g_f,
                na.rm = FALSE,
                use.g.names = FALSE
            )
            f_pos <- collapse::fmatch(keys, g_f$groups[[1L]])
            has_f <- collapse::whichNA(f_pos, invert = TRUE)
            if (length(has_f)) {
                fail_sec[has_f] <- f_sec[f_pos[has_f]]
                fail_cnt[has_f] <- g_f$group.sizes[f_pos[has_f]]
            }
        }
    }

    data.table::data.table(
        source_key = keys,
        recorded_open_seconds = rec_open,
        recorded_metadata_seconds = rec_meta,
        successful_read_seconds = read_sec,
        successful_native_values = read_val,
        failed_task_seconds = fail_sec,
        failed_tasks = fail_cnt
    )
}

#' Inspect saved OPeNDAP subset acquisition
#'
#' These views read only the local acquisition manifest. They never contact an
#' ESGF index or data node, and data-node observations retain their client and age.
#' For climatological sources, native coverage counts the selected representative
#' time labels and their raw corners, not every date enclosed by the climatology
#' bounds. Use [read_subset()] to inspect their explicit statistical metadata.
#' @param dest Acquisition directory returned by `fetch_subset()`.
#' @param source_key Optional source identities limiting coverage/timing inspection.
#' @param view One of summary, blocks, attempts, nodes, links, candidates, coverage or timing.
#' @return A summary list or a data.table of local manifest records. Summary
#'   `directory_complete` reports whether every saved request originated from a
#'   fully collected File directory. `NA` denotes missing directory evidence,
#'   including acquisition manifests created before this field was recorded.
#'   Coverage reports each saved request's checked native expected/available
#'   value counts, four-corner completion and retry eligibility. Unknown axes
#'   retain NA counts; native missing values are not scientific qualification.
#'   Timing separates recorded open/metadata/data phases from whole failed tasks,
#'   whose duration may include useful partial reads and must not be added again.
#'   Call these views only while the acquisition writer is closed.
#' @export
subset_status <- function(
    dest,
    view = c(
        "summary",
        "blocks",
        "attempts",
        "nodes",
        "links",
        "candidates",
        "coverage",
        "timing"
    ),
    source_key = NULL
) {
    view <- match.arg(view)
    checkmate::assert_character(
        source_key,
        any.missing = FALSE,
        unique = TRUE,
        null.ok = TRUE
    )
    if (!is.null(source_key) && !view %in% c("coverage", "timing")) {
        stop("source_key limits only coverage and timing views.", call. = FALSE)
    }
    conn <- ddb_connect(
        file.path(path.expand(dest), "manifest.duckdb"),
        read_only = TRUE
    )
    on.exit(ddb_disconnect(conn), add = TRUE)
    if (view == "coverage") {
        return(opendap__coverage_status(conn, source_key))
    }
    if (view == "timing") {
        return(opendap__timing_status(conn, source_key))
    }
    if (view == "summary") {
        jobs <- data.table::as.data.table(ddb_read_table(conn, "subset_jobs"))
        count <- ddb_query(
            conn,
            paste(
                "SELECT count(*) AS blocks,",
                "coalesce(sum(lat_count * lon_count * time_count), 0) AS native_values FROM subset_blocks"
            )
        )
        directory <- opendap__saved_directory(conn)
        return(list(
            jobs = jobs,
            directory = directory,
            directory_complete = if (nrow(directory)) {
                all(directory$directory_complete)
            } else {
                NA
            },
            blocks = count$blocks[[1L]],
            native_values = count$native_values[[1L]],
            observed_at = as.double(Sys.time())
        ))
    }
    if (view == "nodes") {
        return(data.table::as.data.table(ddb_query(
            conn,
            paste(
                "SELECT data_node, client, sum(CASE WHEN success AND native_values > 0 THEN 1 ELSE 0 END) AS data_successes,",
                "sum(CASE WHEN NOT success AND error_kind = 'transport' THEN 1 ELSE 0 END) AS failures,",
                "sum(native_values) AS native_values, max(observed_at) AS observed_at,",
                "median(CASE WHEN success AND open_seconds > 0 THEN open_seconds ELSE NULL END) AS open_seconds,",
                "median(CASE WHEN success AND native_values > 0 THEN elapsed_seconds / native_values ELSE NULL END) AS seconds_per_value",
                "FROM subset_attempts GROUP BY data_node, client"
            )
        )))
    }
    data.table::as.data.table(ddb_read_table(conn, paste0("subset_", view)))
}

# Validate cached climatological descriptors and rebuild their derived view
# from native values. No local cache read can silently erase statistical meaning.
opendap__refresh_climatology <- function(values, definitions) {
    id_cols <- c(
        "climatology_bounds_name",
        "climatology_cell_methods",
        "climatology_bounds_dimensions",
        "climatology_bounds_time_dimension"
    )
    required <- c(
        "time_index",
        id_cols,
        "climatology_bound_start_value",
        "climatology_bound_end_value"
    )
    if (!all(required %in% names(values))) {
        stop("Incomplete cached CF climatology metadata.", call. = FALSE)
    }
    if (
        any(
            c(
                "time_bound_start",
                "time_bound_end",
                "bound_start_value",
                "bound_end_value"
            ) %in%
                names(values)
        )
    ) {
        stop(
            "Cached climatology cannot also contain ordinary time intervals.",
            call. = FALSE
        )
    }
    identity <- unique(values[, id_cols, with = FALSE])
    if (
        nrow(identity) != 1L ||
            anyNA(identity) ||
            !nzchar(identity$climatology_bounds_name)
    ) {
        stop("Conflicting cached climatology identity.", call. = FALSE)
    }
    if (
        !"cell_methods" %in% names(values) ||
            anyNA(values$cell_methods) ||
            any(values$cell_methods != identity$climatology_cell_methods)
    ) {
        stop(
            "Cached climatology cell_methods contradict its weather values.",
            call. = FALSE
        )
    }
    dimensions <- tryCatch(
        jsonlite::fromJSON(identity$climatology_bounds_dimensions[[1L]]),
        error = function(e) {
            stop(
                "Invalid cached climatology boundary dimensions.",
                call. = FALSE
            )
        }
    )
    time_dimension <- identity$climatology_bounds_time_dimension[[1L]]
    statistics <- dataset__parse_time_statistics(
        identity$climatology_cell_methods,
        "climatology"
    )
    native <- unique(values[,
        c(
            "time_index",
            "climatology_bound_start_value",
            "climatology_bound_end_value"
        ),
        with = FALSE
    ])
    if (anyDuplicated(native$time_index)) {
        stop(
            "Conflicting cached climatology boundaries for one native time.",
            call. = FALSE
        )
    }
    raw <- as.matrix(native[,
        c("climatology_bound_start_value", "climatology_bound_end_value"),
        with = FALSE
    ])
    if (any(!is.finite(raw)) || any(raw[, 2L] < raw[, 1L])) {
        stop("Invalid cached climatology boundaries.", call. = FALSE)
    }
    start <- parse_cf_time(
        raw[, 1L],
        definitions$time_units,
        definitions$cf_calendar
    )
    end <- parse_cf_time(
        raw[, 2L],
        definitions$time_units,
        definitions$cf_calendar
    )
    bounds <- list(
        name = identity$climatology_bounds_name,
        raw_values = if (identical(as.integer(time_dimension), 1L)) {
            raw
        } else {
            t(raw)
        },
        time_dimension = time_dimension,
        dimensions = dimensions,
        start = start,
        end = end,
        start_coordinates = attr(start, "cf_coordinates"),
        end_coordinates = attr(end, "cf_coordinates")
    )
    dataset__climatology_clock(
        values,
        statistics,
        bounds,
        match(values$time_index, native$time_index)
    )
}

# Rebuild derived timestamps from immutable native offsets on read. A parser
# correction must not require rewriting raw artifacts or reuse stale clock fields.
opendap__refresh_clock <- function(values) {
    if (!nrow(values)) {
        return(values)
    }
    definitions <- unique(values[,
        c("time_units", "cf_calendar"),
        with = FALSE
    ])
    if (nrow(definitions) != 1L) {
        stop(
            "Conflicting CF time definitions in a native block.",
            call. = FALSE
        )
    }
    # Decode each native time once, then expand to the reader-owned corner rows.
    offsets <- unique(values$time_value)
    positions <- match(values$time_value, offsets)
    parsed <- parse_cf_time(
        offsets,
        definitions$time_units,
        definitions$cf_calendar
    )
    coordinates <- attr(parsed, "cf_coordinates")
    data.table::set(values, j = "time", value = parsed[positions])
    for (column in CF_TIME_COORDINATE_COLUMNS) {
        data.table::set(
            values,
            j = column,
            value = coordinates[[column]][positions]
        )
    }
    kind <- if ("time_kind" %in% names(values)) {
        unique(values$time_kind)
    } else {
        "ordinary"
    }
    if (
        length(kind) != 1L ||
            is.na(kind) ||
            !kind %in% c("ordinary", "climatology")
    ) {
        stop("Invalid cached CF time kind.", call. = FALSE)
    }
    if (kind == "climatology") {
        return(opendap__refresh_climatology(values, definitions))
    }
    if (any(startsWith(names(values), "climatology_"))) {
        stop(
            "Cached climatology metadata requires an explicit time_kind marker.",
            call. = FALSE
        )
    }
    if ("cell_methods" %in% names(values)) {
        for (method in unique(values$cell_methods)) {
            # A compound ordinary statistic is only meaningful with its native
            # interval endpoints; missing cached bounds cannot be reconstructed.
            dataset__parse_time_statistics(
                method,
                "ordinary",
                has_bounds = all(
                    c("bound_start_value", "bound_end_value") %in% names(values)
                ) &&
                    all(is.finite(values$bound_start_value)) &&
                    all(is.finite(values$bound_end_value)) &&
                    all(values$bound_end_value > values$bound_start_value)
            )
        }
    }
    for (side in c("start", "end")) {
        column <- paste0("bound_", side, "_value")
        if (column %in% names(values)) {
            present <- which(!is.na(values[[column]]))
            if (length(present)) {
                endpoints <- unique(values[[column]][present])
                decoded <- parse_cf_time(
                    endpoints,
                    definitions$time_units,
                    definitions$cf_calendar
                )
                data.table::set(
                    values,
                    i = present,
                    j = paste0("time_bound_", side),
                    value = decoded[match(values[[column]][present], endpoints)]
                )
            }
        }
    }
    values
}

#' Read locally saved raw climate neighborhoods
#'
#' Returns the unique native values together with city/corner membership and
#' explicit acquisition gaps. No interpolation or implicit remote access occurs.
#' Derived time fields are decoded from preserved native offsets and bounds;
#' immutable raw artifacts are never rewritten. Selection receipts created with
#' an earlier CF decoder require a metadata recheck before reporting completion.
#' Climatological values retain `time_kind = "climatology"`, original
#' `climatology_bound_*` values, native endpoints and ordered `cell_methods`.
#' `climatology_bounds_dimensions` contains JSON dimension names in the original
#' RNetCDF array order; `climatology_bounds_time_dimension` identifies the time
#' position, allowing exact reconstruction of the selected boundary array.
#' Time selection uses representative labels; their boundary span must not be
#' interpreted as continuous weather coverage. Missing or contradictory cached
#' statistical metadata raises an error.
#' @param dest Acquisition directory.
#' @param case_id Optional case labels to select.
#' @param site_id Optional site identifiers to select.
#' @param variable Optional climate variable names to select.
#' @param time Optional pair of native-calendar endpoints.
#' @return A list with values, neighborhoods, links and gaps.
#'   `gaps$incomplete_requests` identifies selected requests whose exact native
#'   coverage or checked selection receipt is missing, including empty native
#'   windows. A later successful window never clears an earlier request's gap.
#'   `gaps$directory` lists selected requests from incomplete or unknown File
#'   directories, separately from native data coverage.
#' @export
read_subset <- function(
    dest,
    case_id = NULL,
    site_id = NULL,
    variable = NULL,
    time = NULL
) {
    conn <- ddb_connect(
        file.path(path.expand(dest), "manifest.duckdb"),
        read_only = TRUE
    )
    on.exit(ddb_disconnect(conn), add = TRUE)
    links <- data.table::as.data.table(ddb_read_table(conn, "subset_links"))
    wanted_cases <- case_id
    wanted_sites <- site_id
    wanted_variables <- variable
    if (!is.null(wanted_cases)) {
        links <- links[links$case_id %in% wanted_cases]
    }
    if (!is.null(wanted_sites)) {
        links <- links[links$site_id %in% wanted_sites]
    }
    if (!is.null(wanted_variables)) {
        inventory <- ddb_read_table(conn, "subset_candidates")
        selected_sources <- inventory$source_key[
            inventory$variable_id %in% wanted_variables
        ]
        links <- links[
            is.na(links$source_key) | links$source_key %in% selected_sources
        ]
    }
    blocks <- data.table::as.data.table(ddb_read_table(conn, "subset_blocks"))
    blocks <- blocks[blocks$source_key %in% links$source_key]
    membership <- unique(data.table::as.data.table(ddb_read_table(
        conn,
        "subset_neighborhoods"
    )))
    neighborhoods <- merge(
        links,
        membership,
        by.x = c("source_key", "lon", "lat"),
        by.y = c("source_key", "target_lon", "target_lat"),
        sort = FALSE,
        allow.cartesian = TRUE
    )
    # City/case labels retain their full association rows above, but physical
    # selection depends only on source, native corner and requested window.
    selections <- unique(neighborhoods[,
        c(
            "source_key",
            "ind_lat",
            "ind_lon",
            "time_start",
            "time_stop"
        ),
        with = FALSE
    ])
    data.table::setindexv(selections, "source_key")
    pieces <- vector("list", nrow(blocks))
    invalid <- character(nrow(blocks))
    invalid_count <- 0L
    valid <- rep.int(TRUE, nrow(blocks))
    for (i in seq_len(nrow(blocks))) {
        path <- blocks$path[[i]]
        if (!opendap__block_valid(blocks[i])) {
            invalid_count <- invalid_count + 1L
            invalid[[invalid_count]] <- blocks$block_id[[i]]
            valid[[i]] <- FALSE
            next
        }
        needed <- selections[
            list(blocks$source_key[[i]]),
            on = "source_key",
            nomatch = 0L
        ]
        predicates <- character()
        if (!is.null(wanted_variables)) {
            vars <- unique(as.character(wanted_variables))
            vars <- vars[!is.na(vars)]
            if (!length(vars)) {
                predicates <- c(predicates, "FALSE")
            } else {
                predicates <- c(
                    predicates,
                    sprintf(
                        "variable IN (%s)",
                        paste(ddb_literal(conn, vars), collapse = ", ")
                    )
                )
            }
        }
        if (!nrow(needed)) {
            predicates <- c(predicates, "FALSE")
        } else {
            corners <- unique(needed[, c("ind_lat", "ind_lon"), with = FALSE])
            corners <- corners[
                !is.na(corners$ind_lat) & !is.na(corners$ind_lon)
            ]
            if (!nrow(corners)) {
                predicates <- c(predicates, "FALSE")
            } else {
                u_lat <- unique(corners$ind_lat)
                u_lon <- unique(corners$ind_lon)
                predicates <- c(
                    predicates,
                    sprintf(
                        "ind_lat IN (%s)",
                        paste(ddb_literal(conn, u_lat), collapse = ", ")
                    ),
                    sprintf(
                        "ind_lon IN (%s)",
                        paste(ddb_literal(conn, u_lon), collapse = ", ")
                    )
                )
                if (
                    nrow(corners) < length(u_lat) * length(u_lon) &&
                        nrow(corners) <= 500L
                ) {
                    pairs <- sprintf(
                        "(%s, %s)",
                        ddb_literal(conn, corners$ind_lat),
                        ddb_literal(conn, corners$ind_lon)
                    )
                    predicates <- c(
                        predicates,
                        sprintf(
                            "(ind_lat, ind_lon) IN (%s)",
                            paste(pairs, collapse = ", ")
                        )
                    )
                }
            }
        }
        sql <- sprintf(
            "SELECT * FROM read_parquet(%s)",
            ddb_literal(conn, path)
        )
        if (length(predicates)) {
            sql <- paste(sql, "WHERE", paste(predicates, collapse = " AND "))
        }
        values <- data.table::as.data.table(ddb_query(conn, sql))
        values <- opendap__refresh_clock(values)
        if (!nrow(values)) {
            pieces[[i]] <- values
            next
        }
        windows <- unique(needed[, c("time_start", "time_stop"), with = FALSE])
        # Native time is shared by every point in a validated block. Parse each
        # distinct requested window once against that axis, then select corners
        # through a keyed join instead of rescanning values for every consumer.
        axis <- unique(
            values[,
                c("time_index", "time", CF_TIME_COORDINATE_COLUMNS),
                with = FALSE
            ],
            by = "time_index"
        )
        keep <- rep.int(FALSE, nrow(values))
        for (j in seq_len(nrow(windows))) {
            points <- needed[
                needed$time_start == windows$time_start[[j]] &
                    needed$time_stop == windows$time_stop[[j]],
                c("ind_lat", "ind_lon"),
                with = FALSE
            ]
            selected <- dataset__neighborhood_time_indices(
                axis$time,
                as.data.frame(axis[, CF_TIME_COORDINATE_COLUMNS, with = FALSE]),
                c(windows$time_start[[j]], windows$time_stop[[j]])
            )
            positions <- values[
                points,
                on = c("ind_lat", "ind_lon"),
                which = TRUE,
                nomatch = 0L
            ]
            keep[positions] <- keep[positions] |
                values$time_index[positions] %in% axis$time_index[selected]
        }
        values <- values[keep]
        if (!is.null(time) && nrow(values)) {
            values <- values[dataset__neighborhood_time_indices(
                values$time,
                as.data.frame(values[,
                    CF_TIME_COORDINATE_COLUMNS,
                    with = FALSE
                ]),
                time
            )]
        }
        pieces[[i]] <- values
    }
    jobs <- data.table::as.data.table(ddb_read_table(conn, "subset_jobs"))
    coverage <- opendap__coverage(
        links,
        data.table::as.data.table(ddb_read_table(conn, "subset_demands")),
        membership,
        blocks[valid]
    )
    incomplete <- links[!coverage$complete]
    affected <- unique(incomplete$source_key[!is.na(incomplete$source_key)])
    affected_jobs <- data.table::copy(jobs[jobs$source_key %in% affected])
    if (nrow(affected_jobs)) {
        data.table::set(affected_jobs, j = "status", value = "incomplete")
        data.table::set(
            affected_jobs,
            j = "error",
            value = "Selected requests have missing or empty native coverage."
        )
    }
    directory <- opendap__saved_directory(conn, links$request_id)
    gaps <- list(
        directory = directory[!directory$directory_complete %in% TRUE],
        unmatched = links[is.na(links$source_key)],
        incomplete_sources = affected_jobs,
        incomplete_requests = incomplete,
        invalid_blocks = invalid[seq_len(invalid_count)]
    )
    list(
        values = unique(data.table::rbindlist(pieces, fill = TRUE)),
        neighborhoods = neighborhoods,
        links = links,
        gaps = gaps
    )
}

# vim: fdm=marker :
