# Offline Subset Reader & Status: purely local inspection of saved OPeNDAP
# subset acquisitions, physical demand coverage, recorded read-phase timing,
# CF clock/climatology decoding refresh, and keyed DuckDB subset reading.

# Load the most recent checked selection for this demand. It can describe the
# native denominator before the writer publishes the target's demand receipt.
# subset_read__pending_selection {{{
subset_read__pending_selection <- function(selections, key, id) {
    pending <- collapse::ss(
        selections,
        collapse::whichv(selections$source_key, key),
        check = FALSE
    )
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
# }}}

# Count each covered native index once even when old/new transport partitions
# overlap. Required selections are the checked, disjoint native receipt runs.
# opendap__range_values {{{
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
# }}}

# Evaluate each physical demand once, using only blocks the caller has already
# verified and is allowed to reuse. Pending selections can describe a native
# window but only a committed demand can authorize using its existing blocks.
# opendap__coverage {{{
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
            pending <- subset_read__pending_selection(selections, sk, id)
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
# }}}

# Check whether all demands for a single source_key are satisfied by blocks.
# opendap__source_complete {{{
opendap__source_complete <- function(
    conn,
    links,
    key,
    blocks,
    demands = subset_store__read_source_rows(conn, "subset_demands", key),
    membership = subset_store__read_source_rows(
        conn,
        "subset_neighborhoods",
        key
    )
) {
    all(opendap__coverage(links, demands, membership, blocks)$complete)
}
# }}}

# Translate package-owned deferred receipts and native errors into retry policy.
# A nonterminal job never becomes a terminal failure through this classifier.
# opendap__gap_reason {{{
opendap__gap_reason <- function(error) {
    out <- list(kind = NA_character_, retryable = TRUE, retry_after = NA_real_)
    if (length(error) != 1L || is.na(error) || !nzchar(error)) {
        return(out)
    }
    if (startsWith(error, OPENDAP_COOLING_ERROR_PREFIX)) {
        time <- sub(
            OPENDAP_COOLING_ERROR_PREFIX,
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
    } else if (isTRUE(data_node_ranking__is_absent_error(error))) {
        out$kind <- "file_absent"
    } else if (grepl("No compatible OPeNDAP candidate", error, fixed = TRUE)) {
        out$kind <- "no_candidate"
    } else {
        out$kind <- opendap__failure_kind(error)
        out$retryable <- out$kind %in% c("transport", "source_coordinate")
    }
    out
}
# }}}

# Derive per-File retry times from its last caller policy and client-specific
# node/endpoint observations. Legacy current-format stores without that policy
# keep unknown eligibility rather than inventing an interval.
# subset_read__retry_times {{{
subset_read__retry_times <- function(conn, keys, now = as.double(Sys.time())) {
    out <- stats::setNames(rep(NA_real_, length(keys)), keys)
    if (!"subset_controls" %in% ddb_list_tables(conn) || !length(keys)) {
        return(out)
    }
    controls <- subset_store__read_source_rows(conn, "subset_controls", keys)
    candidates <- subset_store__read_source_rows(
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
    nodes <- collapse::funique(
        collapse::na_rm(candidates$data_node),
        sort = FALSE
    )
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
        live <- data_node_ranking__candidate_cooling_live(
            selected,
            history,
            policy$client,
            retries = Inf,
            now = now
        )
        deadlines <- data.table::data.table(
            source_key = selected$source_key,
            deadline = times,
            live = live
        )
        eligibility <- deadlines[,
            list(
                retry_after = if (
                    any(.SD[["live"]]) &&
                        all(.SD[["deadline"]][.SD[["live"]]] > now)
                ) {
                    min(.SD[["deadline"]][.SD[["live"]]])
                } else {
                    NA_real_
                }
            ),
            by = "source_key",
            .SDcols = c("deadline", "live")
        ]
        out[eligibility$source_key] <- eligibility$retry_after
    }
    out
}
# }}}

# Inspect checked physical demand coverage without writing to the manifest.
# Unknown/empty native axes, corrupt receipts and stale job labels are explicit;
# acquisition coverage does not certify scientific quality of native missing data.
# opendap__coverage_status {{{
opendap__coverage_status <- function(conn, source_key = NULL) {
    # Restrict before materialization and hashing for a closed batch update.
    links <- subset_store__read_table(conn, "subset_links", source_key)
    jobs <- subset_store__read_table(conn, "subset_jobs", source_key)
    demands <- subset_store__read_table(conn, "subset_demands", source_key)
    membership <- subset_store__read_table(
        conn,
        "subset_neighborhoods",
        source_key
    )
    selections <- if ("subset_metadata" %in% ddb_list_tables(conn)) {
        subset_store__read_table(conn, "subset_metadata", source_key)
    } else {
        data.table::data.table()
    }
    blocks <- subset_store__read_table(conn, "subset_blocks", source_key)
    valid <- vapply(
        seq_len(nrow(blocks)),
        function(i) opendap__block_valid(blocks[i]),
        logical(1L)
    )
    blocks <- blocks[valid]
    coverage <- opendap__coverage(
        links,
        demands,
        membership,
        blocks,
        if (nrow(selections)) selections
    )
    ids <- coverage$demand_id
    retry_times <- subset_read__retry_times(
        conn,
        collapse::funique(collapse::na_rm(links$source_key), sort = FALSE)
    )
    sources <- subset_store__read_sources(conn, source_key)
    job_pos <- rep(NA_integer_, nrow(links))
    src_acq <- rep(NA_character_, nrow(links))
    link_sk_ok <- collapse::whichNA(links$source_key, invert = TRUE)
    job_sk_ok <- collapse::whichNA(jobs$source_key, invert = TRUE)
    if (length(link_sk_ok) && length(job_sk_ok)) {
        job_pos[link_sk_ok] <- job_sk_ok[collapse::fmatch(
            links$source_key[link_sk_ok],
            jobs$source_key[job_sk_ok]
        )]
    }
    src_sk_ok <- collapse::whichNA(sources$source_key, invert = TRUE)
    if (length(link_sk_ok) && length(src_sk_ok)) {
        src_pos <- collapse::fmatch(
            links$source_key[link_sk_ok],
            sources$source_key[src_sk_ok]
        )
        matched <- collapse::whichNA(src_pos, invert = TRUE)
        if (length(matched)) {
            vals <- as.character(
                sources$acquisition_method[src_sk_ok[src_pos[matched]]]
            )
            vals[!nzchar(vals)] <- NA_character_
            src_acq[link_sk_ok[matched]] <- vals
        }
    }
    out <- dataset__set_cols(
        data.table::copy(links),
        c(
            as.list(coverage),
            list(
                status = rep("pending", nrow(links)),
                acquisition_method = rep(NA_character_, nrow(links)),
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
    acq_vec <- rep(NA_character_, n_out)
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
        http_failed <- !is.na(err) &&
            grepl(
                "HTTP fallback|No HTTPServer download URL",
                err,
                ignore.case = TRUE
            )
        if (
            !is.na(sk) &&
                !http_failed &&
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
            acq_vec[positions] <- src_acq[[pos1]]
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
            acquisition_method = acq_vec,
            gap_kind = gap_vec,
            retryable = retry_vec,
            retry_after = retry_after_vec
        )
    )
    out[]
}
# }}}

# Report disjoint recorded read phases alongside whole failed-task durations.
# Failed tasks may contain useful blocks; their elapsed times are not added to
# read/metadata time or labelled pure waste. Missing historical phases stay NA.
# opendap__timing_status {{{
opendap__timing_status <- function(conn, source_key = NULL) {
    # Phase rows are source-local; unrelated Files are never scanned for a batch.
    jobs <- subset_store__read_table(conn, "subset_jobs", source_key)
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

    attempts <- subset_store__read_table(conn, "subset_attempts", source_key)
    metadata <- if ("subset_metadata" %in% ddb_list_tables(conn)) {
        subset_store__read_table(conn, "subset_metadata", source_key)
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
# }}}

#' Inspect saved OPeNDAP subset acquisition
#'
#' These views read only the local acquisition manifest. They never contact an
#' ESGF index or data node, and data-node observations retain their client and age.
#' For climatological sources, native coverage counts the selected representative
#' time labels and their raw corners, not every date enclosed by the climatology
#' bounds. Use [read_subset()] to inspect their explicit statistical metadata.
#' @param store Acquisition store directory or `EsgStore` object.
#' @param source_key Optional source identities limiting coverage/timing inspection.
#' @param view One of summary, blocks, attempts, nodes, links, candidates, coverage or timing.
#' @return A summary list or a data.table of local manifest records. Summary
#'   `directory_complete` reports whether every saved request originated from a
#'   fully collected File directory. `NA` denotes missing directory evidence,
#'   including acquisition manifests created before this field was recorded.
#'   Coverage reports each saved request's checked native expected/available
#'   value counts, four-corner completion, `acquisition_method`, and retry
#'   eligibility. Unknown axes
#'   retain NA counts; native missing values are not scientific qualification.
#'   Timing separates recorded open/metadata/data phases from whole failed tasks,
#'   whose duration may include useful partial reads and must not be added again.
#'   Call these views only while the acquisition writer is closed.
#' @keywords internal
# subset_status {{{
subset_status <- function(
    store,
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
    store_path <- if (inherits(store, "EsgStore")) {
        store$path
    } else {
        path.expand(store)
    }
    conn <- ddb_connect(
        file.path(store_path, "manifest.duckdb"),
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
# }}}

# Validate cached climatological descriptors and rebuild their derived view
# from native values. No local cache read can silently erase statistical meaning.
# subset_read__refresh_climatology {{{
subset_read__refresh_climatology <- function(values, definitions) {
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
    statistics <- cf_dataset_time__parse_statistics(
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
    cf_dataset_time__climatology_clock(
        values,
        statistics,
        bounds,
        match(values$time_index, native$time_index)
    )
}
# }}}

# Rebuild derived timestamps from immutable native offsets on read. A parser
# correction must not require rewriting raw artifacts or reuse stale clock fields.
# opendap__refresh_clock {{{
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
        return(subset_read__refresh_climatology(values, definitions))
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
            cf_dataset_time__parse_statistics(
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
            present <- collapse::whichNA(values[[column]], invert = TRUE)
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
# }}}

# Read subset_links with DuckDB WHERE/IN filter pushdown for optional case_id
# and site_id selectors, preserving R %in% NA matching when callers pass NA.
# subset_read__links {{{
subset_read__links <- function(conn, case_id = NULL, site_id = NULL) {
    filters <- list()
    specs <- list(case_id = case_id, site_id = site_id)
    extra_clauses <- character(length(specs))
    n_extra <- 0L
    for (col in names(specs)) {
        vals <- specs[[col]]
        if (is.null(vals)) {
            next
        }
        if (anyNA(vals)) {
            non_na <- collapse::funique(collapse::na_rm(vals), sort = FALSE)
            q_col <- ddb_ident(conn, col)
            n_extra <- n_extra + 1L
            extra_clauses[[n_extra]] <- if (length(non_na)) {
                sprintf(
                    "%s IS NULL OR %s IN (%s)",
                    q_col,
                    q_col,
                    paste(ddb_literal(conn, non_na), collapse = ",")
                )
            } else {
                sprintf("%s IS NULL", q_col)
            }
        } else {
            filters[[col]] <- vals
        }
    }
    extra_where <- if (n_extra > 0L) {
        paste(
            sprintf("(%s)", extra_clauses[seq_len(n_extra)]),
            collapse = " AND "
        )
    } else {
        NULL
    }
    store_catalog__read_where(
        conn,
        "subset_links",
        where = if (length(filters)) filters else NULL,
        extra_where = extra_where
    )
}
# }}}

# Build a canonical SQL WHERE predicate for one source_key's needed corners
# and optional variable filter so sources sharing identical predicates can be
# read together in one batched DuckDB Parquet query.
# subset_read__source_predicate {{{
subset_read__source_predicate <- function(conn, needed, var_pred = NULL) {
    if (identical(var_pred, "FALSE") || !nrow(needed)) {
        return("FALSE")
    }
    corners <- unique(needed[, c("ind_lat", "ind_lon"), with = FALSE])
    corners <- corners[!is.na(corners$ind_lat) & !is.na(corners$ind_lon)]
    if (!nrow(corners)) {
        return("FALSE")
    }
    u_lat <- sort(collapse::funique(corners$ind_lat, sort = FALSE))
    u_lon <- sort(collapse::funique(corners$ind_lon, sort = FALSE))
    predicates <- c(
        var_pred,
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
        nrow(corners) < length(u_lat) * length(u_lon) && nrow(corners) <= 500L
    ) {
        data.table::setorderv(corners, c("ind_lat", "ind_lon"))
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
    paste(predicates, collapse = " AND ")
}
# }}}

# Refresh derived CF timestamps for one source_key's values and retain only
# rows matching its requested (corner, window) pairs and optional time filter.
# subset_read__filter_source_values {{{
subset_read__filter_source_values <- function(values, needed, time = NULL) {
    values <- opendap__refresh_clock(values)
    if (!nrow(values)) {
        return(values)
    }
    windows <- unique(needed[, c("time_start", "time_stop"), with = FALSE])
    # Native time is shared by every point in a validated source. Parse each
    # distinct requested window once against that axis, hoisting coordinate
    # conversion outside the window loop.
    axis <- unique(
        values[,
            c("time_index", "time", CF_TIME_COORDINATE_COLUMNS),
            with = FALSE
        ],
        by = "time_index"
    )
    axis_coords <- as.data.frame(axis[,
        CF_TIME_COORDINATE_COLUMNS,
        with = FALSE
    ])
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
            axis_coords,
            c(windows$time_start[[j]], windows$time_stop[[j]])
        )
        positions <- collapse::whichv(
            collapse::fmatch(
                collapse::ss(
                    values,
                    j = c("ind_lat", "ind_lon"),
                    check = FALSE
                ),
                points,
                nomatch = 0L,
                overid = 2L
            ),
            0L,
            invert = TRUE
        )
        keep[positions] <- keep[positions] |
            values$time_index[positions] %in% axis$time_index[selected]
    }
    values <- values[keep]
    if (!is.null(time) && nrow(values)) {
        selected_time <- dataset__neighborhood_time_indices(
            axis$time,
            axis_coords,
            time
        )
        values <- values[
            values$time_index %in% axis$time_index[selected_time]
        ]
    }
    values
}
# }}}

# Validate subset blocks and read matching Parquet payloads in bounded DuckDB
# multi-file batches grouped by canonical predicate set, preserving exact
# per-source CF clock decoding and schema checks.
# subset_read__blocks {{{
subset_read__blocks <- function(
    conn,
    blocks,
    selections,
    wanted_variables = NULL,
    time = NULL
) {
    n_blocks <- nrow(blocks)
    if (!n_blocks) {
        return(list(
            values = data.table::data.table(),
            valid = logical(),
            invalid = character()
        ))
    }
    valid <- vapply(
        seq_len(n_blocks),
        function(i) opendap__block_valid(blocks[i]),
        logical(1L)
    )
    invalid <- blocks$block_id[!valid]
    valid_blocks <- blocks[valid]
    if (!nrow(valid_blocks)) {
        return(list(
            values = data.table::data.table(),
            valid = valid,
            invalid = invalid
        ))
    }

    var_pred <- NULL
    if (!is.null(wanted_variables)) {
        vars <- sort(collapse::funique(
            collapse::na_rm(as.character(wanted_variables)),
            sort = FALSE
        ))
        var_pred <- if (!length(vars)) {
            "FALSE"
        } else {
            sprintf(
                "variable IN (%s)",
                paste(ddb_literal(conn, vars), collapse = ", ")
            )
        }
    }

    g_sk <- collapse::GRP(valid_blocks$source_key, sort = FALSE)
    sk_keys <- g_sk$groups[[1L]]
    sk_splits <- collapse::gsplit(
        seq_len(nrow(valid_blocks)),
        g_sk,
        use.g.names = FALSE
    )
    sel_keys <- character()
    sel_splits <- list()
    if (nrow(selections)) {
        g_sel <- collapse::GRP(selections$source_key, sort = FALSE)
        sel_keys <- g_sel$groups[[1L]]
        sel_splits <- collapse::gsplit(
            seq_len(nrow(selections)),
            g_sel,
            use.g.names = FALSE
        )
    }
    sel_pos <- collapse::fmatch(sk_keys, sel_keys, nomatch = 0L)
    n_sk <- length(sk_keys)
    needed_list <- vector("list", n_sk)
    pred_vec <- character(n_sk)
    for (k in seq_len(n_sk)) {
        needed_k <- if (sel_pos[[k]] > 0L) {
            collapse::ss(
                selections,
                sel_splits[[sel_pos[[k]]]],
                check = FALSE
            )
        } else {
            selections[0L]
        }
        needed_list[[k]] <- needed_k
        pred_vec[[k]] <- subset_read__source_predicate(conn, needed_k, var_pred)
    }

    active_idx <- collapse::whichv(pred_vec != "FALSE", TRUE)
    if (!length(active_idx)) {
        empty_path <- normalizePath(
            valid_blocks$path[[1L]],
            winslash = "/",
            mustWork = TRUE
        )
        empty_dt <- store_parquet__read_chunks(
            conn,
            empty_path,
            where = "FALSE",
            limit = 0L
        )
        return(list(values = empty_dt, valid = valid, invalid = invalid))
    }

    g_pred <- collapse::GRP(pred_vec[active_idx], sort = FALSE)
    pg_preds <- g_pred$groups[[1L]]
    pg_splits <- collapse::gsplit(active_idx, g_pred, use.g.names = FALSE)

    pieces <- vector("list", length(active_idx))
    n_pieces <- 0L
    for (pg in seq_along(pg_preds)) {
        grp_sk_idx <- pg_splits[[pg]]
        grp_pred <- pg_preds[[pg]]
        grp_block_idx <- unlist(sk_splits[grp_sk_idx], use.names = FALSE)
        grp_paths <- normalizePath(
            valid_blocks$path[grp_block_idx],
            winslash = "/",
            mustWork = TRUE
        )
        multi_source <- length(grp_sk_idx) > 1L
        batch_dt <- store_parquet__read_chunks(
            conn,
            grp_paths,
            where = grp_pred,
            include_source_file = multi_source,
            source_file_col = "__source_file",
            union_by_name = TRUE
        )
        if (!nrow(batch_dt)) {
            if (multi_source && "__source_file" %in% names(batch_dt)) {
                data.table::set(batch_dt, j = "__source_file", value = NULL)
            }
            n_pieces <- n_pieces + 1L
            pieces[[n_pieces]] <- batch_dt
            next
        }
        if (!multi_source) {
            sk_i <- grp_sk_idx[[1L]]
            n_pieces <- n_pieces + 1L
            pieces[[n_pieces]] <- subset_read__filter_source_values(
                batch_dt,
                needed_list[[sk_i]],
                time
            )
            next
        }

        block_sk_i <- rep.int(grp_sk_idx, lengths(sk_splits[grp_sk_idx]))
        src_files <- batch_dt[["__source_file"]]
        file_pos <- collapse::fmatch(src_files, grp_paths)
        if (anyNA(file_pos)) {
            file_pos <- collapse::fmatch(
                normalizePath(src_files, winslash = "/", mustWork = FALSE),
                grp_paths
            )
        }
        row_sk_i <- block_sk_i[file_pos]
        data.table::set(batch_dt, j = "__source_file", value = NULL)

        opt_cols <- intersect(
            c(
                "cell_methods",
                "time_kind",
                "bound_start_value",
                "bound_end_value",
                "time_bound_start",
                "time_bound_end",
                names(batch_dt)[startsWith(names(batch_dt), "climatology_")]
            ),
            names(batch_dt)
        )
        g_row_sk <- collapse::GRP(row_sk_i, sort = FALSE)
        row_sk_ids <- g_row_sk$groups[[1L]]
        row_splits <- collapse::gsplit(
            seq_len(nrow(batch_dt)),
            g_row_sk,
            use.g.names = FALSE
        )
        mixed_cols <- character()
        if (length(opt_cols) && length(row_sk_ids) > 1L) {
            has_non_na <- vapply(
                opt_cols,
                function(col) any(!is.na(batch_dt[[col]])),
                logical(1L)
            )
            mixed_cols <- opt_cols[has_non_na]
        }
        for (m in seq_along(row_sk_ids)) {
            sk_i <- row_sk_ids[[m]]
            sub_dt <- data.table::copy(collapse::ss(
                batch_dt,
                row_splits[[m]],
                check = FALSE
            ))
            needs_exact_schema <- length(mixed_cols) &&
                any(vapply(
                    mixed_cols,
                    function(col) collapse::allNA(sub_dt[[col]]),
                    logical(1L)
                ))
            if (needs_exact_schema) {
                sk_paths <- normalizePath(
                    valid_blocks$path[sk_splits[[sk_i]]],
                    winslash = "/",
                    mustWork = TRUE
                )
                sub_dt <- store_parquet__read_chunks(
                    conn,
                    sk_paths,
                    where = grp_pred,
                    union_by_name = TRUE
                )
            }
            n_pieces <- n_pieces + 1L
            pieces[[n_pieces]] <- subset_read__filter_source_values(
                sub_dt,
                needed_list[[sk_i]],
                time
            )
        }
    }

    values <- if (n_pieces) {
        unique(data.table::rbindlist(
            pieces[seq_len(n_pieces)],
            use.names = TRUE,
            fill = TRUE
        ))
    } else {
        data.table::data.table()
    }
    list(values = values, valid = valid, invalid = invalid)
}
# }}}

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
#' @param store Acquisition store directory or `EsgStore` object.
#' @param case_id Optional case labels to select.
#' @param site_id Optional site identifiers to select.
#' @param variables Optional climate variable names to select.
#' @param time Optional pair of native-calendar endpoints.
#' @return A list with values, neighborhoods, links and gaps.
#'   `gaps$incomplete_requests` identifies selected requests whose exact native
#'   coverage or checked selection receipt is missing, including empty native
#'   windows. A later successful window never clears an earlier request's gap.
#'   `gaps$directory` lists selected requests from incomplete or unknown File
#'   directories, separately from native data coverage.
#' @keywords internal
# read_subset {{{
read_subset <- function(
    store,
    case_id = NULL,
    site_id = NULL,
    variables = NULL,
    time = NULL
) {
    store_path <- if (inherits(store, "EsgStore")) {
        store$path
    } else {
        path.expand(store)
    }
    conn <- ddb_connect(
        file.path(store_path, "manifest.duckdb"),
        read_only = TRUE
    )
    on.exit(ddb_disconnect(conn), add = TRUE)
    wanted_variables <- variables
    links <- subset_read__links(conn, case_id = case_id, site_id = site_id)
    if (!is.null(wanted_variables)) {
        inventory <- store_catalog__read_in(
            conn,
            "subset_candidates",
            "variable_id",
            wanted_variables
        )
        selected_sources <- collapse::funique(
            inventory$source_key,
            sort = FALSE
        )
        links <- links[
            is.na(links$source_key) | links$source_key %in% selected_sources
        ]
    }
    source_keys <- collapse::funique(
        links$source_key[!is.na(links$source_key)],
        sort = FALSE
    )
    blocks <- subset_store__read_source_rows(conn, "subset_blocks", source_keys)
    membership <- unique(subset_store__read_source_rows(
        conn,
        "subset_neighborhoods",
        source_keys
    ))
    neighborhoods <- collapse::join(
        links,
        membership,
        on = c("source_key", "lon" = "target_lon", "lat" = "target_lat"),
        how = "inner",
        multiple = TRUE,
        suffix = c(".x", ".y"),
        keep.col.order = FALSE,
        verbose = 0L,
        overid = 2L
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
    block_read <- subset_read__blocks(
        conn,
        blocks,
        selections,
        wanted_variables = wanted_variables,
        time = time
    )
    demands <- subset_store__read_source_rows(
        conn,
        "subset_demands",
        source_keys
    )
    coverage <- opendap__coverage(
        links,
        demands,
        membership,
        blocks[block_read$valid]
    )
    incomplete <- links[!coverage$complete]
    affected <- collapse::funique(
        collapse::na_rm(incomplete$source_key),
        sort = FALSE
    )
    affected_jobs <- data.table::copy(subset_store__read_source_rows(
        conn,
        "subset_jobs",
        affected
    ))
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
        invalid_blocks = block_read$invalid
    )
    list(
        values = block_read$values,
        neighborhoods = neighborhoods,
        links = links,
        gaps = gaps
    )
}
# }}}

# vim: fdm=marker :
