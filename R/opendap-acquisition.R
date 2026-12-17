#' @include data-node-ranking.R
NULL

OPENDAP_COOLING_ERROR_PREFIX <- "Compatible OPeNDAP replicas are cooling until "

# Compare calendar fields lexically, rather than treating catalogue dates as
# Gregorian instants. Padding a published coarse upper bound with nines covers
# the whole final month/day/hour/minute/second in every supported CF calendar.
# Requests use zero clock padding, matching the raw neighborhood selector.
opendap__time_keys <- function(value, upper = FALSE) {
    if (!length(value)) {
        return(character())
    }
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

# Typed 0-row source metadata table matching the non-empty access plan attribute.
opendap__empty_source_metadata <- function() {
    data.table::data.table(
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
}

# Typed 0-row candidate plan preserving full schema and attributes so empty
# File catalogs flow cleanly through subset registration and unmatched reporting.
opendap__empty_access_plan <- function(selection, directory_complete) {
    out <- data.table::data.table(
        source_id = character(),
        experiment_id = character(),
        member_id = character(),
        grid_label = character(),
        table_id = character(),
        variable_id = character(),
        version = character(),
        checksum_type = character(),
        checksum = character(),
        size = character(),
        data_node = character(),
        url = character(),
        logical_id = character(),
        content_group = integer(),
        source_key = character(),
        file_start_year = integer(),
        file_stop_year = integer(),
        file_start_key = character(),
        file_stop_key = character(),
        priority = integer(),
        candidate_id = character(),
        record_index = integer()
    )
    attr(out, "selection") <- selection
    attr(out, "directory_complete") <- directory_complete
    attr(out, "source_metadata") <- opendap__empty_source_metadata()
    attr(out, "content_evidence") <- data.table::data.table(
        source_key = character(),
        version = character(),
        checksum_type = character(),
        checksum = character(),
        size = character()
    )
    attr(out, "http_replicas") <- stats::setNames(list(), character())
    out[]
}

# Combine candidate rows with pre-deduplication content evidence attached by
# opendap__access_plan() so colliding NA-URL replicas never hide size/checksum
# evidence or conflicts from opendap__record_content().
opendap__content_rows <- function(plan, rows = plan, source_key = NULL) {
    cols <- c("source_key", "version", "checksum_type", "checksum", "size")
    parts <- list()
    if (is.data.frame(rows) && nrow(rows) && all(cols %in% names(rows))) {
        parts[[length(parts) + 1L]] <- data.table::as.data.table(
            collapse::ss(rows, j = cols, check = FALSE)
        )
    }
    evidence <- attr(plan, "content_evidence", exact = TRUE)
    if (
        is.data.frame(evidence) &&
            nrow(evidence) &&
            all(cols %in% names(evidence))
    ) {
        if (!is.null(source_key)) {
            ev_idx <- collapse::whichv(evidence$source_key, source_key)
            evidence <- if (length(ev_idx)) {
                collapse::ss(evidence, ev_idx, check = FALSE)
            } else {
                evidence[0L]
            }
        }
        if (nrow(evidence)) {
            parts[[length(parts) + 1L]] <- data.table::as.data.table(
                collapse::ss(evidence, j = cols, check = FALSE)
            )
        }
    }
    if (!length(parts)) {
        return(rows)
    }
    data.table::as.data.table(collapse::funique(
        data.table::rbindlist(parts, use.names = TRUE),
        sort = FALSE
    ))
}

# Keep endpoint inventory separate from immutable climate content identity.
opendap__access_plan <- function(files, expand = TRUE) {
    checkmate::assert_flag(expand)
    directory <- opendap__directory(files$selection())
    docs <- query_result__state(files)$docs()
    if (nrow(docs) && expand) {
        files <- files$expand_replicas(service = "OPENDAP", all = TRUE)
        docs <- query_result__state(files)$docs()
    }
    if (!nrow(docs)) {
        return(opendap__empty_access_plan(
            files$selection(),
            directory$directory_complete
        ))
    }
    # Public parsed services retain every address; the legacy single-URL getter
    # deliberately selects only one and must keep that behavior for old callers.
    services <- files$url
    urls <- lapply(seq_len(nrow(docs)), function(i) {
        service <- services[[i]]
        matches <- service$url[service$service == "OPENDAP"]
        if (!length(matches)) NA_character_ else sub("[.]html$", "", matches)
    })
    http_url_lists <- lapply(seq_len(nrow(docs)), function(i) {
        service <- services[[i]]
        matches <- as.character(service$url[service$service == "HTTPServer"])
        matches <- matches[!is.na(matches) & nzchar(matches)]
        unique(matches)
    })
    http_urls <- vapply(
        http_url_lists,
        function(matches) {
            if (!length(matches)) NA_character_ else matches[[1L]]
        },
        character(1L)
    )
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
    # ESGF CMIP6 File records often expose `variant_label` without `member_id`;
    # fill absent `member_id` values so selector matching works on both forms.
    missing_member <- is.na(out$member_id) | !nzchar(out$member_id)
    if (any(missing_member)) {
        vl_col <- as.character(query_result__col(docs, "variant_label"))
        fill_vl <- missing_member & !is.na(vl_col) & nzchar(vl_col)
        if (any(fill_vl)) {
            data.table::set(
                out,
                i = which(fill_vl),
                j = "member_id",
                value = vl_col[fill_vl]
            )
        }
    }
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
        keys[rows] <- state__hash(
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
    # Capture one deduplicated CMIP6 DRS metadata row per source_key (including
    # HTTPServer download URLs for acquisition = "auto"/"http") without changing
    # the candidate table schema expected by existing OPeNDAP callers.
    raw_freq <- as.character(query_result__col(docs, "frequency"))
    raw_tbl <- as.character(query_result__col(docs, "table_id"))
    missing_freq <- is.na(raw_freq) | !nzchar(raw_freq)
    if (any(missing_freq)) {
        raw_freq[missing_freq] <- data.table::fcase(
            grepl("mon", raw_tbl[missing_freq], ignore.case = TRUE)    ,
            "mon"                                                      ,
            grepl("day", raw_tbl[missing_freq], ignore.case = TRUE)    ,
            "day"                                                      ,
            grepl("3hr", raw_tbl[missing_freq], ignore.case = TRUE)    ,
            "3hr"                                                      ,
            grepl("6hr", raw_tbl[missing_freq], ignore.case = TRUE)    ,
            "6hr"                                                      ,
            grepl("1hr|hr", raw_tbl[missing_freq], ignore.case = TRUE) ,
            "1hr"                                                      ,
            default = NA_character_
        )
    }
    raw_var_label <- as.character(query_result__col(docs, "variant_label"))
    raw_mem_label <- as.character(query_result__col(docs, "member_id"))
    missing_vl <- is.na(raw_var_label) | !nzchar(raw_var_label)
    raw_var_label[missing_vl] <- raw_mem_label[missing_vl]
    raw_title <- as.character(query_result__col(docs, "title"))
    drs_labels <- query_result__drs_labels(docs)$value
    missing_title <- is.na(raw_title) | !nzchar(raw_title)
    raw_title[missing_title] <- basename(drs_labels[missing_title])
    source_meta_all <- data.table::data.table(
        source_key = keys,
        logical_id = logical,
        source_id = as.character(query_result__col(docs, "source_id")),
        experiment_id = as.character(query_result__col(docs, "experiment_id")),
        variant_label = raw_var_label,
        grid_label = as.character(query_result__col(docs, "grid_label")),
        table_id = raw_tbl,
        frequency = raw_freq,
        variable_id = as.character(query_result__col(docs, "variable_id")),
        activity_id = as.character(query_result__col(docs, "activity_id")),
        institution_id = as.character(query_result__col(
            docs,
            "institution_id"
        )),
        version = as.character(query_result__col(docs, "version")),
        filename = raw_title,
        datetime_start = as.character(query_result__col(
            docs,
            "datetime_start"
        )),
        datetime_end = as.character(query_result__col(docs, "datetime_end")),
        url_download = http_urls,
        acquisition_method = NA_character_,
        dataset_id = as.character(query_result__col(docs, "dataset_id")),
        instance_id = as.character(query_result__col(docs, "instance_id")),
        tracking_id = as.character(query_result__col(docs, "tracking_id")),
        calendar = as.character(query_result__col(docs, "calendar"))
    )
    # Prefer a row with a non-NA HTTP download URL and identity metadata when
    # deduplicating replicas.
    data.table::setorderv(
        source_meta_all,
        cols = c(
            "source_key",
            "url_download",
            "tracking_id",
            "dataset_id",
            "instance_id"
        ),
        order = c(1L, 1L, 1L, 1L, 1L),
        na.last = TRUE
    )
    source_meta <- unique(source_meta_all, by = "source_key")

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
            state__hash(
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
    # Capture un-deduplicated content evidence before candidate_id deduplication
    # so multiple HTTP-only replicas colliding on url = NA never drop size or
    # checksum metadata from downstream opendap__record_content() validation.
    content_evidence <- data.table::as.data.table(data.table::copy(
        collapse::funique(
            collapse::ss(
                out,
                j = c(
                    "source_key",
                    "version",
                    "checksum_type",
                    "checksum",
                    "size"
                ),
                check = FALSE
            ),
            sort = FALSE
        )
    ))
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
    # Preserve all unique HTTPServer replica URLs per source_key (including
    # multiple HTTPServer services on one File record) so HTTP fallback can
    # fail over across every advertised mirror.
    http_by_key <- split(http_url_lists, keys)
    http_by_key <- lapply(http_by_key, function(entries) {
        u <- unlist(entries, use.names = FALSE)
        if (!length(u)) character() else unique(u[!is.na(u) & nzchar(u)])
    })
    attr(out, "selection") <- files$selection()
    attr(out, "directory_complete") <- directory$directory_complete
    attr(out, "source_metadata") <- source_meta
    attr(out, "content_evidence") <- content_evidence
    attr(out, "http_replicas") <- http_by_key
    out[]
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
    block_id <- state__hash(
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
    values <- collapse::join(
        chunk$values,
        chunk$time,
        on = c(
            "file_index",
            "time_index",
            if ("variable" %in% names(chunk$time)) "variable"
        ),
        how = "left",
        multiple = TRUE,
        suffix = c(".x", ".y"),
        keep.col.order = FALSE,
        verbose = 0L,
        overid = 2L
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
        cal_val <- if ("cf_calendar" %in% names(chunk$time)) {
            vals <- unique(as.character(chunk$time$cf_calendar))
            vals <- vals[!is.na(vals) & nzchar(vals)]
            if (length(vals)) vals[[1L]] else NA_character_
        } else {
            NA_character_
        }
        if (
            !is.na(cal_val) &&
                "subset_sources" %in% ddb_list_tables(conn)
        ) {
            ddb_exec(
                conn,
                sprintf(
                    "UPDATE subset_sources SET calendar = %s WHERE source_key = %s AND (calendar IS NULL OR calendar = '')",
                    ddb_literal(conn, cal_val),
                    ddb_literal(conn, job$source_key)
                )
            )
        }
    })
    # Only a durable owned commit can authorize reuse when resume is disabled.
    progress[[block_id]] <- TRUE
    unlink(c(path, receipt, pending, paste0(pending, ".json")))
    TRUE
}

# One source reader keeps its connection while writing bounded transfer files.
# These are transport artifacts; only the parent commits durable public results.
opendap__read_source <- function(job) {
    # The "missing required" wording classifies this guard as "source_metadata"
    # in opendap__failure_kind() instead of aborting the pool as "internal".
    if (
        !is.character(job$url) ||
            length(job$url) != 1L ||
            is.na(job$url) ||
            !nzchar(job$url)
    ) {
        stop("OPeNDAP candidate is missing required URL.", call. = FALSE)
    }
    began <- proc.time()[["elapsed"]]
    # netCDF-C otherwise prefetches small variables during nc_open(), before
    # any requested hyperslab. Only append DAP2 client flags to HTTP(S) URLs so
    # local NetCDF files (HTTP fallback or offline tests) open natively.
    open_target <- if (grepl("^https?://", job$url, ignore.case = TRUE)) {
        separator <- if (grepl("#", job$url, fixed = TRUE)) "&" else "#"
        paste0(job$url, separator, "noprefetch&nocache")
    } else {
        job$url
    }
    ds <- EsgDataset$new(open_target)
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

# Remove a per-attempt transport staging directory once its ticket finishes or
# its owning pool shuts down, preventing empty tmp/attempt-* accumulation.
# Disable wildcard expansion so store paths containing `[...]` or `*` never
# resolve to sibling directories.
opendap__cleanup_inbox <- function(path) {
    if (
        is.character(path) &&
            length(path) == 1L &&
            !is.na(path) &&
            nzchar(path) &&
            dir.exists(path)
    ) {
        status <- unlink(
            path,
            recursive = TRUE,
            force = TRUE,
            expand = FALSE
        )
        if (!identical(as.integer(status), 0L) && dir.exists(path)) {
            cli::cli_warn(
                "Could not remove temporary attempt directory {.path {path}}."
            )
        }
    }
    invisible(NULL)
}

# Check whether `node` is a single non-empty ESGF data-node identifier.
opendap__valid_node <- function(node) {
    is.character(node) && length(node) == 1L && !is.na(node) && nzchar(node)
}

# Count currently pending read jobs per ESGF data node across `indices` so the
# scheduler evaluates per-node concurrency ceilings in O(workers) per poll tick
# instead of scanning all queued states for every candidate. When `known_nodes`
# is supplied, preallocate every known node at 0L so same-tick increments update
# in place without growing the vector.
opendap__occupied_node_counts <- function(
    states,
    indices = seq_along(states),
    known_nodes = NULL
) {
    valid_known <- if (length(known_nodes)) {
        vals <- as.character(known_nodes)
        keep <- collapse::whichv(!is.na(vals) & nzchar(vals), TRUE)
        if (length(keep)) {
            collapse::funique(vals[keep], sort = FALSE)
        } else {
            character()
        }
    } else {
        character()
    }
    counts <- stats::setNames(integer(length(valid_known)), valid_known)
    if (!length(indices)) {
        return(counts)
    }
    nodes <- character(length(indices))
    n_nodes <- 0L
    for (idx in indices) {
        s <- states[[idx]]
        if (
            !is.null(s$ticket) &&
                identical(s$ticket$status, "pending") &&
                !is.null(s$job) &&
                identical(s$job$kind, "read") &&
                opendap__valid_node(s$job$data_node)
        ) {
            n_nodes <- n_nodes + 1L
            nodes[[n_nodes]] <- s$job$data_node
        }
    }
    if (!n_nodes) {
        return(counts)
    }
    g <- collapse::GRP(nodes[seq_len(n_nodes)], sort = FALSE)
    g_names <- as.character(g$groups[[1L]])
    g_sizes <- as.integer(g$group.sizes)
    if (!length(counts)) {
        return(stats::setNames(g_sizes, g_names))
    }
    extra <- setdiff(g_names, names(counts))
    if (length(extra)) {
        counts <- c(counts, stats::setNames(integer(length(extra)), extra))
    }
    counts[g_names] <- g_sizes
    counts
}

# Publish caller-owned completed blocks and their real data-read observations.
opendap__drain <- function(store, state, client) {
    if (
        is.null(state$job) ||
            is.null(state$job$inbox) ||
            !dir.exists(state$job$inbox)
    ) {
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
            changed <- state$coverage_changed <- state$acquired_blocks <- TRUE
            opendap__attempt(
                store,
                state$job,
                client,
                TRUE,
                open_seconds = chunk$open_seconds,
                elapsed_seconds = chunk$read_slices$elapsed_seconds,
                native_values = nrow(chunk$values),
                error_kind = "data",
                ledger = state$ledger
            )
        }
    }
    invisible(changed)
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
    files_state <- query_result__state(files)
    files_node <- files_state$index_node
    files_param <- files_state$parameter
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

opendap__env_has <- function(keys, env) {
    vapply(keys, exists, logical(1L), envir = env, inherits = FALSE)
}

opendap__resolve_directory <- function(files, dest, discover) {
    files_state <- query_result__state(files)
    needed <- discover &&
        isTRUE(files_state$context$directory_collection) &&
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
                    files_state$index_node,
                    files_state$parameter$serialize(type = "list"),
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

# Filter candidate rows to usable OPeNDAP HTTP(S) URLs or existing local paths,
# excluding placeholder NA/empty/unresolvable rows kept for demand inventory.
opendap__valid_candidates <- function(candidates) {
    if (is.null(candidates) || !nrow(candidates)) {
        return(candidates)
    }
    if (!"url" %in% names(candidates)) {
        return(candidates[0L])
    }
    cand_urls <- candidates$url
    non_na <- !is.na(cand_urls) & nzchar(cand_urls)
    is_valid_url <- rep(FALSE, length(cand_urls))
    if (any(non_na)) {
        u <- cand_urls[non_na]
        is_valid_url[non_na] <- grepl("^https?://", u, ignore.case = TRUE) |
            file.exists(u)
    }
    valid_url_idx <- collapse::whichv(is_valid_url, TRUE)
    if (length(valid_url_idx)) {
        collapse::ss(candidates, valid_url_idx, check = FALSE)
    } else {
        candidates[0L]
    }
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
    saved_demands <- subset_store__read_source_rows(
        ctx$conn,
        "subset_demands",
        keys
    )
    saved_membership <- subset_store__read_source_rows(
        ctx$conn,
        "subset_neighborhoods",
        keys
    )

    valid_cands <- opendap__valid_candidates(ctx$candidates)
    valid_prior <- opendap__valid_candidates(prior_candidates)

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
    g_prior <- group_by_sk(valid_prior)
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
        state$ledger <- ctx$ledger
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
        state$signature <- state__hash(
            "raw-demand-v1",
            key,
            as.data.frame(demand)
        )
        state$candidates <- slice_grp(valid_cands, g_cands, p_cands[[i]])
        # Reuse previously discovered endpoint inventory only under the exact
        # pinned source identity; directory rows never create a new demand.
        known <- slice_grp(valid_prior, g_prior, p_prior[[i]])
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
        state$http_replicas <- character()
        state$ticket <- state$job <- state$result <- state$error <- NULL
        state$tried <- new.env(hash = TRUE, parent = emptyenv())
        state$ranked <- NULL
        state$history_revision <- -1L
        state$round <- 0L
        state$discovered <- !ctx$discover
        state$finished <- state$complete <- state$acquired_blocks <- FALSE
        state$http_fallback_blocked <- FALSE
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
    inbox <- if (!is.null(state$job)) state$job$inbox else NULL
    on.exit({
        state$ticket <- state$job <- NULL
        opendap__cleanup_inbox(inbox)
    })
    if (inherits(state$ticket$error, "error")) {
        stop(state$ticket$error)
    }
    if (identical(state$job$kind, "discover")) {
        state$discovered <- TRUE
        if (is.null(state$error) && !is.null(state$result)) {
            if (!is.data.frame(state$result)) {
                stop(
                    "Replica discovery returned an unexpected result.",
                    call. = FALSE
                )
            }
            if (nrow(state$result)) {
                add_idx <- collapse::whichv(state$result$source_key, state$key)
                if (length(add_idx)) {
                    additions <- data.table::as.data.table(collapse::ss(
                        state$result,
                        add_idx,
                        check = FALSE
                    ))
                    # Validate content identity (including all pre-dedup docs
                    # that may have collided on url = NA) before persisting
                    # candidates or admitting discovered mirrors into state.
                    opendap__record_content(
                        ctx$conn,
                        opendap__content_rows(
                            state$result,
                            rows = additions,
                            source_key = state$key
                        )
                    )
                    opendap__register_candidates(ctx$conn, additions)
                    discovered_http <- attr(
                        state$result,
                        "http_replicas",
                        exact = TRUE
                    )
                    if (!is.null(discovered_http)) {
                        new_http <- as.character(discovered_http[[state$key]])
                        new_http <- new_http[
                            !is.na(new_http) & nzchar(new_http)
                        ]
                        if (length(new_http)) {
                            state$http_replicas <- unique(c(
                                state$http_replicas,
                                new_http
                            ))
                        }
                    }
                    valid_additions <- opendap__valid_candidates(additions)
                    if (nrow(valid_additions)) {
                        state$candidates <- unique(
                            data.table::rbindlist(
                                list(state$candidates, valid_additions),
                                fill = TRUE
                            ),
                            by = "candidate_id"
                        )
                        state$ranked <- NULL
                    }
                }
            }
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
        state$result,
        ledger = ctx$ledger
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
            # OPeNDAP already opened the compatible axis and proved no requested
            # time points fall in range; HTTP download would read the same empty window.
            state$http_fallback_blocked <- TRUE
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

opendap__select_candidate <- function(
    ctx,
    state,
    states,
    occupied_counts = NULL
) {
    # Guard against any NA/empty URL reaching read scheduling without doing
    # filesystem syscalls on every 20ms scheduler tick.
    cand <- if (nrow(state$candidates)) {
        urls <- state$candidates$url
        keep <- !is.na(urls) & nzchar(urls)
        if (all(keep)) {
            state$candidates
        } else {
            idx <- collapse::whichv(keep, TRUE)
            if (length(idx)) {
                collapse::ss(state$candidates, idx, check = FALSE)
            } else {
                state$candidates[0L]
            }
        }
    } else {
        state$candidates
    }
    n_cand <- nrow(cand)
    untried_idx <- if (!n_cand) {
        integer()
    } else if (!length(state$tried)) {
        seq_len(n_cand)
    } else {
        collapse::whichv(
            opendap__env_has(cand$candidate_id, state$tried),
            FALSE
        )
    }
    if (!length(untried_idx)) {
        if (!state$discovered) {
            return(list(kind = "discover", row = cand[0L]))
        }
        if (state$round < ctx$retries && n_cand) {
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
    if (is.null(occupied_counts)) {
        occupied_counts <- opendap__occupied_node_counts(states)
    }
    attempts <- ctx$attempt_history()
    # Recovery limits change only when evidence changes. Node-slot
    # waits must not rescan every failed task for every queued File.
    if (ctx$recovery_revision != ctx$history_revision) {
        nodes <- data.table::data.table(
            data_node = unique(c(ctx$candidates$data_node, attempts$data_node))
        )
        ctx$recovery_nodes <- stats::setNames(
            data_node_ranking__recovery_limits(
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
    cand_nodes <- cand$data_node[untried_idx]
    slots <- if (length(occupied_counts)) {
        vals <- as.integer(unname(occupied_counts[cand_nodes]))
        collapse::setv(vals, NA_integer_, 0L)
        vals
    } else {
        integer(length(cand_nodes))
    }
    limits <- as.integer(unname(ctx$recovery_nodes[cand_nodes]))
    collapse::setv(limits, NA_integer_, as.integer(ctx$node_workers))
    slot_ok <- collapse::whichv(slots < limits, TRUE)
    if (!length(slot_ok)) {
        return(NULL)
    }
    eligible_ids <- cand$candidate_id[untried_idx[slot_ok]]
    if (
        is.null(state$ranked) || state$history_revision != ctx$history_revision
    ) {
        state$ranked <- data_node_ranking__rank_opendap_candidates(
            cand,
            attempts,
            ctx$client
        )
        state$cooling_until <- opendap__cooling_until(
            state$ranked,
            attempts,
            ctx$client,
            ctx$replica_cooldown
        )
        state$history_revision <- ctx$history_revision
    }
    untried <- if (!length(state$tried)) {
        rep.int(TRUE, nrow(state$ranked))
    } else {
        !opendap__env_has(state$ranked$candidate_id, state$tried)
    }
    now <- as.double(Sys.time())
    ready <- state$cooling_until <= now
    if (!any(untried & ready)) {
        if (!state$discovered) {
            # Cooling known URLs is not evidence that no other
            # compatible Replica exists in the published catalogue.
            return(list(kind = "discover", row = cand[0L]))
        }
        need_recent <- identical(ctx$acquisition, "auto") ||
            (any(!untried & ready) && state$round < ctx$retries)
        if (
            need_recent &&
                (is.null(ctx$recent_attempts) ||
                    !identical(
                        ctx$recent_attempts_revision,
                        ctx$history_revision
                    ) ||
                    (now - ctx$recent_attempts_at) > 60)
        ) {
            cached_recent <- data.table::as.data.table(
                data_node_ranking__recent_attempts(
                    attempts,
                    ctx$client,
                    now
                )
            )
            if (nrow(cached_recent)) {
                data.table::setindexv(cached_recent, c("source_key", "url"))
            }
            ctx$recent_attempts <- cached_recent
            ctx$recent_attempts_revision <- ctx$history_revision
            ctx$recent_attempts_at <- now
        }
        # If an already-tried replica recovered out of cooldown (e.g., while
        # slow replica discovery ran) and still has retry budget, advance the
        # round to retry it instead of dropping into cooling or HTTP fallback.
        tried_ready_idx <- collapse::whichv(!untried & ready, TRUE)
        if (length(tried_ready_idx) && state$round < ctx$retries) {
            live_tried <- data_node_ranking__candidate_cooling_live(
                candidates = collapse::ss(
                    state$ranked,
                    tried_ready_idx,
                    check = FALSE
                ),
                attempts = attempts,
                client = ctx$client,
                retries = ctx$retries,
                now = now,
                recent = ctx$recent_attempts
            )
            if (any(live_tried)) {
                state$round <- state$round + 1L
                state$tried <- new.env(hash = TRUE, parent = emptyenv())
                return(NULL)
            }
        }
        # Preserve transiently cooling OPeNDAP sources for a later OPeNDAP retry
        # under acquisition = "auto" instead of falling back to full-file HTTP;
        # evaluate all currently cooling replicas (including endpoints already tried
        # this round) so a cooling sibling stays eligible alongside absent replicas.
        cooling_idx <- collapse::whichv(ready, FALSE)
        if (!length(cooling_idx)) {
            cooling_idx <- collapse::whichv(untried, TRUE)
        }
        if (identical(ctx$acquisition, "auto")) {
            cooling_cands <- collapse::ss(
                state$ranked,
                cooling_idx,
                check = FALSE
            )
            live_cooling <- data_node_ranking__candidate_cooling_live(
                candidates = cooling_cands,
                attempts = attempts,
                client = ctx$client,
                retries = ctx$retries,
                now = now,
                recent = ctx$recent_attempts
            )
            state$http_fallback_blocked <- any(live_cooling)
            deadline_val <- if (any(live_cooling)) {
                min(state$cooling_until[cooling_idx[live_cooling]])
            } else {
                min(state$cooling_until[cooling_idx])
            }
        } else {
            state$http_fallback_blocked <- FALSE
            deadline_val <- min(state$cooling_until[cooling_idx])
        }
        # No worker sleeps through cooling. Keep the missing
        # source explicit for a later call after the deadline.
        deadline <- format(
            as.POSIXct(
                deadline_val,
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
                OPENDAP_COOLING_ERROR_PREFIX,
                deadline,
                "."
            )
        )
        state$finished <- TRUE
        return(NULL)
    }
    pick_idx <- collapse::whichv(
        untried & ready & state$ranked$candidate_id %in% eligible_ids,
        TRUE
    )
    if (!length(pick_idx)) {
        return(NULL)
    }
    list(
        kind = "read",
        row = collapse::ss(state$ranked, pick_idx[[1L]], check = FALSE)
    )
}

opendap__submit_job <- function(ctx, pool, state, choice) {
    kind <- choice$kind
    row <- choice$row
    has_row <- nrow(row) > 0L
    inbox <- NULL
    subset_progress <- NULL
    submitted <- FALSE
    if (identical(kind, "read")) {
        dir.create(
            file.path(ctx$dest, "tmp"),
            recursive = TRUE,
            showWarnings = FALSE
        )
        inbox <- tempfile(
            pattern = "attempt-",
            tmpdir = file.path(ctx$dest, "tmp")
        )
        dir.create(inbox)
        on.exit(
            if (!submitted) opendap__cleanup_inbox(inbox),
            add = TRUE
        )
        subset_progress <- file.path(inbox, "progress.json")
    }
    identity <- opendap__saved_identity(ctx$conn, state$key)
    job <- list(
        source_key = state$key,
        publish_metadata = ctx$resume ||
            !nrow(subset_store__read_source_rows(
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
        subset_progress = subset_progress,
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
    submitted <- TRUE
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
        {
            if (!is.null(pool)) {
                if (is.null(session)) {
                    pool$close(force = TRUE)
                } else if (!completed_call) {
                    session$reset()
                }
            }
            if (!completed_call) {
                for (s in states) {
                    if (!is.null(s$job)) {
                        opendap__cleanup_inbox(s$job$inbox)
                    }
                }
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
    active_idx <- integer(workers)
    n_active <- 0L
    known_nodes <- if (is.data.frame(ctx$candidates) && nrow(ctx$candidates)) {
        vals <- as.character(ctx$candidates$data_node)
        keep <- collapse::whichv(!is.na(vals) & nzchar(vals), TRUE)
        if (length(keep)) {
            collapse::funique(vals[keep], sort = FALSE)
        } else {
            character()
        }
    } else {
        character()
    }
    # Each state has at most one active attempt. Queue only available worker
    # slots rather than serializing every File record into an unbounded queue.
    while (
        has_pending() ||
            (resolved$needed &&
                (is.null(directory_ticket) ||
                    directory_ticket$status == "pending"))
    ) {
        for (slot_i in seq_len(n_active)) {
            opendap__drain(
                ctx$store,
                states[[active_idx[[slot_i]]]],
                ctx$client
            )
        }
        pool$poll()
        next_active <- integer(workers)
        next_n <- 0L
        for (slot_i in seq_len(n_active)) {
            idx <- active_idx[[slot_i]]
            state <- states[[idx]]
            if (is.null(state$ticket)) {
                next
            }
            opendap__drain(ctx$store, state, ctx$client)
            if (state$ticket$status == "pending") {
                next_n <- next_n + 1L
                next_active[[next_n]] <- idx
                next
            }
            is_discover <- !is.null(state$job) &&
                identical(state$job$kind, "discover")
            opendap__collect_ticket(ctx, state)
            if (is_discover && nrow(state$candidates)) {
                cand_nodes <- as.character(state$candidates$data_node)
                keep <- collapse::whichv(
                    !is.na(cand_nodes) & nzchar(cand_nodes),
                    TRUE
                )
                if (length(keep)) {
                    known_nodes <- collapse::funique(
                        c(known_nodes, cand_nodes[keep]),
                        sort = FALSE
                    )
                }
            }
        }
        active_idx <- next_active
        n_active <- next_n
        if (n_active < workers) {
            idle_mask <- vapply(
                states,
                function(s) !s$finished && is.null(s$ticket),
                logical(1L)
            )
            idle_idx <- collapse::whichv(idle_mask, TRUE)
            if (length(idle_idx)) {
                occupied_counts <- opendap__occupied_node_counts(
                    states,
                    active_idx[seq_len(n_active)],
                    known_nodes = known_nodes
                )
                idle_rounds <- vapply(
                    states[idle_idx],
                    function(s) s$round,
                    integer(1L)
                )
                for (idx in idle_idx[order(idle_rounds)]) {
                    if (n_active >= workers) {
                        break
                    }
                    state <- states[[idx]]
                    choice <- opendap__select_candidate(
                        ctx,
                        state,
                        states,
                        occupied_counts = occupied_counts
                    )
                    if (is.null(choice)) {
                        next
                    }
                    opendap__submit_job(ctx, pool, state, choice)
                    n_active <- n_active + 1L
                    active_idx[[n_active]] <- idx
                    # Reflect newly submitted read slots immediately within the
                    # same tick so later idle states cannot over-dispatch past
                    # `node_workers` before the next pool poll.
                    if (identical(choice$kind, "read")) {
                        node <- choice$row$data_node[[1L]]
                        if (opendap__valid_node(node)) {
                            pos <- collapse::fmatch(
                                node,
                                names(occupied_counts)
                            )
                            if (!is.na(pos)) {
                                occupied_counts[[pos]] <- occupied_counts[[
                                    pos
                                ]] +
                                    1L
                            } else {
                                occupied_counts <- c(
                                    occupied_counts,
                                    stats::setNames(1L, node)
                                )
                            }
                        }
                    }
                }
            }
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

# Download one HTTPServer source (or resolve a local file in offline tests)
# with optional checksum verification for subset_blocks HTTP acquisition.
# opendap__http_download_source {{{
opendap__http_download_source <- function(
    url,
    dest_dir,
    filename = NULL,
    checksum = NULL,
    checksum_type = NULL,
    timeout = 180
) {
    checkmate::assert_string(url, min.chars = 1L)
    if (!grepl("^https?://", url, ignore.case = TRUE) && file.exists(url)) {
        local_path <- store_normalize_path(url)
        owned <- FALSE
    } else {
        dir.create(dest_dir, recursive = TRUE, showWarnings = FALSE)
        fname <- if (
            !is.null(filename) &&
                length(filename) == 1L &&
                !is.na(filename) &&
                nzchar(filename)
        ) {
            basename(filename)
        } else {
            paste0(state__hash(url), ".nc")
        }
        target_name <- sprintf(
            "%s-%s",
            substr(state__hash(url), 1L, 12L),
            fname
        )
        owned <- TRUE
        # Use synchronous workers = 0L with explicit dest directory and handle
        # cleanup so real HTTP(S) fallback transfers cannot leak worker pools.
        # Downloader requires an integer positive timeout (at least 30s).
        dl <- Downloader$new(
            dest = dest_dir,
            workers = 0L,
            timeout = as.integer(ceiling(max(30, as.numeric(timeout)))),
            retries = 2L
        )
        on.exit(try(dl$close(), silent = TRUE), add = TRUE)
        local_path <- dl$download(
            url = url,
            filename = target_name,
            progress = FALSE,
            overwrite = TRUE,
            resume = FALSE,
            block = TRUE
        )
        if (
            !is.character(local_path) ||
                length(local_path) != 1L ||
                !file.exists(local_path)
        ) {
            cli::cli_abort("HTTP download failed for {.val {url}}.")
        }
    }
    if (
        !is.null(checksum) &&
            length(checksum) == 1L &&
            !is.na(checksum) &&
            nzchar(checksum) &&
            !is.null(checksum_type) &&
            length(checksum_type) == 1L &&
            !is.na(checksum_type)
    ) {
        algo <- gsub("-", "", tolower(checksum_type), fixed = TRUE)
        if (algo %in% c("sha256", "md5")) {
            actual <- checksum_file(local_path, algo = algo)
            if (!identical(tolower(actual), tolower(checksum))) {
                if (isTRUE(owned) && file.exists(local_path)) {
                    unlink(local_path)
                }
                cli::cli_abort(
                    "HTTP downloaded file checksum mismatch for {.val {url}}."
                )
            }
        }
    }
    list(path = local_path, owned = owned)
}
# }}}

# Acquire one source_key via HTTP download (failing over across all available
# HTTPServer replica URLs) and slice its exact 2x2 native neighborhoods into
# subset_blocks using the same reader/commit pipeline as OPeNDAP.
# opendap__http_acquire_state {{{
opendap__http_acquire_state <- function(
    ctx,
    state,
    source_row,
    http_urls = NULL,
    keep_downloads = FALSE
) {
    urls <- unique(c(
        as.character(http_urls),
        as.character(source_row$url_download)
    ))
    urls <- urls[!is.na(urls) & nzchar(urls)]
    if (!length(urls)) {
        opendap__job_state(
            ctx$store,
            state$key,
            state$signature,
            "failed",
            "No HTTPServer download URL available."
        )
        state$finished <- TRUE
        return(FALSE)
    }
    content_rows <- subset_store__read_source_rows(
        ctx$conn,
        "subset_content",
        state$key
    )
    chk <- NA_character_
    chk_type <- NA_character_
    if (nrow(content_rows)) {
        # Select the first supported digest/algorithm pair from the same row so
        # a later discovered checksum is not masked by an earlier NA row.
        row_chk <- as.character(content_rows$checksum)
        row_type <- as.character(content_rows$checksum_type)
        row_algo <- gsub("-", "", tolower(row_type), fixed = TRUE)
        has_chk <- !is.na(row_chk) &
            nzchar(row_chk) &
            !is.na(row_algo) &
            row_algo %in% c("sha256", "md5")
        chk_idx <- collapse::whichv(has_chk, TRUE)
        if (length(chk_idx)) {
            chk <- row_chk[[chk_idx[[1L]]]]
            chk_type <- row_type[[chk_idx[[1L]]]]
        }
    }
    dl_dir <- if (isTRUE(keep_downloads)) {
        file.path(ctx$dest, "downloads", "subsets")
    } else {
        file.path(ctx$dest, "tmp", "http-fallback")
    }
    last_error <- NULL
    for (url in urls) {
        ok <- local({
            downloaded <- tryCatch(
                opendap__http_download_source(
                    url = url,
                    dest_dir = dl_dir,
                    filename = source_row$filename[[1L]],
                    checksum = chk,
                    checksum_type = chk_type,
                    timeout = ctx$timeout
                ),
                error = base::identity
            )
            if (inherits(downloaded, "error")) {
                last_error <<- downloaded
                return(FALSE)
            }
            on.exit(
                if (
                    !isTRUE(keep_downloads) &&
                        isTRUE(downloaded$owned) &&
                        file.exists(downloaded$path)
                ) {
                    unlink(downloaded$path)
                },
                add = TRUE
            )
            dir.create(
                file.path(ctx$dest, "tmp"),
                recursive = TRUE,
                showWarnings = FALSE
            )
            inbox <- tempfile(
                pattern = "http-attempt-",
                tmpdir = file.path(ctx$dest, "tmp")
            )
            dir.create(inbox, recursive = TRUE, showWarnings = FALSE)
            on.exit(opendap__cleanup_inbox(inbox), add = TRUE)

            saved_identity <- opendap__saved_identity(ctx$conn, state$key)
            var_id <- if (
                !is.na(source_row$variable_id[[1L]]) &&
                    nzchar(source_row$variable_id[[1L]])
            ) {
                source_row$variable_id[[1L]]
            } else if (nrow(state$candidates)) {
                state$candidates$variable_id[[1L]]
            } else {
                NA_character_
            }
            data_node <- if (grepl("^https?://", url, ignore.case = TRUE)) {
                sub("^https?://([^/]+).*$", "\\1", url)
            } else {
                "local-http"
            }
            job <- list(
                source_key = state$key,
                publish_metadata = ctx$resume ||
                    !nrow(subset_store__read_source_rows(
                        ctx$conn,
                        "subset_blocks",
                        state$key
                    )),
                kind = "read",
                dest = ctx$dest,
                url = downloaded$path,
                data_node = data_node,
                variable_id = var_id,
                links = state$links,
                completed = ctx$reusable(
                    opendap__valid_blocks(ctx$store, state$key)
                ),
                max_values = ctx$max_values,
                expected_bounds = saved_identity$bounds,
                contract = saved_identity$contract,
                inbox = inbox,
                subset_progress = file.path(inbox, "progress.json"),
                began = as.double(Sys.time()),
                files = NULL
            )
            state$job <- job
            state$coverage_changed <- FALSE
            res <- tryCatch(opendap__read_source(job), error = base::identity)
            opendap__drain(ctx$store, state, ctx$client)
            if (inherits(res, "error")) {
                last_error <<- res
                opendap__attempt(
                    ctx$store,
                    job,
                    ctx$client,
                    FALSE,
                    conditionMessage(res),
                    NULL,
                    ledger = ctx$ledger
                )
                return(FALSE)
            }
            state$result <- res
            state$error <- NULL
            opendap__attempt(
                ctx$store,
                job,
                ctx$client,
                TRUE,
                NA_character_,
                res,
                ledger = ctx$ledger
            )
            opendap__save_demands(ctx$conn, res$demands, ctx$dest)
            opendap__save_membership(ctx$conn, state$key, res$neighborhoods)
            blocks <- ctx$reusable(opendap__valid_blocks(ctx$store, state$key))
            state$complete <- opendap__source_complete(
                ctx$conn,
                state$links,
                state$key,
                blocks
            )
            if (!state$complete) {
                last_error <<- simpleError(
                    "No native values in the requested windows."
                )
                return(FALSE)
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
                list(neighborhoods = res$neighborhoods)
            )
            opendap__job_state(
                ctx$store,
                state$key,
                state$signature,
                "done",
                contract = contract
            )
            updated_meta <- data.table::copy(source_row)
            data.table::set(
                updated_meta,
                j = "acquisition_method",
                value = "http"
            )
            subset_store__record_sources(
                ctx$conn,
                updated_meta,
                store = ctx$store
            )
            state$finished <- TRUE
            TRUE
        })
        if (isTRUE(ok)) {
            return(TRUE)
        }
    }
    state$error <- last_error
    opendap__job_state(
        ctx$store,
        state$key,
        state$signature,
        "failed",
        if (inherits(last_error, "condition")) {
            conditionMessage(last_error)
        } else {
            "HTTP fallback acquisition failed."
        }
    )
    state$finished <- TRUE
    FALSE
}
# }}}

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
    verified_replicas = NULL,
    acquisition = c("opendap", "auto", "http"),
    keep_downloads = FALSE
) {
    acquisition <- match.arg(acquisition)
    checkmate::assert_flag(keep_downloads)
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
                verified_replicas = verified_replicas,
                acquisition = acquisition,
                keep_downloads = keep_downloads
            )
        })
    )
}

# Execute subset acquisition under an already-held manifest lock, reusing the
# open EsgStore across directory-completion phases in an explicit phase loop
# without lock re-acquisition or recursive re-entry.
# opendap__fetch_locked {{{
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
    verified_replicas = NULL,
    acquisition = c("opendap", "auto", "http"),
    keep_downloads = FALSE
) {
    acquisition <- match.arg(acquisition)
    checkmate::assert_flag(keep_downloads)
    # With resume=FALSE, a new public invocation ignores earlier coverage.
    # Its own committed block identities survive endpoint retries and
    # directory-completion phases.
    if (is.null(progress)) {
        progress <- new.env(hash = TRUE, parent = emptyenv())
    }
    conn <- store__conn(store)
    incoming_replicas <- opendap_recovery__validate_replicas(verified_replicas)
    tx <- function(table, column, keys, rows) {
        list(table = table, column = column, keys = keys, rows = rows)
    }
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
    client <- state__hash(Sys.info()[["nodename"]], network_id)
    current_run_id <- NULL
    current_dir_complete <- NA
    run_finalized <- TRUE
    on.exit(
        if (!run_finalized && !is.null(current_run_id) && ddb_is_valid(conn)) {
            try(
                opendap__update_run_status(
                    conn,
                    current_run_id,
                    "failed",
                    FALSE,
                    current_dir_complete
                ),
                silent = TRUE
            )
        },
        add = TRUE
    )

    repeat {
        resolved <- if (!is.null(files)) {
            opendap__resolve_directory(files, dest, discover)
        } else {
            list(files = NULL, needed = FALSE, path = NULL)
        }
        files <- resolved$files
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
            checkmate::assert_data_frame(requests, min.rows = 1L)
            req_source_keys <- NULL
            if ("source_key" %in% names(requests)) {
                raw_sk <- if (is.list(requests$source_key)) {
                    unlist(requests$source_key, use.names = FALSE)
                } else {
                    requests$source_key
                }
                if (length(raw_sk) && !anyNA(raw_sk)) {
                    req_source_keys <- collapse::funique(
                        as.character(raw_sk),
                        sort = FALSE
                    )
                }
            }
            base_candidates <- opendap__saved_candidates(
                conn,
                source_keys = req_source_keys
            )
            if (!nrow(base_candidates)) {
                has_any <- !is.null(req_source_keys) &&
                    nrow(ddb_query(
                        conn,
                        "SELECT 1 FROM subset_candidates LIMIT 1"
                    )) >
                        0L
                if (!has_any) {
                    stop(
                        "No subset acquisition state found in this store.",
                        call. = FALSE
                    )
                }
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
        opendap__record_content(
            conn,
            opendap__content_rows(base_candidates, rows = candidates)
        )
        source_meta <- if (!is.null(files)) {
            attr(base_candidates, "source_metadata", exact = TRUE)
        } else {
            NULL
        }
        if (!is.null(source_meta) && nrow(source_meta)) {
            subset_store__record_sources(conn, source_meta, store = store)
        }
        opendap_recovery__record_replicas(conn, effective_replicas)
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
        current_run_id <- run_id
        current_dir_complete <- directory$directory_complete
        run_finalized <- FALSE

        keys <- collapse::funique(
            collapse::na_rm(links$source_key),
            sort = FALSE
        )
        ledger_nodes <- if (isTRUE(discover)) {
            NULL
        } else if (length(keys)) {
            collapse::funique(
                collapse::na_rm(c(
                    candidates$data_node,
                    prior_candidates$data_node
                )),
                sort = FALSE
            )
        } else {
            character()
        }
        attempt_ledger <- subset_store__attempt_ledger(
            conn = conn,
            client = client,
            source_keys = if (isTRUE(discover)) NULL else keys,
            window_start = as.double(Sys.time()) -
                DATA_NODE_TELEMETRY_DEFAULTS$opendap_window_seconds,
            data_nodes = ledger_nodes
        )

        ctx <- list2env(
            c(
                config,
                list(
                    store = store,
                    conn = conn,
                    dest = dest,
                    client = client,
                    candidates = candidates,
                    files = files,
                    progress = progress,
                    verified_replicas = effective_replicas,
                    acquisition = acquisition,
                    ledger = attempt_ledger,
                    history_revision = 0L,
                    recent_attempts_revision = -1L,
                    recent_attempts = NULL,
                    recent_attempts_at = -Inf,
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
        # Read client-scoped observations from the append-through ledger so
        # scheduling ticks and attempt writes never rescan subset_attempts.
        ctx$attempt_history <- function() {
            hist <- ctx$ledger$history()
            ctx$history_revision <- ctx$ledger$revision()
            hist
        }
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
        pool_out <- if (identical(acquisition, "http")) {
            list(directory_result = NULL, directory_error = NULL)
        } else {
            opendap__run_pool(
                ctx,
                states,
                resolved,
                files,
                workers,
                timeout,
                session
            )
        }
        # Record "opendap" acquisition method on sources completed via OPeNDAP,
        # overwriting stale methods when blocks were newly acquired or forced.
        if (!identical(acquisition, "http") && length(states)) {
            dap_done <- vapply(
                states,
                function(s) isTRUE(s$complete),
                logical(1L)
            )
            if (any(dap_done)) {
                done_states <- states[dap_done]
                done_keys <- vapply(
                    done_states,
                    function(s) s$key,
                    character(1L)
                )
                done_acquired <- vapply(
                    done_states,
                    function(s) !isTRUE(resume) || isTRUE(s$acquired_blocks),
                    logical(1L)
                )
                done_meta <- subset_store__read_sources(conn, done_keys)
                if (nrow(done_meta)) {
                    pos <- collapse::fmatch(done_meta$source_key, done_keys)
                    force_tag <- !is.na(pos) & done_acquired[pos]
                    need_tag <- force_tag |
                        is.na(done_meta$acquisition_method) |
                        !nzchar(done_meta$acquisition_method)
                    if (any(need_tag)) {
                        data.table::set(
                            done_meta,
                            i = which(need_tag),
                            j = "acquisition_method",
                            value = "opendap"
                        )
                        subset_store__record_sources(
                            conn,
                            done_meta[need_tag],
                            store = store
                        )
                    }
                }
            }
        }
        # Optional HTTP acquisition/fallback into the exact same subset_blocks
        # store for incomplete sources when acquisition is "auto" or "http".
        if (acquisition %in% c("auto", "http") && length(states)) {
            pending_idx <- which(
                vapply(
                    states,
                    function(s) {
                        !isTRUE(s$complete) &&
                            (identical(acquisition, "http") ||
                                !isTRUE(s$http_fallback_blocked))
                    },
                    logical(1L)
                )
            )
            if (length(pending_idx)) {
                pending_keys <- vapply(
                    states[pending_idx],
                    function(s) s$key,
                    character(1L)
                )
                saved_sources <- subset_store__read_sources(conn, pending_keys)
                http_map <- if (!is.null(files)) {
                    attr(base_candidates, "http_replicas", exact = TRUE)
                } else {
                    NULL
                }
                for (idx in pending_idx) {
                    st <- states[[idx]]
                    src_rows <- saved_sources[
                        saved_sources$source_key == st$key
                    ]
                    if (nrow(src_rows)) {
                        opendap__http_acquire_state(
                            ctx = ctx,
                            state = st,
                            source_row = src_rows[1L],
                            http_urls = c(
                                if (!is.null(http_map)) http_map[[st$key]],
                                st$http_replicas
                            ),
                            keep_downloads = keep_downloads
                        )
                    } else if (identical(acquisition, "http")) {
                        opendap__job_state(
                            ctx$store,
                            st$key,
                            st$signature,
                            "failed",
                            "No HTTPServer download URL available."
                        )
                        st$finished <- TRUE
                    }
                }
            }
        }
        # Only index transport failures remain directory gaps. Invalid metadata,
        # implementation errors and caller-owned publication errors stay explicit.
        if (
            !is.null(pool_out$directory_error) &&
                opendap__failure_kind(pool_out$directory_error) != "transport"
        ) {
            stop(pool_out$directory_error)
        }
        if (
            !is.null(pool_out$directory_result) &&
                is.null(pool_out$directory_error)
        ) {
            completed <- opendap__completed_files(
                pool_out$directory_result,
                files
            )
            if (!is.null(completed)) {
                store__extract_cache_write(
                    resolved$path,
                    pool_out$directory_result
                )
                opendap__update_run_status(
                    conn,
                    run_id,
                    "superseded",
                    FALSE,
                    directory$directory_complete
                )
                run_finalized <- TRUE
                # Advance to the next acquisition phase under the same held lock
                # for newly found sources, carrying only this invocation's
                # durable block identities across phases.
                files <- completed
                next
            }
        }
        complete_flag <- all(vapply(
            states,
            function(s) s$complete,
            logical(1L)
        )) &&
            !anyNA(links$source_key)
        opendap__update_run_status(
            conn,
            run_id,
            if (complete_flag) "complete" else "incomplete",
            complete_flag,
            directory$directory_complete
        )
        run_finalized <- TRUE
        return(list(
            dest = dest,
            jobs = as.data.frame(subset_store__read_source_rows(
                conn,
                "subset_jobs",
                keys
            )),
            unmatched_requests = links[is.na(links$source_key)],
            directory_complete = directory$directory_complete,
            complete = complete_flag
        ))
    }
}
# }}}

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

# vim: fdm=marker :
