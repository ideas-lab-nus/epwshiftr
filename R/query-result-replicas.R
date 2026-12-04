#' @include data-node-ranking.R query-result.R
NULL

# Match source identities and repair service addresses using compatible replicas.

# query_result__identity {{{
query_result__identity <- function(docs) {
    instance_id <- as.character(query_result__col(docs, "instance_id"))
    master_id <- as.character(query_result__col(docs, "master_id"))
    version <- as.character(query_result__col(docs, "version"))
    has_instance <- !is.na(instance_id) & nzchar(instance_id)
    has_master_version <- !has_instance &
        !is.na(master_id) &
        nzchar(master_id) &
        !is.na(version) &
        nzchar(version)

    # Distributed File searches sometimes omit provider identity fields while
    # retaining a standard DRS filename that is stable across replica rows.
    logical_id <- tryCatch(
        query_result__file_key(data.table::as.data.table(docs)),
        error = function(error) rep(NA_character_, nrow(docs))
    )
    has_logical <- !has_instance &
        !has_master_version &
        !is.na(logical_id) &
        startsWith(logical_id, "drs:")

    key <- rep(NA_character_, nrow(docs))
    key[has_instance] <- paste(
        "instance_id",
        instance_id[has_instance],
        sep = "\r"
    )
    key[has_master_version] <- paste(
        "master_version",
        master_id[has_master_version],
        version[has_master_version],
        sep = "\r"
    )
    key[has_logical] <- paste(
        "logical_file",
        logical_id[has_logical],
        sep = "\r"
    )

    data.frame(
        key = key,
        instance_id = instance_id,
        master_id = master_id,
        version = version,
        logical_id = logical_id,
        has_instance = has_instance,
        has_master_version = has_master_version,
        has_logical = has_logical,
        check.names = FALSE,
        stringsAsFactors = FALSE
    )
}
# }}}

# query_result__identity_match {{{
query_result__identity_match <- function(target, candidates) {
    if (isTRUE(target$has_instance)) {
        return(which(
            candidates$has_instance &
                candidates$instance_id == target$instance_id
        ))
    }
    if (isTRUE(target$has_master_version)) {
        return(which(
            !is.na(candidates$master_id) &
                !is.na(candidates$version) &
                candidates$master_id == target$master_id &
                candidates$version == target$version
        ))
    }
    if (isTRUE(target$has_logical)) {
        return(which(
            candidates$has_logical &
                candidates$logical_id == target$logical_id
        ))
    }

    integer()
}
# }}}

# Reject replica rows whose available version, checksum, or size metadata
# proves they are not the same file content as the selected catalog record.
# query_result__compatible_content {{{
query_result__compatible_content <- function(target, candidates) {
    if (!nrow(candidates)) {
        return(logical())
    }
    compatible <- rep(TRUE, nrow(candidates))
    target_version <- as.character(query_result__col(target, "version"))[[1L]]
    candidate_version <- as.character(query_result__col(candidates, "version"))
    compare_version <- !is.na(target_version) &
        nzchar(target_version) &
        !is.na(candidate_version) &
        nzchar(candidate_version)
    compatible[compare_version] <-
        candidate_version[compare_version] == target_version

    target_checksum <- tolower(as.character(
        query_result__col(target, "checksum")
    )[[1L]])
    candidate_checksum <- tolower(as.character(
        query_result__col(candidates, "checksum")
    ))
    compare_checksum <- !is.na(target_checksum) &
        nzchar(target_checksum) &
        !is.na(candidate_checksum) &
        nzchar(candidate_checksum)
    # Digests from different declared algorithms are not comparable. Retain
    # legacy conservative comparison when either provider omits its algorithm.
    target_algorithm <- tolower(as.character(query_result__col(
        target,
        "checksum_type"
    ))[[1L]])
    candidate_algorithm <- tolower(as.character(query_result__col(
        candidates,
        "checksum_type"
    )))
    different_algorithm <- !is.na(target_algorithm) &
        nzchar(target_algorithm) &
        !is.na(candidate_algorithm) &
        nzchar(candidate_algorithm) &
        candidate_algorithm != target_algorithm
    compare_checksum <- compare_checksum & !different_algorithm
    compatible[compare_checksum] <- compatible[compare_checksum] &
        candidate_checksum[compare_checksum] == target_checksum

    target_size <- suppressWarnings(as.numeric(
        query_result__col(target, "size")
    )[[1L]])
    candidate_size <- suppressWarnings(as.numeric(
        query_result__col(candidates, "size")
    ))
    compare_size <- is.finite(target_size) & is.finite(candidate_size)
    compatible[compare_size] <- compatible[compare_size] &
        candidate_size[compare_size] == target_size
    compatible
}
# }}}

# Vectorized pairwise content compatibility check across pre-extracted
# metadata columns so large replica partitions avoid per-row data.frame slices.
# query_result__compatible_vecs {{{
query_result__compatible_vecs <- function(
    i,
    members,
    t_ver,
    t_csum,
    t_calgo,
    t_sz,
    c_ver = t_ver,
    c_csum = t_csum,
    c_calgo = t_calgo,
    c_sz = t_sz
) {
    if (!length(members)) {
        return(logical())
    }
    compatible <- rep(TRUE, length(members))

    tv <- t_ver[[i]]
    if (!is.na(tv) && nzchar(tv)) {
        mv <- c_ver[members]
        cmp <- !is.na(mv) & nzchar(mv)
        if (any(cmp)) {
            compatible[cmp] <- mv[cmp] == tv
        }
    }

    tc <- t_csum[[i]]
    if (!is.na(tc) && nzchar(tc)) {
        mc <- c_csum[members]
        cmp <- !is.na(mc) & nzchar(mc)
        if (any(cmp)) {
            ta <- t_calgo[[i]]
            if (!is.na(ta) && nzchar(ta)) {
                ma <- c_calgo[members]
                cmp <- cmp & !(!is.na(ma) & nzchar(ma) & ma != ta)
            }
            if (any(cmp)) {
                compatible[cmp] <- compatible[cmp] & mc[cmp] == tc
            }
        }
    }

    ts <- t_sz[[i]]
    if (is.finite(ts)) {
        ms <- c_sz[members]
        cmp <- is.finite(ms)
        if (any(cmp)) {
            compatible[cmp] <- compatible[cmp] & ms[cmp] == ts
        }
    }

    compatible
}
# }}}

# Assign File rows to logical-content groups without merging replicas whose
# known version, checksum, or size disagree. Pairwise compatibility prevents a
# metadata-sparse row from bridging two replicas that prove different content.
# query_result__compatible_file_groups {{{
query_result__compatible_file_groups <- function(docs) {
    n <- nrow(docs)
    if (!n) {
        return(integer())
    }
    logical_id <- tryCatch(
        query_result__file_key(data.table::as.data.table(docs)),
        error = function(error) paste0("row:", seq_len(n))
    )
    # Pre-extract compatibility columns once and partition by logical_id with
    # collapse::GRP()/gsplit(). Compatibility is strictly symmetric, so one
    # forward pass against each existing group's members suffices.
    ver <- as.character(query_result__col(docs, "version"))
    csum <- tolower(as.character(query_result__col(docs, "checksum")))
    calgo <- tolower(as.character(query_result__col(docs, "checksum_type")))
    sz <- suppressWarnings(as.numeric(query_result__col(docs, "size")))

    g_log <- collapse::GRP(logical_id, sort = FALSE)
    partitions <- collapse::gsplit(seq_len(n), g_log, use.g.names = FALSE)
    groups <- integer(n)
    group_count <- 0L
    for (rows in partitions) {
        if (length(rows) == 1L) {
            group_count <- group_count + 1L
            groups[[rows]] <- group_count
            next
        }
        first_group <- group_count
        local_groups <- vector("list", length(rows))
        local_count <- 0L
        for (i in rows) {
            assigned <- FALSE
            for (g_idx in seq_len(local_count)) {
                members <- local_groups[[g_idx]]
                if (
                    all(query_result__compatible_vecs(
                        i,
                        members,
                        ver,
                        csum,
                        calgo,
                        sz
                    ))
                ) {
                    local_groups[[g_idx]] <- c(members, i)
                    groups[[i]] <- first_group + g_idx
                    assigned <- TRUE
                    break
                }
            }
            if (!assigned) {
                local_count <- local_count + 1L
                local_groups[[local_count]] <- i
                group_count <- group_count + 1L
                groups[[i]] <- group_count
            }
        }
    }
    # Partition traversal can visit a later replica before another file's first
    # row. Restore the exact global first-appearance numbering for callers.
    collapse::GRP(
        groups,
        sort = FALSE,
        return.groups = FALSE,
        return.order = FALSE
    )$group.id
}
# }}}

# query_result__identity_in {{{
query_result__identity_in <- function(candidates, targets) {
    nc <- nrow(candidates)
    nt <- nrow(targets)
    keep <- rep(FALSE, nc)
    if (!nc || !nt) {
        return(keep)
    }

    # Filter NA keys before fmatch() because collapse::fmatch() matches NA to NA
    # whereas identity matching requires non-missing identifiers.
    t_inst <- targets$has_instance %in% TRUE & !is.na(targets$instance_id)
    c_inst <- candidates$has_instance %in% TRUE & !is.na(candidates$instance_id)
    if (any(t_inst) && any(c_inst)) {
        c_idx <- collapse::whichv(c_inst, TRUE)
        hits <- !is.na(collapse::fmatch(
            candidates$instance_id[c_idx],
            targets$instance_id[t_inst]
        ))
        keep[c_idx[hits]] <- TRUE
    }

    # Tier 2 matches any candidate with non-missing master_id + version, even
    # when the candidate also carries an instance_id.
    t_mv <- targets$has_master_version %in%
        TRUE &
        !is.na(targets$master_id) &
        !is.na(targets$version)
    c_mv <- !is.na(candidates$master_id) & !is.na(candidates$version)
    if (any(t_mv) && any(c_mv)) {
        c_idx <- collapse::whichv(c_mv, TRUE)
        t_idx <- collapse::whichv(t_mv, TRUE)
        hits <- !is.na(collapse::fmatch(
            list(candidates$master_id[c_idx], candidates$version[c_idx]),
            list(targets$master_id[t_idx], targets$version[t_idx]),
            overid = 2L
        ))
        keep[c_idx[hits]] <- TRUE
    }

    t_log <- targets$has_logical %in% TRUE & !is.na(targets$logical_id)
    c_log <- candidates$has_logical %in% TRUE & !is.na(candidates$logical_id)
    if (any(t_log) && any(c_log)) {
        c_idx <- collapse::whichv(c_log, TRUE)
        hits <- !is.na(collapse::fmatch(
            candidates$logical_id[c_idx],
            targets$logical_id[t_log]
        ))
        keep[c_idx[hits]] <- TRUE
    }

    keep
}
# }}}

# query_result__replica_store {{{
query_result__replica_store <- function(type, params) {
    store <- QueryParamStore$new()
    store$project(NULL)
    suppressWarnings(do.call(store$params, params))
    store$replica(NULL)
    store$latest(NULL)
    store$distrib(TRUE)
    store$type(type)
    store$format(QUERY_PARAM__FORMAT_JSON)
    store$fields("*")
    store$limit(this$data_max_limit)
    store$offset(0L)
    store
}
# }}}

# query_result__collect_stores {{{
query_result__collect_stores <- function(
    result,
    stores,
    type,
    index_node = NULL,
    all = TRUE,
    merge_params = list()
) {
    if (is.null(index_node)) {
        index_node <- query_result__index_node(result)
    } else {
        checkmate::assert_string(index_node)
        index_node <- query__normalize_node(index_node)
    }
    collected_parts <- lapply(stores, function(store) {
        query_result__collect_batched(
            index_node,
            store,
            facet = if (!is.null(store$state()$instance_id)) {
                "instance_id"
            } else {
                "master_id"
            },
            required_fields = query_result__required(type),
            all = all,
            limit = this$data_max_limit,
            constraints = FALSE
        )
    })
    collected <- query_result__merge_collects(collected_parts, stores[[1L]])
    # The result retains the original identity facet, not only its first shard.
    query_result__merge_params(collected$parameter, merge_params)
    response <- collected$response
    response$response$docs <- collected$docs

    query_result__new(
        query_result__generator(type),
        index_node,
        collected$parameter,
        response,
        context = collected$context
    )
}
# }}}

# query_result__collect_identity {{{
query_result__collect_identity <- function(
    result,
    identity,
    type,
    index_node = NULL,
    all = TRUE
) {
    type <- query_result__type(type)
    instance_id <- unique(identity$instance_id[identity$has_instance])
    instance_id <- instance_id[!is.na(instance_id) & nzchar(instance_id)]
    master_id <- unique(identity$master_id[identity$has_master_version])
    master_id <- master_id[!is.na(master_id) & nzchar(master_id)]

    stores <- list()
    if (length(instance_id)) {
        stores[[length(stores) + 1L]] <- query_result__replica_store(
            type,
            list(instance_id = instance_id)
        )
    }
    if (length(master_id)) {
        stores[[length(stores) + 1L]] <- query_result__replica_store(
            type,
            list(master_id = master_id)
        )
    }
    if (!length(stores)) {
        stores[[1L]] <- query_result__replica_store(type, list())
    }
    merge_params <- if (length(instance_id)) {
        list(instance_id = instance_id)
    } else {
        list(master_id = master_id)
    }
    query_result__collect_stores(
        result,
        stores,
        type = type,
        index_node = index_node,
        all = all,
        merge_params = merge_params
    )
}
# }}}

# query_result__collect_master {{{
query_result__collect_master <- function(
    result,
    master_id,
    type,
    index_node = NULL,
    all = TRUE
) {
    type <- query_result__type(type)
    checkmate::assert_character(
        master_id,
        any.missing = FALSE,
        min.len = 1L,
        unique = TRUE
    )
    stores <- list(query_result__replica_store(
        type,
        list(master_id = master_id)
    ))
    query_result__collect_stores(
        result,
        stores,
        type = type,
        index_node = index_node,
        all = all,
        merge_params = list(master_id = master_id)
    )
}
# }}}

# query_result__expand_by_identity {{{
query_result__expand_by_identity <- function(
    result,
    docs,
    type,
    index_node = NULL,
    all = TRUE
) {
    identity <- query_result__identity(docs)
    keys <- unique(identity$key[!is.na(identity$key) & nzchar(identity$key)])
    if (!length(keys)) {
        return(result)
    }
    expanded <- query_result__collect_identity(
        result,
        identity,
        type = type,
        index_node = index_node,
        all = all
    )
    expanded_docs <- query_result__docs(expanded)
    expanded_identity <- query_result__identity(expanded_docs)
    keep <- query_result__identity_in(expanded_identity, identity)
    query_result__with_docs(expanded, expanded_docs[keep, , drop = FALSE])
}
# }}}

# query_result__expand_files {{{
query_result__expand_files <- function(
    result,
    service = "HTTPServer",
    all = TRUE
) {
    query_result__expand_by_identity(
        result,
        result$to_data_table(),
        type = "File",
        all = all
    )
}
# }}}

# query_result__expand_datasets {{{
query_result__expand_datasets <- function(
    result,
    by = c("instance_id", "master_id"),
    all = TRUE,
    index_node = NULL
) {
    by <- match.arg(by)
    docs <- query_result__docs(result)
    if (!nrow(docs)) {
        return(result)
    }
    if (identical(by, "master_id")) {
        master_id <- as.character(query_result__col(docs, "master_id"))
        master_id <- unique(master_id[!is.na(master_id) & nzchar(master_id)])
        if (!length(master_id)) {
            return(result)
        }
        return(query_result__collect_master(
            result,
            master_id,
            type = "Dataset",
            index_node = index_node,
            all = all
        ))
    }
    query_result__expand_by_identity(
        result,
        docs,
        type = "Dataset",
        index_node = index_node,
        all = all
    )
}
# }}}

# query_result__repair_config {{{
query_result__repair_config <- function(check = NULL) {
    query_result__reach_config(
        check,
        include_level = TRUE,
        default_level = "data_node"
    )
}
# }}}

# query_result__merge_urls {{{
query_result__merge_urls <- function(result, extra_context = NULL) {
    context <- query_result__context(query_result__raw_context(result))
    urls <- unname(query_result__query_url_context(result))
    extra <- query_result__context(extra_context)
    if (!is.null(extra$query_url)) {
        urls <- c(urls, unname(extra$query_url))
    }
    context$query_url <- query_result__query_urls(urls, named = FALSE)
    context
}
# }}}

# query_result__align_docs {{{
query_result__align_docs <- function(docs, fields, template = NULL) {
    docs <- as.data.frame(docs, stringsAsFactors = FALSE)
    n <- nrow(docs)
    for (field in setdiff(fields, names(docs))) {
        is_list <- !is.null(template) &&
            field %in% names(template) &&
            is.list(template[[field]])
        docs[[field]] <- if (is_list) I(rep(list(NA), n)) else rep(NA, n)
    }

    docs[, fields, drop = FALSE]
}
# }}}

# query_result__merge_collects {{{
query_result__merge_collects <- function(results, params) {
    if (length(results) == 1L) {
        return(results[[1L]])
    }

    docs_list <- lapply(results, .subset2, "docs")
    fields <- unique(unlist(lapply(docs_list, names), use.names = FALSE))
    docs_list <- lapply(docs_list, query_result__align_docs, fields = fields)
    docs <- data.table::rbindlist(
        lapply(docs_list, data.table::as.data.table),
        fill = TRUE
    )
    docs <- as.data.frame(docs, stringsAsFactors = FALSE)

    response <- results[[length(results)]]$response
    response$response$docs <- docs
    response$response$numFound <- nrow(docs)
    response$response$start <- 0L

    contexts <- lapply(results, function(result) {
        query_result__context(result$context)
    })
    urls <- unlist(lapply(contexts, .subset2, "query_url"), use.names = FALSE)

    list(
        response = response,
        docs = docs,
        parameter = query_param__clone(params),
        context = list(
            query_url = query_result__query_urls(urls, named = FALSE)
        )
    )
}
# }}}

# query_result__repair_urls {{{
query_result__repair_urls <- function(
    result,
    service = c("OPENDAP", "HTTPServer"),
    index_node = NULL,
    check = NULL
) {
    service <- match.arg(service)
    check <- query_result__repair_config(check)
    type <- query_result__type(
        query_result__result_type(result),
        choices = c("File", "Aggregation")
    )

    docs <- query_result__docs(result)
    n <- nrow(docs)
    if (!n) {
        return(query_result__with_docs(result, docs))
    }

    reach <- result$reachable(
        service = service,
        level = check$level,
        check = check[names(check) != "level"]
    )
    needs_repair <- !(reach$reachable %in% TRUE)
    if (!any(needs_repair)) {
        return(query_result__with_docs(result, docs))
    }

    identity <- query_result__identity(docs)
    targets <- which(needs_repair)
    has_identity <- !is.na(identity$key[targets]) &
        nzchar(identity$key[targets])
    missing_identity <- targets[!has_identity]
    repair_targets <- targets[has_identity]

    if (length(missing_identity)) {
        cli::cli_warn(
            "Cannot repair {length(missing_identity)} {service} URL{?s} because `instance_id` or `master_id` + `version` is missing."
        )
    }
    if (!length(repair_targets)) {
        return(query_result__with_docs(result, docs))
    }

    out <- data.table::copy(data.table::as.data.table(docs))
    url_col <- if (is.null(out$url)) vector("list", n) else out$url
    repaired <- rep(FALSE, n)

    # Pre-extract target compatibility vectors once across repair attempts.
    t_ver <- as.character(query_result__col(docs, "version"))
    t_csum <- tolower(as.character(query_result__col(docs, "checksum")))
    t_calgo <- tolower(as.character(query_result__col(docs, "checksum_type")))
    t_sz <- suppressWarnings(as.numeric(query_result__col(docs, "size")))

    apply_candidates <- function(
        target_rows,
        cand_docs,
        cand_id,
        cand_reach,
        exclude_self = FALSE
    ) {
        cand_ok <- collapse::whichv(cand_reach$reachable %in% TRUE, TRUE)
        if (!length(cand_ok) || !length(target_rows)) {
            return(invisible(NULL))
        }

        c_ver <- as.character(query_result__col(cand_docs, "version"))
        c_csum <- tolower(as.character(query_result__col(
            cand_docs,
            "checksum"
        )))
        c_calgo <- tolower(as.character(query_result__col(
            cand_docs,
            "checksum_type"
        )))
        c_sz <- suppressWarnings(as.numeric(query_result__col(
            cand_docs,
            "size"
        )))
        c_lat <- cand_reach$latency_ms
        c_url <- cand_reach$url

        # Index reachable candidates by all 3 identity tiers once via GRP+gsplit.
        inst_ok <- cand_ok[
            cand_id$has_instance[cand_ok] %in%
                TRUE &
                !is.na(cand_id$instance_id[cand_ok])
        ]
        inst_splits <- list()
        inst_pos <- rep(NA_integer_, length(target_rows))
        t_is_inst <- identity$has_instance[target_rows] %in%
            TRUE &
            !is.na(identity$instance_id[target_rows])
        if (length(inst_ok) && any(t_is_inst)) {
            g_inst <- collapse::GRP(cand_id$instance_id[inst_ok], sort = FALSE)
            inst_splits <- collapse::gsplit(
                inst_ok,
                g_inst,
                use.g.names = FALSE
            )
            inst_pos[t_is_inst] <- collapse::fmatch(
                identity$instance_id[target_rows[t_is_inst]],
                g_inst$groups[[1L]]
            )
        }

        # Tier 2 matches any reachable candidate with non-missing master_id +
        # version (not gated on cand_id$has_master_version).
        mv_ok <- cand_ok[
            !is.na(cand_id$master_id[cand_ok]) &
                !is.na(cand_id$version[cand_ok])
        ]
        mv_splits <- list()
        mv_pos <- rep(NA_integer_, length(target_rows))
        t_is_mv <- !t_is_inst &
            (identity$has_master_version[target_rows] %in% TRUE) &
            !is.na(identity$master_id[target_rows]) &
            !is.na(identity$version[target_rows])
        if (length(mv_ok) && any(t_is_mv)) {
            g_mv <- collapse::GRP(
                list(cand_id$master_id[mv_ok], cand_id$version[mv_ok]),
                sort = FALSE
            )
            mv_splits <- collapse::gsplit(mv_ok, g_mv, use.g.names = FALSE)
            ti <- target_rows[t_is_mv]
            mv_pos[t_is_mv] <- collapse::fmatch(
                list(identity$master_id[ti], identity$version[ti]),
                g_mv$groups,
                overid = 2L
            )
        }

        log_ok <- cand_ok[
            cand_id$has_logical[cand_ok] %in%
                TRUE &
                !is.na(cand_id$logical_id[cand_ok])
        ]
        log_splits <- list()
        log_pos <- rep(NA_integer_, length(target_rows))
        t_is_log <- !t_is_inst &
            !t_is_mv &
            (identity$has_logical[target_rows] %in% TRUE) &
            !is.na(identity$logical_id[target_rows])
        if (length(log_ok) && any(t_is_log)) {
            g_log <- collapse::GRP(cand_id$logical_id[log_ok], sort = FALSE)
            log_splits <- collapse::gsplit(log_ok, g_log, use.g.names = FALSE)
            log_pos[t_is_log] <- collapse::fmatch(
                identity$logical_id[target_rows[t_is_log]],
                g_log$groups[[1L]]
            )
        }

        for (k in seq_along(target_rows)) {
            i <- target_rows[[k]]
            rows <- if (!is.na(inst_pos[[k]])) {
                inst_splits[[inst_pos[[k]]]]
            } else if (!is.na(mv_pos[[k]])) {
                mv_splits[[mv_pos[[k]]]]
            } else if (!is.na(log_pos[[k]])) {
                log_splits[[log_pos[[k]]]]
            } else {
                integer()
            }
            if (isTRUE(exclude_self) && length(rows)) {
                rows <- rows[rows != i]
            }
            if (!length(rows)) {
                next
            }
            compat <- query_result__compatible_vecs(
                i,
                rows,
                t_ver,
                t_csum,
                t_calgo,
                t_sz,
                c_ver,
                c_csum,
                c_calgo,
                c_sz
            )
            rows <- rows[compat]
            if (!length(rows)) {
                next
            }
            pick <- data_node_ranking__pick_fastest_url(
                c_lat[rows],
                tie_cols = rows
            )
            chosen <- rows[[pick]]
            # Repair only the requested service; the logical record and every
            # already-valid endpoint remain anchored to the original selection.
            url_col[[i]] <<- query_result__set_service_url(
                url_col[[i]],
                service,
                c_url[[chosen]]
            )
            repaired[[i]] <<- TRUE
        }
    }

    apply_candidates(
        repair_targets,
        docs,
        identity,
        reach,
        exclude_self = TRUE
    )

    can_collect <- identity$has_instance | identity$has_master_version
    external_targets <- repair_targets[
        !repaired[repair_targets] & can_collect[repair_targets]
    ]
    context <- query_result__context(query_result__raw_context(result))
    if (length(external_targets)) {
        candidates <- query_result__collect_identity(
            result,
            identity[external_targets, , drop = FALSE],
            type = type,
            index_node = index_node,
            all = TRUE
        )
        candidate_docs <- query_result__docs(candidates)
        context <- query_result__merge_urls(
            result,
            query_result__raw_context(candidates)
        )
        if (nrow(candidate_docs)) {
            candidate_reach <- candidates$reachable(
                service = service,
                level = check$level,
                check = check[names(check) != "level"]
            )
            apply_candidates(
                external_targets,
                candidate_docs,
                query_result__identity(candidate_docs),
                candidate_reach
            )
        }
    }

    if (any(repaired)) {
        data.table::set(out, j = "url", value = url_col)
    }

    unrepaired <- repair_targets[!repaired[repair_targets]]
    if (length(unrepaired)) {
        cli::cli_warn(
            "No reachable {service} replica found for {length(unrepaired)} record{?s}; keeping original record{?s}."
        )
    }

    query_result__with_docs(
        result,
        as.data.frame(out, stringsAsFactors = FALSE),
        context = context
    )
}
# }}}

# Replace selected service entries in one raw ESGF URL cell while preserving
# unrelated services exactly as returned by the index node.
# query_result__set_service_url {{{
query_result__set_service_url <- function(value, service, url) {
    value <- unlist(value, recursive = TRUE, use.names = FALSE)
    value <- as.character(value)
    parsed <- strsplit(value, "|", fixed = TRUE)
    keep <- !vapply(
        parsed,
        function(parts) {
            length(parts) == 3L && identical(parts[[3L]], service)
        },
        logical(1L)
    )
    value <- value[keep]
    if (!is.na(url) && nzchar(url)) {
        value <- c(value, paste(url, "application/netcdf", service, sep = "|"))
    }
    unique(value)
}
# }}}

# Describe one service without contacting its endpoint. Deferred HTTP rows use
# the same diagnostic shape as checked services so callers can distinguish a
# selected recovery candidate from evidence that it has already succeeded.
# query_result__deferred_service_rows {{{
query_result__deferred_service_rows <- function(result, service) {
    docs <- query_result__docs(result)
    n <- nrow(docs)
    data.table::data.table(
        record_index = seq_len(n),
        id = as.character(query_result__col(docs, "id")),
        data_node = as.character(query_result__col(docs, "data_node")),
        service = rep(service, n),
        url = query_result__service_url(result, service, service),
        reachable = rep(NA, n),
        latency_ms = rep(NA_real_, n),
        error = rep(NA_character_, n),
        check_level = rep("deferred", n),
        check_url = rep(NA_character_, n),
        check_cached = rep(FALSE, n)
    )
}
# }}}

# Check representative exact service endpoints across variables per data node.
# This is a preflight estimate; extraction still validates every selected file.
# query_result__sample_service_nodes {{{
query_result__sample_service_nodes <- function(
    result,
    service = "OPENDAP",
    check = NULL,
    sample_per_node = DATA_NODE_TELEMETRY_DEFAULTS$sample_per_node
) {
    checkmate::assert_count(sample_per_node, positive = TRUE)
    config <- query_result__reach_config(check)
    docs <- query_result__docs(result)
    urls <- query_result__service_url(result, service, service)
    data_node <- as.character(query_result__col(docs, "data_node"))
    variable_id <- as.character(query_result__col(docs, "variable_id"))
    valid_url <- !is.na(urls) & nzchar(urls) & query_result__url_http(urls)

    # Fall back to the service URL host only when catalog data_node metadata is
    # missing, preserving a stable grouping for otherwise usable records.
    node_key <- data_node
    missing_node <- valid_url & (is.na(node_key) | !nzchar(node_key))
    node_key[missing_node] <- sub(
        "^https?://([^/]+).*$",
        "\\1",
        urls[missing_node],
        ignore.case = TRUE
    )
    out <- query_result__deferred_service_rows(result, service)
    data.table::set(
        out,
        j = "error",
        value = data.table::fifelse(valid_url, NA_character_, "Missing URL.")
    )
    data.table::set(out, j = "check_level", value = "service_node_sample")

    valid_idx <- collapse::whichv(
        valid_url & !is.na(node_key) & nzchar(node_key),
        TRUE
    )
    if (length(valid_idx)) {
        n_rows <- nrow(docs)
        reach_vec <- out$reachable
        lat_vec <- out$latency_ms
        err_vec <- out$error
        chk_url_vec <- out$check_url
        chk_cached_vec <- out$check_cached

        node_grp <- collapse::GRP(node_key[valid_idx], sort = FALSE)
        node_members <- collapse::gsplit(
            valid_idx,
            node_grp,
            use.g.names = FALSE
        )

        for (members in node_members) {
            m_vars <- variable_id[members]
            has_var <- !is.na(m_vars) & nzchar(m_vars)
            if (any(has_var)) {
                var_idx <- members[has_var]
                var_grp <- collapse::GRP(m_vars[has_var], sort = FALSE)
                variables <- var_grp$groups[[1L]]
                var_member_list <- collapse::gsplit(
                    var_idx,
                    var_grp,
                    use.g.names = FALSE
                )
                variable_count <- min(
                    as.integer(sample_per_node),
                    length(variables)
                )
                variable_positions <- unique(as.integer(round(seq(
                    1,
                    length(variables),
                    length.out = variable_count
                ))))
                # Use the middle catalog file for each selected variable so the
                # sample is not concentrated at only the first scenario or year.
                sampled_urls <- vapply(
                    variable_positions,
                    function(pos) {
                        choices <- collapse::funique(
                            urls[var_member_list[[pos]]],
                            sort = FALSE
                        )
                        choices[[ceiling(length(choices) / 2)]]
                    },
                    character(1L)
                )
            } else {
                candidates <- collapse::funique(urls[members], sort = FALSE)
                sample_count <- min(
                    as.integer(sample_per_node),
                    length(candidates)
                )
                sample_positions <- unique(as.integer(round(seq(
                    1,
                    length(candidates),
                    length.out = sample_count
                ))))
                sampled_urls <- candidates[sample_positions]
            }
            checked <- query_result__reach_service_urls(
                sampled_urls,
                service = service,
                timeout = config$timeout,
                network_policy = config$network_policy,
                concurrency = config$concurrency,
                cache_seconds = config$cache_seconds,
                cache_failures_seconds = config$cache_failures_seconds
            )
            successes <- checked$reachable %in% TRUE
            # Every sampled variable must pass before a node can supply the full
            # catalog; exhaustive file validation follows during point extraction.
            required <- length(successes)
            node_ok <- required == length(sampled_urls) &&
                required > 0L &&
                all(successes)
            latency <- if (any(successes)) {
                stats::median(checked$latency_ms[successes], na.rm = TRUE)
            } else {
                NA_real_
            }
            if (!is.finite(latency)) {
                latency <- NA_real_
            }
            errors <- unique(checked$error[!successes])
            errors <- errors[!is.na(errors) & nzchar(errors)]
            node_error <- if (isTRUE(node_ok)) {
                NA_character_
            } else if (length(errors)) {
                errors[[1L]]
            } else {
                "Representative service checks failed."
            }
            reach_vec[members] <- node_ok
            lat_vec[members] <- latency
            err_vec[members] <- node_error
            chk_url_vec[members] <- sampled_urls[[1L]]
            chk_cached_vec[members] <- all(checked$check_cached %in% TRUE)
        }

        data.table::set(out, j = "reachable", value = reach_vec)
        data.table::set(out, j = "latency_ms", value = lat_vec)
        data.table::set(out, j = "error", value = err_vec)
        data.table::set(out, j = "check_url", value = chk_url_vec)
        data.table::set(out, j = "check_cached", value = chk_cached_vec)
    }
    out[]
}
# }}}

# Resolve the preferred OPeNDAP service before extraction and retain a
# compatible HTTPServer recovery candidate without checking it eagerly. The
# HTTP endpoint is checked and repaired only if execution actually falls back.
# query_result__resolve_file_services {{{
query_result__resolve_file_services <- function(
    result,
    index_node = NULL,
    check = NULL
) {
    if (!inherits(result, "EsgResultFile")) {
        cli::cli_abort(
            "File-service resolution requires an EsgResultFile object."
        )
    }
    services <- c("OPENDAP", "HTTPServer")
    sample_per_node <- if (is.null(check)) NULL else check$sample_per_node
    if (!is.null(sample_per_node)) {
        checkmate::assert_count(sample_per_node, positive = TRUE)
    }
    exact_check <- if (is.null(check)) {
        NULL
    } else {
        check[setdiff(names(check), "sample_per_node")]
    }
    original_docs <- query_result__docs(result)
    resolved <- stats::setNames(vector("list", length(services)), services)
    resolved_urls <- stats::setNames(vector("list", length(services)), services)
    diagnostics <- vector("list", length(services))
    contexts <- list(query_result__raw_context(result))

    for (i in seq_along(services)) {
        service <- services[[i]]
        if (identical(service, "OPENDAP")) {
            if (is.null(sample_per_node)) {
                current <- query_result__repair_urls(
                    result,
                    service = service,
                    index_node = index_node,
                    check = exact_check
                )
                diagnostics[[i]] <- data.table::as.data.table(current$reachable(
                    service = service,
                    level = "url",
                    check = exact_check[names(exact_check) != "level"]
                ))
            } else {
                # Distributed File catalogs already contain compatible replica
                # rows. Select among nodes that pass representative exact DDS
                # checks and defer exhaustive validation to point extraction.
                current <- result
                diagnostics[[i]] <- query_result__sample_service_nodes(
                    current,
                    service = service,
                    check = exact_check[names(exact_check) != "level"],
                    sample_per_node = sample_per_node
                )
            }
        } else {
            current <- result
            diagnostics[[i]] <- query_result__deferred_service_rows(
                current,
                service
            )
        }
        resolved[[service]] <- current
        resolved_urls[[service]] <- query_result__service_url(
            current,
            service,
            service
        )
        contexts[[length(contexts) + 1L]] <- query_result__raw_context(current)
    }

    n_orig <- nrow(original_docs)
    groups <- query_result__compatible_file_groups(original_docs)
    diag_selected <- lapply(diagnostics, function(d) rep(FALSE, nrow(d)))
    diag_selected_url <- lapply(diagnostics, function(d) {
        rep(NA_character_, nrow(d))
    })

    docs <- if (n_orig > 0L) {
        grp <- collapse::GRP(groups, sort = FALSE)
        member_list <- collapse::gsplit(
            seq_len(n_orig),
            grp,
            use.g.names = FALSE
        )
        n_groups <- length(member_list)
        replica_all <- as.logical(query_result__col(original_docs, "replica"))
        replica_all[is.na(replica_all)] <- TRUE
        diag_pos <- lapply(diagnostics, function(d) {
            collapse::fmatch(seq_len(n_orig), d$record_index)
        })
        diag_reach <- lapply(diagnostics, `[[`, "reachable")
        diag_lat <- lapply(diagnostics, `[[`, "latency_ms")
        orig_urls <- if (is.null(original_docs$url)) {
            rep(list(character()), n_orig)
        } else {
            original_docs$url
        }

        keep_base <- integer(n_groups)
        keep_urls <- vector("list", n_groups)
        keep_count <- 0L

        for (members in member_list) {
            non_rep <- collapse::whichv(replica_all[members], FALSE)
            base <- if (length(non_rep)) {
                members[[non_rep[[1L]]]]
            } else {
                members[[1L]]
            }
            row_url <- orig_urls[[base]]
            if (is.null(row_url)) {
                row_url <- character()
            }
            has_service <- FALSE
            for (i in seq_along(services)) {
                service <- services[[i]]
                check_rows <- diag_pos[[i]][members]
                values <- resolved_urls[[service]][members]
                available <- !is.na(check_rows) &
                    !is.na(values) &
                    nzchar(values)
                if (identical(service, "OPENDAP")) {
                    available <- available &
                        (diag_reach[[i]][check_rows] %in% TRUE)
                }
                chosen_url <- NA_character_
                if (any(available)) {
                    choices <- collapse::whichv(available, TRUE)
                    pick <- data_node_ranking__pick_fastest_url(
                        diag_lat[[i]][check_rows[choices]],
                        tie_cols = members[choices]
                    )
                    chosen_local <- choices[[pick]]
                    chosen_url <- values[[chosen_local]]
                    diagnostic_row <- check_rows[[chosen_local]]
                    diag_selected[[i]][[diagnostic_row]] <- TRUE
                    diag_selected_url[[i]][[diagnostic_row]] <- chosen_url
                    has_service <- TRUE
                }
                row_url <- query_result__set_service_url(
                    row_url,
                    service,
                    chosen_url
                )
            }
            if (has_service) {
                keep_count <- keep_count + 1L
                keep_base[[keep_count]] <- base
                keep_urls[[keep_count]] <- row_url
            }
        }

        if (keep_count > 0L) {
            idx <- keep_base[seq_len(keep_count)]
            docs_dt <- data.table::as.data.table(data.table::copy(
                collapse::ss(original_docs, idx, check = FALSE)
            ))
            url_val <- keep_urls[seq_len(keep_count)]
            if (
                is.null(original_docs$url) ||
                    inherits(original_docs$url, "AsIs")
            ) {
                url_val <- I(url_val)
            }
            data.table::set(
                docs_dt,
                j = "url",
                value = url_val
            )
            as.data.frame(docs_dt, stringsAsFactors = FALSE)
        } else {
            original_docs[0L, , drop = FALSE]
        }
    } else {
        original_docs[0L, , drop = FALSE]
    }

    for (i in seq_along(services)) {
        data.table::set(
            diagnostics[[i]],
            j = "selected",
            value = diag_selected[[i]]
        )
        data.table::set(
            diagnostics[[i]],
            j = "selected_url",
            value = diag_selected_url[[i]]
        )
    }
    context_urls <- unique(unlist(
        lapply(contexts, function(context) {
            unname(query_result__context(context)$query_url)
        }),
        use.names = FALSE
    ))
    context <- query_result__context(query_result__raw_context(result))
    context$query_url <- query_result__query_urls(context_urls, named = FALSE)
    list(
        result = query_result__with_docs(
            result,
            docs,
            context = context
        ),
        diagnostics = data.table::rbindlist(
            diagnostics,
            use.names = TRUE,
            fill = TRUE
        )
    )
}
# }}}

# query_result__http_fallback {{{
query_result__http_fallback <- function(
    result,
    indices,
    downloader,
    session_label = NULL,
    progress = TRUE,
    missing_message = "HTTPServer download URLs are missing."
) {
    checkmate::assert_integerish(
        indices,
        lower = 1L,
        any.missing = FALSE,
        min.len = 1L
    )
    checkmate::assert_string(missing_message, min.chars = 1L)

    # HTTPServer is deliberately deferred during normal OPeNDAP resolution.
    # Check the exact recovery subset here and search compatible replicas only
    # for files that genuinely require a full download.
    selected <- result$slice(as.integer(indices))
    workers <- tryCatch(as.integer(downloader$n_workers), error = function(e) {
        1L
    })
    if (length(workers) != 1L || is.na(workers) || workers < 1L) {
        workers <- 1L
    }
    network_policy <- tryCatch(downloader$network_policy, error = function(e) {
        NULL
    })
    selected <- query_result__repair_urls(
        selected,
        service = "HTTPServer",
        check = list(
            level = "url",
            concurrency = min(workers, 8L),
            network_policy = network_policy,
            cache_failures_seconds = 1800L
        )
    )
    plan <- selected$download_plan(
        replica = "current",
        service = "HTTPServer",
        check = FALSE
    )
    if (!nrow(plan)) {
        cli::cli_abort(
            "HTTPServer download URLs are missing for one or more file records."
        )
    }

    selected_indices <- seq_along(indices)
    missing <- setdiff(selected_indices, unique(plan$record_index))
    if (length(missing)) {
        cli::cli_abort(c(
            missing_message,
            "x" = "Missing HTTPServer URL: {query_result__record_labels(selected, missing)}"
        ))
    }

    session_id <- downloader$enqueue(plan, session_label = session_label)
    tasks <- downloader$run(session_id = session_id, progress = progress)
    failed <- tasks[
        !tasks[["status"]] %in% c("done", "skipped"),
        ,
        drop = FALSE
    ]
    if (nrow(failed)) {
        cli::cli_abort(
            "HTTP fallback download failed for {nrow(failed)} task(s). Inspect downloader$status(session_id = {.val {session_id}}) for details."
        )
    }

    plan_pos <- collapse::fmatch(selected_indices, plan$record_index)
    lfi <- plan$logical_file_id[plan_pos]
    task_pos <- rep(NA_integer_, length(lfi))
    ok_lfi <- !is.na(lfi)
    ok_tasks <- !is.na(tasks$logical_file_id)
    if (any(ok_lfi) && any(ok_tasks)) {
        t_idx <- collapse::whichv(ok_tasks, TRUE)
        task_pos[ok_lfi] <- t_idx[collapse::fmatch(
            lfi[ok_lfi],
            tasks$logical_file_id[t_idx]
        )]
    }
    paths <- tasks$target_path[task_pos]
    bad <- is.na(task_pos) | is.na(paths) | !nzchar(paths) | !file.exists(paths)
    if (any(bad)) {
        index <- selected_indices[[collapse::whichv(bad, TRUE)[[1L]]]]
        cli::cli_abort(
            "HTTP fallback completed but the downloaded file cannot be found for record {index}."
        )
    }
    unname(paths)
}
# }}}

# query_result__open_dataset
# Shared OPeNDAP open and HTTP fallback implementation for File and Aggregation
# results. Class-specific wrappers provide labels and error messages.
# query_result__open_dataset {{{
query_result__open_dataset <- function(
    result,
    which = NULL,
    fallback = c("ask", "auto", "error"),
    store = NULL,
    downloader = NULL,
    progress = getOption("epwshiftr.progress", interactive()),
    result_label = "File",
    empty_message,
    unavailable_message,
    http_missing_message
) {
    fallback <- match.arg(fallback)
    checkmate::assert_flag(progress)

    if (!result$count()) {
        cli::cli_abort(empty_message)
    }

    if (is.null(which)) {
        indices <- seq_len(result$count())
    } else if (is.character(which)) {
        checkmate::assert_character(
            which,
            any.missing = FALSE,
            min.len = 1L,
            unique = TRUE
        )
        checkmate::assert_subset(which, result$id, empty.ok = FALSE)
        indices <- match(which, result$id)
    } else {
        checkmate::assert_integerish(
            which,
            lower = 1L,
            upper = result$count(),
            any.missing = FALSE,
            min.len = 1L,
            unique = TRUE
        )
        indices <- as.integer(which)
    }

    # Pre-open OPeNDAP targets one by one so successful NetCDF handles can be
    # adopted by the final EsgDataset without reopening those URLs.
    urls <- result$url_opendap[indices]
    targets <- urls
    nc_handles <- vector("list", length(urls))
    opendap_errors <- vector("list", length(urls))
    failed <- rep(FALSE, length(urls))
    missing <- is.na(urls)

    # If any later validation or fallback step aborts, close handles that were
    # already opened during the preflight loop.
    close_preopened_handles <- function() {
        open_pos <- base::which(!vapply(nc_handles, is.null, logical(1L)))
        if (!length(open_pos)) {
            return(invisible(NULL))
        }

        dataset__close_handles(targets[open_pos], nc_handles[open_pos])
        nc_handles[open_pos] <<- vector("list", length(open_pos))
        invisible(NULL)
    }
    cleanup_preopened <- TRUE
    on.exit(
        if (isTRUE(cleanup_preopened)) {
            close_preopened_handles()
        },
        add = TRUE
    )

    # Close the progress bar explicitly so later fallback/download progress is
    # reported as a separate operation.
    progress_id <- dataset__progress_bar(
        progress,
        sprintf("Opening %s records", result_label),
        length(urls)
    )
    finish_opendap_progress <- function(ok) {
        if (!is.null(progress_id)) {
            dataset__progress_done(progress_id, ok)
            progress_id <<- NULL
        }
        invisible(NULL)
    }
    on.exit(finish_opendap_progress(FALSE), add = TRUE)

    for (j in seq_along(urls)) {
        if (missing[[j]]) {
            dataset__progress_update(progress_id, j)
            next
        }

        d <- NULL
        ok <- tryCatch(
            {
                d <- EsgDataset$new(urls[[j]])
                d$open(progress = FALSE)
                handles <- dataset__detach_handles(d)
                if (!length(handles) || is.null(handles[[1L]])) {
                    stop(
                        "Opened EsgDataset does not expose a transferable NetCDF handle.",
                        call. = FALSE
                    )
                }
                nc_handles[j] <- handles[1L]
                TRUE
            },
            error = function(e) {
                if (!is.null(d) && is.function(d$close)) {
                    d$close()
                }
                opendap_errors[[j]] <<- e
                FALSE
            }
        )
        failed[[j]] <- !ok
        dataset__progress_update(progress_id, j)
    }
    finish_opendap_progress(TRUE)

    fallback_pos <- base::which(missing | failed)
    if (length(fallback_pos)) {
        missing_pos <- base::which(missing)
        failed_pos <- base::which(failed)
        if (length(missing_pos)) {
            cli::cli_alert_warning(
                "OPeNDAP URLs are missing for {query_result__record_labels(result, indices[missing_pos])}."
            )
        }
        if (length(failed_pos)) {
            cli::cli_alert_warning(
                "OPeNDAP connection failed for {query_result__record_labels(result, indices[failed_pos])}."
            )
        }

        opendap_error <- if (length(failed_pos)) {
            opendap_errors[[failed_pos[[1L]]]]
        } else {
            NULL
        }
        if (fallback == "error") {
            details <- c(
                if (length(missing_pos)) {
                    "x" <- "Missing OPeNDAP URL: {query_result__record_labels(result, indices[missing_pos])}"
                },
                if (length(failed_pos)) {
                    "x" <- "Failed OPeNDAP open: {query_result__record_labels(result, indices[failed_pos])}"
                }
            )
            cli::cli_abort(
                c(unavailable_message, details),
                parent = opendap_error
            )
        }

        if (fallback == "ask") {
            if (!interactive()) {
                cli::cli_abort(
                    "Cannot ask for fallback in a non-interactive session. Use fallback = 'auto' to download via HTTP."
                )
            } else {
                answer <- utils::menu(
                    choices = c(
                        sprintf(
                            "Download %d file(s) via HTTP",
                            length(fallback_pos)
                        ),
                        "Cancel"
                    ),
                    title = "OPeNDAP is not available. What would you like to do?"
                )
                if (answer != 1L) {
                    cli::cli_abort("Operation cancelled by user.")
                }
            }
        }

        download_urls <- result$url_download[indices[fallback_pos]]
        if (
            any(is.na(download_urls)) &&
                is.null(store) &&
                is.null(downloader)
        ) {
            http_missing_pos <- fallback_pos[is.na(download_urls)]
            cli::cli_abort(c(
                http_missing_message,
                "x" = "Missing HTTPServer URL: {query_result__record_labels(result, indices[http_missing_pos])}"
            ))
        }

        # Only require a downloader after HTTP fallback is known to be necessary.
        downloader <- query_result__resolve_downloader(
            downloader,
            store,
            "HTTP fallback requires an explicit `store` or `downloader` so downloaded files are recoverable."
        )
        cli::cli_alert_info(
            "Downloading {length(fallback_pos)} file(s) via HTTP as fallback..."
        )
        targets[fallback_pos] <- query_result__http_fallback(
            result,
            indices[fallback_pos],
            downloader,
            progress = progress,
            missing_message = http_missing_message
        )
    }

    # Reuse pre-opened handles for successful OPeNDAP records and open only the
    # fallback-downloaded targets that still need handles.
    ds <- EsgDataset$new(targets)
    dataset__adopt_handles(ds, nc_handles)
    if (!isTRUE(ds$is_open)) {
        ds$open(progress = FALSE)
    }
    dataset__set_context(
        ds,
        query_result__update_selection_context(result, indices)
    )
    cleanup_preopened <- FALSE
    ds
}
# }}}

# vim: fdm=marker :
