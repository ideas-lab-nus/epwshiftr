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
    state <- query_result__state(result)
    if (is.null(index_node)) {
        index_node <- state$index_node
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
            constraints = FALSE,
            transport = state$transport
        )
    })
    collected <- query_result__merge_collects(collected_parts, stores[[1L]])
    # The result retains the original identity facet, not only its first shard.
    query_result__merge_params(collected$parameter, merge_params)
    response <- collected$response
    response$response$docs <- collected$docs

    out <- query_result__new(
        query_result__generator(type),
        index_node,
        collected$parameter,
        response,
        context = collected$context
    )
    query_result__set_transport(out, state$transport)
    out
}
# }}}

# Parse standard CMIP6 DRS facet tokens from an ESGF instance_id, master_id, or
# record id string. Returns a named list of bridge-accepted query parameters
# (empty list if the ID is not a standard CMIP6 DRS identifier). Hyphenated
# 6th tokens (e.g. DCPP `s2017-r32i1p1f1`) are emitted as `member_id` rather
# than `variant_label` so ORNL/LLNL bridge queries match hindcast ensembles.
# query_result__bridge_drs_from_id {{{
query_result__bridge_drs_from_id <- function(id, include_version = TRUE) {
    id <- as.character(id)
    if (length(id) != 1L || is.na(id) || !nzchar(id)) {
        return(list())
    }
    id <- sub("\\|.*$", "", id)
    parts <- strsplit(id, ".", fixed = TRUE)[[1L]]
    if (length(parts) < 9L || !identical(parts[[1L]], "CMIP6")) {
        return(list())
    }
    out <- list(
        project = parts[[1L]],
        activity_id = parts[[2L]],
        institution_id = parts[[3L]],
        source_id = parts[[4L]],
        experiment_id = parts[[5L]],
        table_id = parts[[7L]],
        variable_id = parts[[8L]],
        grid_label = parts[[9L]]
    )
    if (grepl("-", parts[[6L]], fixed = TRUE)) {
        out$member_id <- parts[[6L]]
    } else {
        out$variant_label <- parts[[6L]]
    }
    if (
        isTRUE(include_version) &&
            length(parts) >= 10L &&
            grepl("^v[0-9]{8}$", parts[[10L]])
    ) {
        out$version <- sub("^v", "", parts[[10L]])
    }
    out
}
# }}}

# Build deduplicated, bridge-compatible DRS facet query stores for replica
# discovery on ESGF 1.5 bridge nodes (which reject `instance_id` and
# `master_id` with HTTP 422 `extra_forbidden`). Extracts non-empty DRS columns
# from `docs`, fills missing core facets from row-level non-NA identity strings
# (`instance_id` -> `master_id` -> `id`), and also covers any explicit
# `identity` or `master_id` values absent from `docs`. Returns an empty list
# when no valid DRS constraints can be formed (never an unfiltered store).
# query_result__bridge_replica_stores {{{
query_result__bridge_replica_stores <- function(
    docs,
    type,
    identity = NULL,
    master_id = NULL,
    include_version = TRUE
) {
    drs_facets <- c(
        "project",
        "activity_id",
        "institution_id",
        "source_id",
        "experiment_id",
        "member_id",
        "variant_label",
        "sub_experiment_id",
        "table_id",
        "variable_id",
        "grid_label"
    )
    if (isTRUE(include_version)) {
        drs_facets <- c(drs_facets, "version")
    }

    scalar_val <- function(x) {
        if (is.null(x)) {
            return(NA_character_)
        }
        v <- unlist(x, recursive = TRUE, use.names = FALSE)
        v <- as.character(v)
        v <- v[!is.na(v) & nzchar(v)]
        if (length(v)) v[[1L]] else NA_character_
    }

    n_docs <- if (is.data.frame(docs)) nrow(docs) else 0L
    id_candidates <- if (!is.null(identity) && nrow(identity) > 0L) {
        vals <- c(identity$instance_id, identity$master_id)
        unique(vals[!is.na(vals) & nzchar(vals)])
    } else {
        character()
    }
    extra_masters <- if (length(master_id)) {
        unique(master_id[!is.na(master_id) & nzchar(master_id)])
    } else {
        character()
    }
    max_tuples <- n_docs + length(id_candidates) + length(extra_masters)
    if (max_tuples == 0L) {
        return(list())
    }

    tuples <- vector("list", max_tuples)
    n_tuples <- 0L
    seen <- new.env(hash = TRUE, parent = emptyenv())
    add_tuple <- function(params) {
        if (!length(params)) {
            return(invisible(NULL))
        }
        nms <- sort(names(params))
        key <- paste(
            vapply(
                nms,
                function(nm) paste0(nm, "=", params[[nm]]),
                character(1L)
            ),
            collapse = "&"
        )
        if (!exists(key, envir = seen, inherits = FALSE)) {
            assign(key, TRUE, envir = seen)
            n_tuples <<- n_tuples + 1L
            tuples[[n_tuples]] <<- params
        }
        invisible(NULL)
    }

    if (n_docs > 0L) {
        present <- intersect(drs_facets, names(docs))
        id_cols <- intersect(c("instance_id", "master_id", "id"), names(docs))
        for (i in seq_len(n_docs)) {
            params <- list()
            for (nm in present) {
                val <- scalar_val(docs[[nm]][[i]])
                if (!is.na(val)) {
                    if (identical(nm, "version")) {
                        val <- sub("^v", "", val)
                    }
                    params[[nm]] <- val
                }
            }
            # Fill any missing DRS facets from the first non-NA row identifier
            # (instance_id -> master_id -> id) so partial metadata rows never
            # issue overbroad queries.
            row_id <- NA_character_
            for (col in id_cols) {
                cand <- scalar_val(docs[[col]][[i]])
                if (!is.na(cand)) {
                    row_id <- cand
                    break
                }
            }
            if (!is.na(row_id)) {
                parsed <- query_result__bridge_drs_from_id(
                    row_id,
                    include_version = include_version
                )
                for (nm in names(parsed)) {
                    if (is.null(params[[nm]])) {
                        params[[nm]] <- parsed[[nm]]
                    }
                }
            }
            add_tuple(params)
        }
    }

    if (!n_tuples && length(id_candidates)) {
        for (cid in id_candidates) {
            add_tuple(query_result__bridge_drs_from_id(
                cid,
                include_version = include_version
            ))
        }
    }
    # Always cover explicit master_ids not present in `docs` so partial
    # overlap never drops requested master_ids.
    if (length(extra_masters)) {
        doc_masters <- if (n_docs > 0L) {
            query_result__col(docs, "master_id")
        } else {
            character()
        }
        missing_masters <- setdiff(extra_masters, doc_masters)
        for (mid in missing_masters) {
            add_tuple(query_result__bridge_drs_from_id(
                mid,
                include_version = include_version
            ))
        }
    }

    if (!n_tuples) {
        return(list())
    }
    lapply(tuples[seq_len(n_tuples)], function(params) {
        query_result__replica_store(type, params)
    })
}
# }}}

# Execute a bridge-node replica lookup using DRS stores, returning an empty
# typed EsgResult without issuing any remote request if no valid DRS query
# stores could be constructed.
# query_result__collect_bridge {{{
query_result__collect_bridge <- function(
    result,
    stores,
    type,
    index_node,
    all = TRUE
) {
    if (!length(stores)) {
        state <- query_result__state(result)
        empty_docs <- state$docs()[0L, , drop = FALSE]
        response <- list(
            responseHeader = list(status = 0L),
            response = list(numFound = 0L, start = 0L, docs = empty_docs)
        )
        out <- query_result__new(
            query_result__generator(type),
            index_node,
            query_result__replica_store(type, list()),
            response,
            context = state$context
        )
        query_result__set_transport(out, state$transport)
        return(out)
    }
    query_result__collect_stores(
        result,
        stores,
        type = type,
        index_node = index_node,
        all = all,
        merge_params = list()
    )
}
# }}}

# query_result__collect_identity {{{
query_result__collect_identity <- function(
    result,
    identity,
    type,
    index_node = NULL,
    all = TRUE,
    docs = NULL
) {
    type <- query_result__type(type)
    target_node <- if (is.null(index_node)) {
        query_result__state(result)$index_node
    } else {
        query__normalize_node(index_node)
    }
    if (query__is_bridge(target_node)) {
        target_docs <- if (!is.null(docs)) {
            docs
        } else {
            query_result__state(result)$docs()
        }
        stores <- query_result__bridge_replica_stores(
            target_docs,
            type = type,
            identity = identity,
            include_version = TRUE
        )
        return(query_result__collect_bridge(
            result,
            stores,
            type = type,
            index_node = target_node,
            all = all
        ))
    }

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
    target_node <- if (is.null(index_node)) {
        query_result__state(result)$index_node
    } else {
        query__normalize_node(index_node)
    }
    if (query__is_bridge(target_node)) {
        all_docs <- query_result__state(result)$docs()
        doc_master <- query_result__col(all_docs, "master_id")
        hit <- !is.na(doc_master) & doc_master %in% master_id
        target_docs <- if (any(hit)) all_docs[hit, , drop = FALSE] else NULL
        stores <- query_result__bridge_replica_stores(
            target_docs,
            type = type,
            master_id = master_id,
            include_version = FALSE
        )
        collected <- query_result__collect_bridge(
            result,
            stores,
            type = type,
            index_node = target_node,
            all = all
        )
        # DRS queries return all time-chunk files in a dataset; filter locally
        # so collect_master() preserves its exact master_id contract.
        coll_state <- query_result__state(collected)
        coll_docs <- coll_state$docs()
        if (nrow(coll_docs) > 0L) {
            coll_master <- query_result__col(coll_docs, "master_id")
            keep <- !is.na(coll_master) & coll_master %in% master_id
            if (!all(keep)) {
                collected <- coll_state$with_docs(coll_docs[
                    keep,
                    ,
                    drop = FALSE
                ])
            }
        }
        return(collected)
    }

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
        all = all,
        docs = docs
    )
    expanded_state <- query_result__state(expanded)
    expanded_docs <- expanded_state$docs()
    expanded_identity <- query_result__identity(expanded_docs)
    keep <- query_result__identity_in(expanded_identity, identity)
    expanded_state$with_docs(expanded_docs[keep, , drop = FALSE])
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
    docs <- query_result__state(result)$docs()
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

# Resolve the reachability check configuration used during replica URL repair,
# defaulting to data-node-level checks when unspecified.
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
    state <- query_result__state(result)
    context <- query_result__context(state$context)
    urls <- unname(state$query_url_context())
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
    state <- query_result__state(result)
    type <- query_result__type(
        state$result_type,
        choices = c("File", "Aggregation")
    )

    docs <- state$docs()
    n <- nrow(docs)
    if (!n) {
        return(state$with_docs(docs))
    }

    reach <- result$reachable(
        service = service,
        level = check$level,
        check = check[names(check) != "level"]
    )
    needs_repair <- !(reach$reachable %in% TRUE)
    if (!any(needs_repair)) {
        return(state$with_docs(docs))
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
        return(state$with_docs(docs))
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
    context <- query_result__context(state$context)
    if (length(external_targets)) {
        candidates <- query_result__collect_identity(
            result,
            identity[external_targets, , drop = FALSE],
            type = type,
            index_node = index_node,
            all = TRUE,
            docs = docs[external_targets, , drop = FALSE]
        )
        candidate_state <- query_result__state(candidates)
        candidate_docs <- candidate_state$docs()
        context <- query_result__merge_urls(
            result,
            candidate_state$context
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

    state$with_docs(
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
    state <- query_result__state(result)
    docs <- state$docs()
    n <- nrow(docs)
    data.table::data.table(
        record_index = seq_len(n),
        id = as.character(query_result__col(docs, "id")),
        data_node = as.character(query_result__col(docs, "data_node")),
        service = rep(service, n),
        url = state$service_url(service, service),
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
    state <- query_result__state(result)
    docs <- state$docs()
    urls <- state$service_url(service, service)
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
                cache_failures_seconds = config$cache_failures_seconds,
                transport = state$transport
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
    state <- query_result__state(result)
    original_docs <- state$docs()
    resolved <- stats::setNames(vector("list", length(services)), services)
    resolved_urls <- stats::setNames(vector("list", length(services)), services)
    diagnostics <- vector("list", length(services))
    contexts <- list(state$context)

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
        current_state <- query_result__state(current)
        resolved[[service]] <- current
        resolved_urls[[service]] <- current_state$service_url(
            service,
            service
        )
        contexts[[length(contexts) + 1L]] <- current_state$context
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
    context <- query_result__context(state$context)
    context$query_url <- query_result__query_urls(context_urls, named = FALSE)
    list(
        result = state$with_docs(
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

# vim: fdm=marker :
