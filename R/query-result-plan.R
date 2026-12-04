#' @include data-node-ranking.R query-result.R
NULL

# Rank source candidates and construct download plans from query results.

# query_result__download_plan {{{
query_result__download_plan <- function(
    result,
    service = "HTTPServer",
    check = FALSE,
    strategy = DATA_NODE_STRATEGIES,
    node_stats = NULL,
    network_policy = NULL,
    node_policy = NULL,
    check_concurrency = 1L,
    check_cache_seconds = DATA_NODE_TELEMETRY_DEFAULTS$check_cache_seconds
) {
    strategy <- data_node_ranking__strategy(strategy)
    checkmate::assert_string(service)
    checkmate::assert_flag(check)
    checkmate::assert_count(check_concurrency, positive = TRUE)
    checkmate::assert_count(check_cache_seconds, positive = FALSE)

    dt <- result$to_data_table()
    n <- nrow(dt)
    if (!n) {
        return(data.table::data.table())
    }
    urls <- query_result__service_url(result, service, service)
    filename <- if ("filename" %in% result$fields) {
        result$filename
    } else {
        query_result__col(dt, "title")
    }
    plan <- data.table::data.table(
        logical_file_id = query_result__file_key(dt),
        record_index = seq_len(n),
        file_key = query_result__col(dt, "file_key"),
        esgf_id = query_result__col(dt, "id"),
        dataset_id = query_result__col(dt, "dataset_id"),
        filename = filename,
        subdir = NA_character_,
        checksum = query_result__col(dt, "checksum"),
        checksum_type = tolower(query_result__col(
            dt,
            "checksum_type",
            "sha256"
        )),
        size = suppressWarnings(as.numeric(query_result__col(
            dt,
            "size",
            NA_real_
        ))),
        url = urls,
        service = service,
        data_node = query_result__col(dt, "data_node"),
        priority = seq_len(n),
        check_latency = NA_real_,
        check_throughput = NA_real_,
        check_cached = FALSE
    )
    keep_idx <- collapse::whichv(!is.na(plan$url) & nzchar(plan$url), TRUE)
    if (!length(keep_idx)) {
        return(plan[0L])
    }
    if (length(keep_idx) < nrow(plan)) {
        plan <- data.table::as.data.table(data.table::copy(
            collapse::ss(plan, keep_idx, check = FALSE)
        ))
    }
    checks <- NULL
    if (check) {
        checks <- query_result__latency_table(
            plan$url,
            data_node = plan$data_node,
            service = service,
            network_policy = network_policy,
            node_stats = node_stats,
            node_policy = node_policy,
            check_concurrency = check_concurrency,
            check_cache_seconds = check_cache_seconds
        )
    }
    data_node_ranking__rank_download_candidates(
        plan,
        node_stats = node_stats,
        strategy = strategy,
        service = service,
        node_policy = node_policy,
        check_table = checks
    )
}
# }}}

# query_result__resolve_downloader
# Resolve the shared downloader contract used by public download methods and
# HTTP fallback paths.
# query_result__resolve_downloader {{{
query_result__resolve_downloader <- function(
    downloader = NULL,
    store = NULL,
    message
) {
    if (!is.null(downloader)) {
        return(downloader)
    }
    if (!is.null(store)) {
        return(store$downloader())
    }

    cli::cli_abort(message)
}
# }}}

# query_result__download
# Shared implementation for File and Aggregation result downloads. The public
# wrappers keep class-specific argument defaults and delegate the common work here.
# query_result__download {{{
query_result__download <- function(
    result,
    downloader = NULL,
    store = NULL,
    replica,
    service = "HTTPServer",
    check = TRUE,
    strategy = DATA_NODE_STRATEGIES,
    check_concurrency = NULL,
    check_cache_seconds = DATA_NODE_TELEMETRY_DEFAULTS$check_cache_seconds,
    session_label = NULL,
    run = TRUE,
    ...
) {
    strategy <- data_node_ranking__strategy(strategy)
    downloader <- query_result__resolve_downloader(
        downloader,
        store,
        "`download()` requires an explicit `store` or persistent `downloader`."
    )

    # Reuse downloader history and network settings so ranking stays consistent
    # with explicit calls to $download_plan().
    node_stats <- tryCatch(
        downloader$data_nodes(service = service),
        error = function(e) NULL
    )
    network_policy <- tryCatch(downloader$network_policy, error = function(e) {
        NULL
    })
    node_policy <- tryCatch(downloader$node_policy, error = function(e) NULL)
    if (is.null(check_concurrency)) {
        check_concurrency <- min(max(downloader$n_workers, 1L), 8L)
    }

    # Let each result class keep its own $download_plan() replica semantics.
    plan <- result$download_plan(
        replica = replica,
        service = service,
        check = check,
        strategy = strategy,
        node_stats = node_stats,
        network_policy = network_policy,
        node_policy = node_policy,
        check_concurrency = check_concurrency,
        check_cache_seconds = check_cache_seconds
    )
    tryCatch(
        downloader$record_checks(plan, checked = check),
        error = function(e) NULL
    )
    session_id <- downloader$enqueue(plan, session_label = session_label)
    if (isTRUE(run)) {
        downloader$run(session_id = session_id, ...)
    }

    session_id
}
# }}}

# vim: fdm=marker :
