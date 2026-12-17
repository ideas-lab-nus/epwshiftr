#' @include utils.R
NULL

# Unified ESGF data-node ranking, strategy validation, cooldown/recovery
# policies, and read-measured host telemetry helpers across HTTP download,
# catalog candidate selection, and OPeNDAP subset acquisition.

# Shared strategy and telemetry defaults {{{

DATA_NODE_STRATEGIES <- c("fastest", "first", "stable")

DATA_NODE_TELEMETRY_DEFAULTS <- list(
    cooldown_after_failures = 3L,
    cooldown_seconds = 3600L,
    history_ttl_seconds = 14L * 24L * 3600L,
    min_attempts = 2L,
    check_cache_seconds = 3600L,
    sample_per_node = 3L,
    opendap_window_seconds = 86400,
    opendap_unobserved_prior_rate = 0.5,
    opendap_node_min_sources = 3L,
    opendap_max_backoff_exponent = 3L,
    http_404_410_backoff_factor = 8
)

# Validate and normalize a candidate ranking strategy against DATA_NODE_STRATEGIES.
# data_node_ranking__strategy {{{
data_node_ranking__strategy <- function(strategy = NULL) {
    if (is.null(strategy)) {
        return(DATA_NODE_STRATEGIES[[1L]])
    }
    match.arg(strategy, DATA_NODE_STRATEGIES)
}
# }}}

# Merge DATA_NODE_TELEMETRY_DEFAULTS and caller node_policy overrides into one
# validated host-owned telemetry policy list.
# data_node_ranking__policy {{{
data_node_ranking__policy <- function(node_policy = NULL) {
    policy <- DATA_NODE_TELEMETRY_DEFAULTS
    count_keys <- c(
        "cooldown_after_failures",
        "cooldown_seconds",
        "history_ttl_seconds",
        "min_attempts"
    )
    if (!is.null(node_policy)) {
        checkmate::assert_list(node_policy, names = "unique")
        for (nm in names(node_policy)) {
            if (!is.null(node_policy[[nm]])) {
                policy[[nm]] <- node_policy[[nm]]
            }
        }
    }
    for (nm in count_keys) {
        checkmate::assert_count(policy[[nm]], positive = TRUE, .var.name = nm)
        policy[[nm]] <- as.integer(policy[[nm]])
    }
    policy
}
# }}}

# }}}

# HTTP telemetry normalization and cached check resolution {{{

# Normalize downloader node history rows for one ESGF service, filtering expired
# entries against history_ttl_seconds and computing reliability and cooldown fields.
# data_node_ranking__http_stats {{{
data_node_ranking__http_stats <- function(
    node_stats,
    service = "HTTPServer",
    node_policy = NULL,
    now = Sys.time()
) {
    if (is.null(node_stats)) {
        return(NULL)
    }
    policy <- data_node_ranking__policy(node_policy)
    stats <- data.table::as.data.table(node_stats)
    required <- c(
        "data_node",
        "service",
        "success_count",
        "failure_count",
        "avg_latency"
    )
    if (!all(required %in% names(stats))) {
        return(NULL)
    }
    stats <- stats[stats[["service"]] == service]
    if (!nrow(stats)) {
        return(NULL)
    }
    if (
        "updated_at" %in%
            names(stats) &&
            !is.null(policy$history_ttl_seconds)
    ) {
        updated_at <- as.POSIXct(stats$updated_at, tz = "UTC")
        fresh <- is.na(updated_at) |
            updated_at >= now - policy$history_ttl_seconds
        stats <- stats[fresh]
        if (!nrow(stats)) {
            return(NULL)
        }
    }
    cols <- names(stats)
    n <- nrow(stats)
    opt_int <- function(col) {
        if (!col %in% cols) {
            return(rep(NA_integer_, n))
        }
        val <- suppressWarnings(as.integer(stats[[col]]))
        val[is.na(val)] <- 0L
        val
    }
    opt_num <- function(col) {
        if (!col %in% cols) {
            return(rep(NA_real_, n))
        }
        suppressWarnings(as.numeric(stats[[col]]))
    }
    opt_posix <- function(col) {
        if (!col %in% cols) {
            return(rep(as.POSIXct(NA), n))
        }
        as.POSIXct(stats[[col]], tz = "UTC")
    }
    n_ok <- opt_int("success_count")
    n_fail <- opt_int("failure_count")
    n_att <- n_ok + n_fail
    cooldown_until <- opt_posix("cooldown_until")
    data.table::data.table(
        data_node = as.character(stats$data_node),
        service = as.character(stats$service),
        node_success_count = n_ok,
        node_failure_count = n_fail,
        node_attempt_count = n_att,
        node_success_rate = data.table::fifelse(
            n_att > 0L,
            n_ok / n_att,
            NA_real_
        ),
        node_avg_latency = suppressWarnings(as.numeric(stats$avg_latency)),
        node_avg_throughput = opt_num("avg_throughput"),
        node_check_success_count = opt_int("check_success_count"),
        node_check_failure_count = opt_int("check_failure_count"),
        node_cooldown_until = cooldown_until,
        node_is_cooling_down = !is.na(cooldown_until) & cooldown_until > now,
        node_updated_at = opt_posix("updated_at"),
        node_last_check_at = opt_posix("last_check_at")
    )
}
# }}}

# Attach normalized node statistics and group-aware cooldown ranks onto a
# candidate table without altering row order or mutating the caller's object.
# data_node_ranking__apply_http_stats {{{
data_node_ranking__apply_http_stats <- function(
    plan,
    node_stats = NULL,
    service = "HTTPServer",
    node_policy = NULL,
    group_col = "logical_file_id",
    now = Sys.time()
) {
    out <- data.table::copy(data.table::as.data.table(plan))
    out <- data.table::setalloccol(out)
    n <- nrow(out)
    stats <- data_node_ranking__http_stats(
        node_stats,
        service = service,
        node_policy = node_policy,
        now = now
    )
    if (is.null(stats) || !n) {
        data.table::set(
            out,
            j = "node_success_count",
            value = rep(NA_integer_, n)
        )
        data.table::set(
            out,
            j = "node_failure_count",
            value = rep(NA_integer_, n)
        )
        data.table::set(
            out,
            j = "node_attempt_count",
            value = rep(NA_integer_, n)
        )
        data.table::set(out, j = "node_success_rate", value = rep(NA_real_, n))
        data.table::set(out, j = "node_avg_latency", value = rep(NA_real_, n))
        data.table::set(
            out,
            j = "node_avg_throughput",
            value = rep(NA_real_, n)
        )
        data.table::set(
            out,
            j = "node_check_success_count",
            value = rep(NA_integer_, n)
        )
        data.table::set(
            out,
            j = "node_check_failure_count",
            value = rep(NA_integer_, n)
        )
        data.table::set(
            out,
            j = "node_cooldown_until",
            value = rep(as.POSIXct(NA), n)
        )
        data.table::set(out, j = "node_is_cooling_down", value = rep(FALSE, n))
        data.table::set(
            out,
            j = "node_updated_at",
            value = rep(as.POSIXct(NA), n)
        )
        data.table::set(
            out,
            j = "node_last_check_at",
            value = rep(as.POSIXct(NA), n)
        )
        data.table::set(out, j = "node_cooldown_rank", value = rep(0L, n))
        return(out[])
    }

    stats <- collapse::funique(
        stats,
        cols = c("data_node", "service"),
        sort = FALSE
    )
    idx <- rep(NA_integer_, n)
    if ("service" %in% names(out)) {
        out_ok <- collapse::whichv(
            !is.na(out$data_node) & !is.na(out$service),
            TRUE
        )
        stat_ok <- collapse::whichv(
            !is.na(stats$data_node) & !is.na(stats$service),
            TRUE
        )
        if (length(out_ok) && length(stat_ok)) {
            idx[out_ok] <- stat_ok[collapse::fmatch(
                list(out$data_node[out_ok], out$service[out_ok]),
                list(stats$data_node[stat_ok], stats$service[stat_ok]),
                overid = 2L
            )]
        }
    } else {
        out_ok <- collapse::whichNA(out$data_node, invert = TRUE)
        stat_ok <- collapse::whichNA(stats$data_node, invert = TRUE)
        if (length(out_ok) && length(stat_ok)) {
            idx[out_ok] <- stat_ok[collapse::fmatch(
                out$data_node[out_ok],
                stats$data_node[stat_ok]
            )]
        }
    }

    stat_cols <- setdiff(names(stats), c("data_node", "service"))
    for (col in stat_cols) {
        data.table::set(out, j = col, value = stats[[col]][idx])
    }
    is_cool <- out$node_is_cooling_down %in% TRUE
    data.table::set(out, j = "node_is_cooling_down", value = is_cool)
    cool_rank <- data.table::fifelse(is_cool, 1L, 0L)

    # Reset cooldown penalty per group when every candidate in that group is
    # cooling down so all candidates remain eligible in fallback order.
    if (group_col %in% names(out) && any(cool_rank == 1L)) {
        grp <- out[[group_col]]
        not_cool_groups <- unique(grp[cool_rank == 0L])
        reset_rows <- which(cool_rank == 1L & !(grp %in% not_cool_groups))
        if (length(reset_rows)) {
            cool_rank[reset_rows] <- 0L
        }
    }
    data.table::set(out, j = "node_cooldown_rank", value = cool_rank)
    out[]
}
# }}}

# Resolve cached check latency and throughput from fresh node history so live
# URL checks can be skipped within check_cache_seconds.
# data_node_ranking__cached_check_metrics {{{
data_node_ranking__cached_check_metrics <- function(
    candidates,
    node_stats,
    service = "HTTPServer",
    check_cache_seconds = DATA_NODE_TELEMETRY_DEFAULTS$check_cache_seconds,
    node_policy = NULL,
    now = Sys.time()
) {
    data_node <- if (is.data.frame(candidates)) {
        as.character(candidates$data_node)
    } else {
        as.character(candidates)
    }
    n <- length(data_node)
    out <- data.table::data.table(
        check_latency = rep(NA_real_, n),
        check_throughput = rep(NA_real_, n),
        check_cached = rep(FALSE, n)
    )
    if (
        !n ||
            is.null(node_stats) ||
            is.null(check_cache_seconds) ||
            check_cache_seconds <= 0L
    ) {
        return(out)
    }
    stats <- data_node_ranking__http_stats(
        node_stats,
        service = service,
        node_policy = node_policy,
        now = now
    )
    if (is.null(stats) || !nrow(stats)) {
        return(out)
    }
    stats <- stats[!duplicated(stats$data_node)]
    idx <- match(data_node, stats$data_node)
    has <- !is.na(idx)
    if (!any(has)) {
        return(out)
    }
    cache_time <- as.POSIXct(
        rep(NA, n),
        origin = "1970-01-01",
        tz = "UTC"
    )
    last_check <- stats$node_last_check_at[idx[has]]
    updated <- stats$node_updated_at[idx[has]]
    cache_time[has] <- last_check
    missing_time <- is.na(cache_time[has])
    if (any(missing_time)) {
        cache_time[which(has)[missing_time]] <- updated[missing_time]
    }
    fresh <- !is.na(cache_time) & cache_time >= now - check_cache_seconds
    success <- has &
        (suppressWarnings(as.integer(stats$node_check_success_count[idx])) >
            0L |
            suppressWarnings(as.integer(stats$node_success_count[idx])) > 0L)
    latency <- suppressWarnings(as.numeric(stats$node_avg_latency[idx]))
    use_cache <- which(fresh & success & !is.na(latency))
    if (length(use_cache)) {
        data.table::set(
            out,
            i = use_cache,
            j = "check_latency",
            value = latency[use_cache]
        )
        data.table::set(
            out,
            i = use_cache,
            j = "check_throughput",
            value = suppressWarnings(as.numeric(
                stats$node_avg_throughput[idx[use_cache]]
            ))
        )
        data.table::set(out, i = use_cache, j = "check_cached", value = TRUE)
    }
    out[]
}
# }}}

# }}}

# Unified acquisition rankers {{{

# Rank HTTP download candidates per logical_file_id under the requested strategy,
# folding live/cached check metrics and read-measured host performance together.
# data_node_ranking__rank_download_candidates {{{
data_node_ranking__rank_download_candidates <- function(
    plan,
    node_stats = NULL,
    strategy = DATA_NODE_STRATEGIES,
    service = "HTTPServer",
    node_policy = NULL,
    check_table = NULL,
    now = Sys.time()
) {
    strategy <- data_node_ranking__strategy(strategy)
    out <- data.table::copy(data.table::as.data.table(plan))
    out <- data.table::setalloccol(out)
    if (!is.null(check_table) && nrow(out)) {
        if ("check_latency" %in% names(check_table)) {
            data.table::set(
                out,
                j = "check_latency",
                value = as.numeric(check_table$check_latency)
            )
        }
        if ("check_throughput" %in% names(check_table)) {
            data.table::set(
                out,
                j = "check_throughput",
                value = as.numeric(check_table$check_throughput)
            )
        }
        if ("check_cached" %in% names(check_table)) {
            data.table::set(
                out,
                j = "check_cached",
                value = as.logical(check_table$check_cached)
            )
        }
    }
    if (!"check_latency" %in% names(out)) {
        data.table::set(
            out,
            j = "check_latency",
            value = rep(NA_real_, nrow(out))
        )
    }
    if (!"check_throughput" %in% names(out)) {
        data.table::set(
            out,
            j = "check_throughput",
            value = rep(NA_real_, nrow(out))
        )
    }
    if (!"check_cached" %in% names(out)) {
        data.table::set(
            out,
            j = "check_cached",
            value = rep(FALSE, nrow(out))
        )
    }

    out <- data_node_ranking__apply_http_stats(
        out,
        node_stats = node_stats,
        service = service,
        node_policy = node_policy,
        group_col = "logical_file_id",
        now = now
    )
    if (!nrow(out)) {
        return(out[])
    }

    if (identical(strategy, "fastest")) {
        data.table::set(
            out,
            j = ".rank_check_missing",
            value = is.na(out$check_latency)
        )
        data.table::set(
            out,
            j = ".rank_check_tp_missing",
            value = is.na(out$check_throughput)
        )
        data.table::set(
            out,
            j = ".rank_node_missing",
            value = is.na(out$node_success_rate)
        )
        data.table::set(
            out,
            j = ".rank_node_tp_missing",
            value = is.na(out$node_avg_throughput)
        )
        data.table::setorderv(
            out,
            c(
                "logical_file_id",
                "node_cooldown_rank",
                ".rank_check_missing",
                "check_latency",
                ".rank_check_tp_missing",
                "check_throughput",
                ".rank_node_missing",
                "node_success_rate",
                "node_avg_latency",
                ".rank_node_tp_missing",
                "node_avg_throughput",
                "priority"
            ),
            c(1L, 1L, 1L, 1L, 1L, -1L, 1L, -1L, 1L, 1L, -1L, 1L),
            na.last = TRUE
        )
        for (col in c(
            ".rank_check_missing",
            ".rank_check_tp_missing",
            ".rank_node_missing",
            ".rank_node_tp_missing"
        )) {
            data.table::set(out, j = col, value = NULL)
        }
    } else if (identical(strategy, "stable")) {
        data.table::set(
            out,
            j = ".rank_node_missing",
            value = is.na(out$node_success_rate)
        )
        data.table::setorderv(
            out,
            c(
                "logical_file_id",
                "node_cooldown_rank",
                ".rank_node_missing",
                "node_success_rate",
                "data_node",
                "url",
                "priority"
            ),
            c(1L, 1L, 1L, -1L, 1L, 1L, 1L),
            na.last = TRUE
        )
        data.table::set(out, j = ".rank_node_missing", value = NULL)
    } else {
        data.table::setorderv(
            out,
            c("logical_file_id", "priority"),
            na.last = TRUE
        )
    }

    data.table::set(
        out,
        j = "priority",
        value = data.table::rowidv(out, cols = "logical_file_id")
    )
    out[]
}
# }}}

# Rank catalog download candidates per target_rel_path. Scientific metadata
# safety and version quality strictly outrank data-node telemetry so faster
# hosts never override retracted, deprecated, or older version selection.
# data_node_ranking__rank_catalog_candidates {{{
data_node_ranking__rank_catalog_candidates <- function(
    plan,
    node_stats = NULL,
    strategy = DATA_NODE_STRATEGIES,
    node_policy = NULL,
    now = Sys.time()
) {
    strategy <- data_node_ranking__strategy(strategy)
    out <- data.table::copy(data.table::as.data.table(plan))
    out <- data.table::setalloccol(out)
    if (!nrow(out)) {
        data.table::set(out, j = "candidate_rank", value = integer())
        return(out[])
    }
    for (name in c("latest", "replica", "retracted", "deprecated")) {
        if (!name %in% names(out)) {
            data.table::set(out, j = name, value = NA)
        }
    }
    data.table::set(out, j = "catalog_row_order", value = seq_len(nrow(out)))
    data.table::set(
        out,
        j = "retracted_order",
        value = data.table::fifelse(
            store__lgl(out$retracted) %in% TRUE,
            1L,
            0L
        )
    )
    data.table::set(
        out,
        j = "deprecated_order",
        value = data.table::fifelse(
            store__lgl(out$deprecated) %in% TRUE,
            1L,
            0L
        )
    )
    latest <- store__lgl(out$latest)
    data.table::set(
        out,
        j = "latest_order",
        value = data.table::fcase(
            latest %in% TRUE ,
            0L               ,
            is.na(latest)    ,
            1L               ,
            default = 2L
        )
    )
    data.table::set(
        out,
        j = "version_rank",
        value = store__version_rank(out$version)
    )
    data.table::set(
        out,
        j = "version_missing",
        value = is.na(out$version_rank)
    )
    data.table::set(
        out,
        j = "replica_order",
        value = data.table::fifelse(
            store__lgl(out$replica) %in% TRUE,
            1L,
            0L
        )
    )
    data.table::set(
        out,
        j = "https_order",
        value = data.table::fifelse(grepl("^https://", out$url), 0L, 1L)
    )

    use_node_stats <- !identical(strategy, "first") &&
        !is.null(node_stats) &&
        nrow(data.table::as.data.table(node_stats)) > 0L

    if (use_node_stats) {
        out <- data_node_ranking__apply_http_stats(
            out,
            node_stats = node_stats,
            service = "HTTPServer",
            node_policy = node_policy,
            group_col = "target_rel_path",
            now = now
        )
        data.table::set(
            out,
            j = ".rank_node_missing",
            value = is.na(out$node_success_rate)
        )
        if (identical(strategy, "fastest")) {
            data.table::set(
                out,
                j = ".rank_node_tp_missing",
                value = is.na(out$node_avg_throughput)
            )
            data.table::setorderv(
                out,
                c(
                    "target_rel_path",
                    "retracted_order",
                    "deprecated_order",
                    "latest_order",
                    "version_missing",
                    "version_rank",
                    "node_cooldown_rank",
                    ".rank_node_missing",
                    "node_success_rate",
                    "node_avg_latency",
                    ".rank_node_tp_missing",
                    "node_avg_throughput",
                    "replica_order",
                    "https_order",
                    "data_node",
                    "url",
                    "catalog_row_order"
                ),
                c(
                    1L,
                    1L,
                    1L,
                    1L,
                    1L,
                    -1L,
                    1L,
                    1L,
                    -1L,
                    1L,
                    1L,
                    -1L,
                    1L,
                    1L,
                    1L,
                    1L,
                    1L
                ),
                na.last = TRUE
            )
            data.table::set(out, j = ".rank_node_tp_missing", value = NULL)
        } else {
            data.table::setorderv(
                out,
                c(
                    "target_rel_path",
                    "retracted_order",
                    "deprecated_order",
                    "latest_order",
                    "version_missing",
                    "version_rank",
                    "node_cooldown_rank",
                    ".rank_node_missing",
                    "node_success_rate",
                    "replica_order",
                    "https_order",
                    "data_node",
                    "url",
                    "catalog_row_order"
                ),
                c(1L, 1L, 1L, 1L, 1L, -1L, 1L, 1L, -1L, 1L, 1L, 1L, 1L, 1L),
                na.last = TRUE
            )
        }
        data.table::set(out, j = ".rank_node_missing", value = NULL)
    } else {
        data.table::setorderv(
            out,
            c(
                "target_rel_path",
                "retracted_order",
                "deprecated_order",
                "latest_order",
                "version_missing",
                "version_rank",
                "replica_order",
                "https_order",
                "data_node",
                "url",
                "catalog_row_order"
            ),
            c(1L, 1L, 1L, 1L, 1L, -1L, 1L, 1L, 1L, 1L, 1L),
            na.last = TRUE
        )
    }

    data.table::set(
        out,
        j = "candidate_rank",
        value = data.table::rowidv(out, cols = "target_rel_path")
    )
    out[]
}
# }}}

# Choose the lowest-latency reachable candidate row index, breaking ties
# deterministically by optional tie columns and original candidate order.
# data_node_ranking__pick_fastest_url {{{
data_node_ranking__pick_fastest_url <- function(
    candidates,
    latency_col = "latency",
    tie_cols = NULL
) {
    if (is.data.frame(candidates)) {
        n <- nrow(candidates)
        if (!n) {
            return(integer())
        }
        latency <- suppressWarnings(as.numeric(candidates[[latency_col]]))
        latency[is.na(latency)] <- Inf
        args <- list(latency)
        for (col in tie_cols) {
            if (col %in% names(candidates)) {
                args[[length(args) + 1L]] <- candidates[[col]]
            }
        }
        args[[length(args) + 1L]] <- seq_len(n)
        return(do.call(order, args)[[1L]])
    }
    latency <- suppressWarnings(as.numeric(candidates))
    if (!length(latency)) {
        return(integer())
    }
    latency[is.na(latency)] <- Inf
    if (is.null(tie_cols)) {
        return(order(latency, seq_along(latency))[[1L]])
    }
    order(latency, tie_cols, seq_along(latency))[[1L]]
}
# }}}

# }}}

# OPeNDAP client-scoped ranking, cooldown, and recovery policy {{{

# Filter persisted OPeNDAP attempt rows to the current client within the
# configured trailing horizon.
# data_node_ranking__recent_attempts {{{
data_node_ranking__recent_attempts <- function(
    attempts,
    client,
    now,
    upper = TRUE,
    window_seconds = DATA_NODE_TELEMETRY_DEFAULTS$opendap_window_seconds
) {
    keep <- !is.na(attempts$client) &
        attempts$client == client &
        !is.na(attempts$observed_at) &
        attempts$observed_at >= now - window_seconds
    if (upper) {
        keep <- keep & attempts$observed_at <= now
    }
    keep <- !is.na(keep) & keep
    attempts[keep, , drop = FALSE]
}
# }}}

# Rank OPeNDAP access candidates from recent actual demand reads on this client
# only, aligning with ADR-0001 read-measured host performance.
# data_node_ranking__rank_opendap_candidates {{{
data_node_ranking__rank_opendap_candidates <- function(
    candidates,
    attempts,
    client,
    now = as.double(Sys.time())
) {
    if (!nrow(candidates)) {
        return(candidates)
    }
    recent <- data_node_ranking__recent_attempts(
        attempts,
        client,
        now,
        upper = FALSE
    )
    if (nrow(recent)) {
        keep_recent <- (!is.na(recent$native_values) &
            recent$native_values > 0) |
            (!is.na(recent$error_kind) & recent$error_kind == "transport")
        recent <- recent[!is.na(keep_recent) & keep_recent, , drop = FALSE]
    }
    if (!nrow(recent)) {
        ord <- order(candidates$priority)
        return(
            if (data.table::is.data.table(candidates)) {
                candidates[ord]
            } else {
                candidates[ord, , drop = FALSE]
            }
        )
    }

    recent_dt <- data.table::as.data.table(recent)
    failed_idx <- collapse::whichv(
        !is.na(recent_dt$success) & !recent_dt$success,
        TRUE
    )
    failed_file <- if (length(failed_idx)) {
        g_ep <- collapse::GRP(
            list(
                recent_dt$source_key[failed_idx],
                recent_dt$url[failed_idx]
            ),
            sort = FALSE,
            return.order = FALSE
        )
        ep_idx <- collapse::fmatch(
            list(candidates$source_key, candidates$url),
            g_ep$groups,
            overid = 2L
        )
        data.table::fifelse(
            is.na(ep_idx),
            0,
            as.numeric(g_ep$group.sizes[ep_idx])
        )
    } else {
        numeric(nrow(candidates))
    }

    dn_succ <- recent_dt$success %in%
        TRUE &
        !is.na(recent_dt$native_values) &
        recent_dt$native_values > 0
    dn_fail <- recent_dt$success %in% FALSE
    g_dn <- collapse::GRP(
        recent_dt$data_node,
        sort = FALSE,
        return.order = FALSE
    )
    n_succ <- collapse::fsum(
        as.integer(dn_succ),
        g = g_dn,
        na.rm = FALSE,
        use.g.names = FALSE
    )
    n_fail <- collapse::fsum(
        as.integer(dn_fail),
        g = g_dn,
        na.rm = FALSE,
        use.g.names = FALSE
    )
    node_speed <- rep(Inf, g_dn$N.groups)
    succ_rows <- collapse::whichv(dn_succ, TRUE)
    if (length(succ_rows)) {
        spv <- (recent_dt$elapsed_seconds[succ_rows] +
            recent_dt$open_seconds[succ_rows]) /
            recent_dt$native_values[succ_rows]
        g_succ <- collapse::GRP(
            recent_dt$data_node[succ_rows],
            sort = FALSE,
            return.order = FALSE
        )
        med_spv <- collapse::fmedian(
            spv,
            g = g_succ,
            na.rm = TRUE,
            use.g.names = FALSE
        )
        s_pos <- collapse::fmatch(g_succ$groups[[1L]], g_dn$groups[[1L]])
        node_speed[s_pos] <- med_spv
    }
    node_rate <- n_succ / pmax(1, n_succ + n_fail)
    n_idx <- collapse::fmatch(candidates$data_node, g_dn$groups[[1L]])
    prior_rate <- DATA_NODE_TELEMETRY_DEFAULTS$opendap_unobserved_prior_rate
    rate <- data.table::fifelse(is.na(n_idx), prior_rate, node_rate[n_idx])
    speed <- data.table::fifelse(is.na(n_idx), Inf, node_speed[n_idx])

    ord <- order(failed_file, -rate, speed, candidates$priority)
    if (data.table::is.data.table(candidates)) {
        candidates[ord]
    } else {
        candidates[ord, , drop = FALSE]
    }
}
# }}}

# Identify HTTP 404/410 or explicit file-not-found errors indicating a missing
# remote resource rather than a transient node outage.
# data_node_ranking__is_absent_error {{{
data_node_ranking__is_absent_error <- function(error) {
    if (!length(error)) {
        return(logical())
    }
    vals <- as.character(error)
    out <- logical(length(vals))
    ok <- !is.na(vals) & nzchar(vals)
    if (any(ok)) {
        out[ok] <- grepl(
            "(HTTP(/[0-9]+([.][0-9]+)?)?[^0-9]*|status[=: ]+)(404|410)\\b|404 Not Found|410 Gone|file not found|no such file",
            vals[ok],
            ignore.case = TRUE,
            perl = TRUE
        )
    }
    out
}
# }}}

# Extract failed attempt rows strictly after the latest native-value success,
# optionally restricted to specific error_kind categories.
# data_node_ranking__post_success_failures {{{
data_node_ranking__post_success_failures <- function(rows, kinds = NULL) {
    rows <- data.table::as.data.table(rows)
    if (!nrow(rows)) {
        return(rows)
    }
    success <- !is.na(rows$success) &
        rows$success &
        !is.na(rows$native_values) &
        rows$native_values > 0
    last_success <- max(c(-Inf, rows$observed_at[success]), na.rm = TRUE)
    failed <- !is.na(rows$success) &
        !rows$success &
        !is.na(rows$observed_at) &
        rows$observed_at > last_success
    if (!is.null(kinds)) {
        failed <- failed & !is.na(rows$error_kind) & rows$error_kind %in% kinds
    }
    rows[failed]
}
# }}}

# Compute an endpoint or corroborated node cooldown deadline from recent failed
# reads after the last native-value success.
# data_node_ranking__cooldown_deadline {{{
data_node_ranking__cooldown_deadline <- function(
    rows,
    seconds,
    node = FALSE,
    now = as.double(Sys.time()),
    min_sources = DATA_NODE_TELEMETRY_DEFAULTS$opendap_node_min_sources,
    max_exp = DATA_NODE_TELEMETRY_DEFAULTS$opendap_max_backoff_exponent,
    absent_factor = DATA_NODE_TELEMETRY_DEFAULTS$http_404_410_backoff_factor
) {
    rows <- data.table::as.data.table(rows)
    if (!nrow(rows)) {
        return(0)
    }
    kinds <- if (node) "transport" else c("transport", "source_coordinate")
    rows <- data_node_ranking__post_success_failures(rows, kinds = kinds)
    if (!nrow(rows)) {
        return(0)
    }
    absent <- data_node_ranking__is_absent_error(rows$error)
    if (node) {
        rows <- rows[
            !absent &
                grepl(
                    "timed out|timeout|execution deadline|connection reset|could not connect|failed to connect|could not resolve|HTTP(/[0-9]+([.][0-9]+)?)?[^0-9]*5[0-9]{2}|NetCDF:[[:space:]]*(DAP|I/O) failure",
                    rows$error,
                    ignore.case = TRUE
                )
        ]
        durations <- rows$elapsed_seconds
        durations <- durations[is.finite(durations) & durations >= 0]
        evidence_seconds <- min(
            DATA_NODE_TELEMETRY_DEFAULTS$opendap_window_seconds,
            max(300, seconds * absent_factor, 3 * max(c(0, durations)))
        )
        rows <- rows[rows$observed_at >= now - evidence_seconds]
        if (data.table::uniqueN(rows$source_key) < min_sources) {
            return(0)
        }
    }
    latest <- which.max(rows$observed_at)
    failures <- nrow(rows) - if (node) min_sources else 1L
    factor <- if (!node && absent[[latest]]) {
        absent_factor
    } else {
        2^min(max_exp, failures)
    }
    rows$observed_at[[latest]] + seconds * factor
}
# }}}

# Return one cooldown eligibility deadline per candidate in original row order.
# Fast-paths all-success histories and scopes endpoint/node grouping strictly to
# candidate entries with recent eligible failures so multi-thousand-file runs do
# not re-group every unrelated historical endpoint on each scheduling decision.
# data_node_ranking__cooling_until {{{
data_node_ranking__cooling_until <- function(
    candidates,
    attempts,
    client,
    seconds,
    now = as.double(Sys.time())
) {
    until <- numeric(nrow(candidates))
    if (!seconds || !nrow(candidates) || !nrow(attempts)) {
        return(until)
    }
    # Short-circuit before slicing `recent` when no failure in `attempts` can
    # ever produce a non-zero cooldown deadline.
    has_any_fail <- !is.na(attempts$success) &
        !attempts$success &
        !is.na(attempts$error_kind) &
        (attempts$error_kind == "transport" |
            attempts$error_kind == "source_coordinate") &
        !is.na(attempts$observed_at)
    if (!any(has_any_fail)) {
        return(until)
    }
    recent <- data.table::as.data.table(data_node_ranking__recent_attempts(
        attempts,
        client,
        now
    ))
    if (!nrow(recent)) {
        return(until)
    }
    ep_fail_idx <- collapse::whichv(
        !is.na(recent$success) &
            !recent$success &
            !is.na(recent$error_kind) &
            (recent$error_kind == "transport" |
                recent$error_kind == "source_coordinate") &
            !is.na(recent$observed_at),
        TRUE
    )
    if (!length(ep_fail_idx)) {
        return(until)
    }

    cand_dt <- data.table::as.data.table(candidates)
    fail_ep <- unique(collapse::ss(
        recent,
        ep_fail_idx,
        c("source_key", "url"),
        check = FALSE
    ))
    cand_ep <- unique(collapse::ss(
        cand_dt,
        j = c("source_key", "url"),
        check = FALSE
    ))
    hit_ep <- collapse::join(
        cand_ep,
        fail_ep,
        on = c("source_key", "url"),
        how = "semi",
        verbose = 0L,
        overid = 2L
    )
    if (nrow(hit_ep)) {
        ep_rows <- collapse::join(
            recent,
            hit_ep,
            on = c("source_key", "url"),
            how = "semi",
            verbose = 0L,
            overid = 2L
        )
        endpoints <- ep_rows[,
            list(deadline = data_node_ranking__cooldown_deadline(.SD, seconds)),
            by = c("source_key", "url")
        ]
        ep_idx <- collapse::fmatch(
            collapse::ss(cand_dt, j = c("source_key", "url"), check = FALSE),
            collapse::ss(endpoints, j = c("source_key", "url"), check = FALSE),
            nomatch = NA_integer_,
            overid = 2L
        )
        until <- endpoints$deadline[ep_idx]
        collapse::setv(until, NA_real_, 0)
    }

    node_fail_idx <- ep_fail_idx[recent$error_kind[ep_fail_idx] == "transport"]
    if (!length(node_fail_idx)) {
        return(until)
    }
    fail_nodes <- collapse::funique(
        recent$data_node[node_fail_idx],
        sort = FALSE
    )
    hit_nodes <- intersect(
        collapse::funique(cand_dt$data_node, sort = FALSE),
        fail_nodes
    )
    if (!length(hit_nodes)) {
        return(until)
    }
    node_rows <- collapse::ss(
        recent,
        recent$data_node %iin% hit_nodes,
        check = FALSE
    )
    nodes <- node_rows[,
        list(
            deadline = data_node_ranking__cooldown_deadline(
                .SD,
                seconds,
                node = TRUE,
                now = now
            )
        ),
        by = "data_node"
    ]
    node_idx <- collapse::fmatch(
        cand_dt$data_node,
        nodes$data_node,
        nomatch = NA_integer_
    )
    node_until <- nodes$deadline[node_idx]
    collapse::setv(node_until, NA_real_, 0)
    pmax(until, node_until)
}
# }}}

# Cap per-node concurrency to 1L on corroborated failed nodes until a native
# value read succeeds.
# data_node_ranking__recovery_limits {{{
data_node_ranking__recovery_limits <- function(
    candidates,
    attempts,
    client,
    seconds,
    workers,
    now = as.double(Sys.time())
) {
    limits <- rep.int(as.integer(workers), nrow(candidates))
    if (!seconds || !nrow(attempts) || !nrow(candidates)) {
        return(limits)
    }
    recent <- data_node_ranking__recent_attempts(attempts, client, now)
    rec_ok <- collapse::whichv(!is.na(recent$data_node), TRUE)
    if (!length(rec_ok)) {
        return(limits)
    }
    cand_dn <- candidates$data_node
    cand_valid <- collapse::whichv(!is.na(cand_dn), TRUE)
    if (!length(cand_valid)) {
        return(limits)
    }

    # Group recent attempts once by data_node so cooldown evaluation runs at
    # most once per observed candidate node instead of rescanning recent rows.
    g_rec <- collapse::GRP(recent$data_node[rec_ok], sort = FALSE)
    rec_nodes <- g_rec$groups[[1L]]
    c_match <- collapse::fmatch(cand_dn[cand_valid], rec_nodes)
    matched_pos <- collapse::whichNA(c_match, invert = TRUE)
    if (!length(matched_pos)) {
        return(limits)
    }

    rec_splits <- collapse::gsplit(rec_ok, g_rec, use.g.names = FALSE)
    is_tfail <- !is.na(recent$success) &
        !recent$success &
        !is.na(recent$error_kind) &
        recent$error_kind == "transport"
    capped_nodes <- logical(length(rec_nodes))
    for (gk in collapse::funique(c_match[matched_pos], sort = FALSE)) {
        r_idx <- rec_splits[[gk]]
        f_idx <- r_idx[is_tfail[r_idx]]
        if (!length(f_idx)) {
            next
        }
        latest <- max(recent$observed_at[f_idx])
        deadline <- data_node_ranking__cooldown_deadline(
            collapse::ss(recent, r_idx, check = FALSE),
            seconds,
            node = TRUE,
            now = latest
        )
        if (deadline > 0) {
            capped_nodes[[gk]] <- TRUE
        }
    }
    hit <- cand_valid[matched_pos[capped_nodes[c_match[matched_pos]]]]
    if (length(hit)) {
        limits[hit] <- 1L
    }
    limits
}
# }}}

# Evaluate whether one (source_key, url) endpoint's recent attempt history is
# still plausibly live (within retry budget on non-absent failures, or cooling
# solely due to corroborated node-wide quarantine).
# data_node_ranking__endpoint_cooling_live {{{
data_node_ranking__endpoint_cooling_live <- function(rows, max_attempts) {
    failed_after <- data_node_ranking__post_success_failures(rows)
    if (!nrow(failed_after)) {
        return(TRUE)
    }
    if (
        any(
            !is.na(failed_after$error_kind) &
                failed_after$error_kind == "source_metadata"
        )
    ) {
        return(FALSE)
    }
    tr_fail <- failed_after[
        !is.na(failed_after$error_kind) &
            failed_after$error_kind %in% c("transport", "source_coordinate")
    ]
    if (!nrow(tr_fail)) {
        return(TRUE)
    }
    latest_err <- tr_fail$error[[which.max(tr_fail$observed_at)]]
    if (isTRUE(data_node_ranking__is_absent_error(latest_err))) {
        return(FALSE)
    }
    nrow(tr_fail) < max_attempts
}
# }}}

# Return a logical vector in candidate row order indicating whether each cooling
# OPeNDAP endpoint remains plausibly live rather than metadata-conflicted,
# explicitly absent, or retry-exhausted on its own (source_key, url) identity.
# data_node_ranking__candidate_cooling_live {{{
data_node_ranking__candidate_cooling_live <- function(
    candidates,
    attempts,
    client,
    retries,
    now = as.double(Sys.time()),
    recent = NULL
) {
    if (is.null(candidates) || !nrow(candidates)) {
        return(logical(0L))
    }
    n_cand <- nrow(candidates)
    max_attempts <- if (is.infinite(retries)) Inf else as.integer(retries) + 1L
    if (is.null(recent)) {
        if (
            is.null(attempts) ||
                !nrow(attempts) ||
                !any(
                    !is.na(attempts$success) &
                        !attempts$success &
                        !is.na(attempts$observed_at)
                )
        ) {
            return(rep.int(TRUE, n_cand))
        }
        recent <- data.table::as.data.table(data_node_ranking__recent_attempts(
            attempts,
            client,
            now
        ))
    } else if (!data.table::is.data.table(recent)) {
        recent <- data.table::as.data.table(recent)
    }
    if (!nrow(recent)) {
        return(rep.int(TRUE, n_cand))
    }
    cand_dt <- data.table::as.data.table(candidates)
    cand_ep <- unique(collapse::ss(
        cand_dt,
        j = c("source_key", "url"),
        check = FALSE
    ))
    ep_rows <- collapse::join(
        recent,
        cand_ep,
        on = c("source_key", "url"),
        how = "semi",
        verbose = 0L,
        overid = 2L
    )
    if (!nrow(ep_rows)) {
        return(rep.int(TRUE, n_cand))
    }
    ep_live <- ep_rows[,
        list(
            live = data_node_ranking__endpoint_cooling_live(.SD, max_attempts)
        ),
        by = c("source_key", "url")
    ]
    live_idx <- collapse::fmatch(
        collapse::ss(cand_dt, j = c("source_key", "url"), check = FALSE),
        collapse::ss(ep_live, j = c("source_key", "url"), check = FALSE),
        nomatch = NA_integer_,
        overid = 2L
    )
    live <- ep_live$live[live_idx]
    collapse::setv(live, NA, TRUE)
    as.logical(live)
}
# }}}

# }}}

# vim: fdm=marker :
