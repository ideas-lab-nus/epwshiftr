# DATA_NODE_STRATEGIES and formals parity {{{
test_that("DATA_NODE_STRATEGIES and data_node_ranking__strategy() are shared across public and internal interfaces", {
    expect_identical(DATA_NODE_STRATEGIES, c("fastest", "first", "stable"))
    expect_identical(data_node_ranking__strategy(NULL), "fastest")
    expect_identical(data_node_ranking__strategy("stable"), "stable")
    expect_error(data_node_ranking__strategy("invalid"))

    expect_identical(EsgResultFile$get_inherit(), EsgResultService)
    expect_identical(EsgResultAggregation$get_inherit(), EsgResultService)

    for (fn in list(
        EsgStore$public_methods$update_queries,
        EsgStore$public_methods$download_preflight,
        EsgStore$public_methods$download_query,
        EsgStore$public_methods$download_files,
        EsgResultService$public_methods$download_plan,
        EsgResultService$public_methods$download,
        EsgResultFile$public_methods$select_replica,
        query_result__download_plan,
        query_result__download,
        store_catalog__update_queries,
        store_download__preflight,
        store_download__query,
        store_download__files
    )) {
        expect_identical(
            eval(formals(fn)$strategy, envir = asNamespace("epwshiftr")),
            DATA_NODE_STRATEGIES
        )
    }
})
# }}}

# HTTP stats normalization, TTL, cooldown reset, and cached check metrics {{{
test_that("data_node_ranking__http_stats() and cached_check_metrics() filter TTL and compute node state", {
    now <- as.POSIXct("2026-12-03 12:00:00", tz = "UTC")
    raw_stats <- data.table::data.table(
        data_node = c(
            "fresh.example.org",
            "stale.example.org",
            "cool.example.org"
        ),
        service = c("HTTPServer", "HTTPServer", "HTTPServer"),
        success_count = c(9L, 5L, 1L),
        failure_count = c(1L, 0L, 4L),
        avg_latency = c(0.2, 0.1, 2.0),
        avg_throughput = c(50000, 90000, 100),
        check_success_count = c(2L, 1L, 0L),
        check_failure_count = c(0L, 0L, 3L),
        last_check_at = c(now - 60, now - 60, as.POSIXct(NA)),
        cooldown_until = c(as.POSIXct(NA), as.POSIXct(NA), now + 600),
        updated_at = c(now - 60, now - 30 * 24 * 3600, now - 60)
    )

    norm <- data_node_ranking__http_stats(
        raw_stats,
        service = "HTTPServer",
        node_policy = list(history_ttl_seconds = 14L * 24L * 3600L),
        now = now
    )
    expect_identical(norm$data_node, c("fresh.example.org", "cool.example.org"))
    expect_equal(norm$node_success_rate, c(0.9, 0.2))
    expect_equal(norm$node_avg_throughput, c(50000, 100))
    expect_identical(norm$node_is_cooling_down, c(FALSE, TRUE))

    cached <- data_node_ranking__cached_check_metrics(
        c("fresh.example.org", "stale.example.org", "unknown.example.org"),
        node_stats = raw_stats,
        service = "HTTPServer",
        check_cache_seconds = 3600L,
        now = now
    )
    expect_identical(cached$check_cached, c(TRUE, FALSE, FALSE))
    expect_equal(cached$check_latency[[1L]], 0.2)
    expect_equal(cached$check_throughput[[1L]], 50000)
})
# }}}

# HTTP download candidate ranking and tie-breaking {{{
test_that("data_node_ranking__rank_download_candidates() handles fastest, stable, first, cooldown reset, and edge cases", {
    now <- as.POSIXct("2026-12-03 12:00:00", tz = "UTC")

    empty_plan <- data.table::data.table(
        logical_file_id = character(),
        url = character(),
        service = character(),
        data_node = character(),
        priority = integer()
    )
    expect_equal(
        nrow(data_node_ranking__rank_download_candidates(empty_plan)),
        0L
    )

    plan <- data.table::data.table(
        logical_file_id = rep("f1", 3L),
        url = paste0("https://", c("n1", "n2", "n3"), ".example.org/f.nc"),
        service = "HTTPServer",
        data_node = paste0(c("n1", "n2", "n3"), ".example.org"),
        priority = 1:3,
        check_latency = c(0.5, 0.5, NA_real_),
        check_throughput = c(1000, 5000, NA_real_),
        check_cached = c(FALSE, FALSE, FALSE)
    )
    stats <- data.table::data.table(
        data_node = paste0(c("n1", "n2", "n3"), ".example.org"),
        service = "HTTPServer",
        success_count = c(9L, 8L, 10L),
        failure_count = c(1L, 2L, 0L),
        avg_latency = c(0.4, 0.3, 0.1),
        avg_throughput = c(2000, 6000, 10000),
        cooldown_until = c(as.POSIXct(NA), as.POSIXct(NA), now + 600),
        updated_at = now
    )

    # Under fastest: n3 is cooling -> pushed down; n1 & n2 tie on check_latency=0.5,
    # so higher check_throughput (n2 = 5000 > n1 = 1000) breaks the tie.
    fastest <- data_node_ranking__rank_download_candidates(
        plan,
        node_stats = stats,
        strategy = "fastest",
        now = now
    )
    expect_identical(
        fastest$data_node,
        c("n2.example.org", "n1.example.org", "n3.example.org")
    )
    expect_identical(fastest$priority, 1:3)
    expect_identical(fastest$node_cooldown_rank, c(0L, 0L, 1L))

    # When check metrics are all NA, read-measured node_success_rate, node_avg_latency,
    # and node_avg_throughput break ties without checks.
    plan_no_check <- data.table::copy(plan)
    data.table::set(plan_no_check, j = "check_latency", value = NA_real_)
    data.table::set(plan_no_check, j = "check_throughput", value = NA_real_)
    stats_tie <- data.table::copy(stats)
    data.table::set(stats_tie, j = "success_count", value = c(10L, 10L, 1L))
    data.table::set(stats_tie, j = "failure_count", value = c(0L, 0L, 9L))
    data.table::set(stats_tie, j = "avg_latency", value = c(0.4, 0.4, 1.0))
    data.table::set(stats_tie, j = "avg_throughput", value = c(1000, 9000, 100))
    fastest_tp <- data_node_ranking__rank_download_candidates(
        plan_no_check,
        node_stats = stats_tie,
        strategy = "fastest",
        now = now
    )
    expect_identical(
        fastest_tp$data_node,
        c("n2.example.org", "n1.example.org", "n3.example.org")
    )

    # Under stable: ignores check_latency and ranks by reliability (n1 0.9 > n2 0.8),
    # keeping cooling n3 last.
    stable <- data_node_ranking__rank_download_candidates(
        plan,
        node_stats = stats,
        strategy = "stable",
        now = now
    )
    expect_identical(
        stable$data_node,
        c("n1.example.org", "n2.example.org", "n3.example.org")
    )

    # Under first: preserves original priority order.
    first <- data_node_ranking__rank_download_candidates(
        plan,
        node_stats = stats,
        strategy = "first",
        now = now
    )
    expect_identical(
        first$data_node,
        c("n1.example.org", "n2.example.org", "n3.example.org")
    )

    # All candidates cooling down -> cooldown_rank resets to 0L.
    all_cool <- data.table::copy(stats)
    data.table::set(all_cool, j = "cooldown_until", value = now + 600)
    reset <- data_node_ranking__rank_download_candidates(
        plan,
        node_stats = all_cool,
        strategy = "fastest",
        now = now
    )
    expect_true(all(reset$node_cooldown_rank == 0L))
})
# }}}

# End-to-end read-measured HTTP feedback loop without upfront checks {{{
test_that("Downloader transfer telemetry feeds download_plan(check = FALSE, strategy = 'fastest')", {
    skip_on_cran()
    skip_if_not_installed("webfakes")
    app <- webfakes::new_app()
    app$get("/slow.bin", function(req, res) {
        Sys.sleep(0.75)
        res$set_status(200L)$send(paste(rep("a", 2048L), collapse = ""))
    })
    app$get("/fast.bin", function(req, res) {
        res$set_status(200L)$send(paste(rep("b", 4096L), collapse = ""))
    })
    srv <- webfakes::new_app_process(app)
    on.exit(srv$stop(), add = TRUE)

    root <- tempfile("rank-e2e-")
    on.exit(unlink(root, recursive = TRUE), add = TRUE)
    dl <- Downloader$new(
        dest = file.path(root, "dest"),
        temp = file.path(root, "tmp"),
        manifest = file.path(root, "manifest.duckdb"),
        n_workers = 0L
    )

    train_plan <- data.table::data.table(
        logical_file_id = c("train-slow", "train-fast"),
        filename = c("slow.bin", "fast.bin"),
        url = c(srv$url("/slow.bin"), srv$url("/fast.bin")),
        service = "HTTPServer",
        data_node = c("slow.node.org", "fast.node.org"),
        priority = c(1L, 1L)
    )
    sid <- dl$enqueue(train_plan, session_label = "train")
    res <- dl$run(session_id = sid, progress = FALSE)
    expect_identical(res$status, c("done", "done"))

    node_stats <- dl$data_nodes(service = "HTTPServer")
    expect_true(all(c("avg_latency", "avg_throughput") %in% names(node_stats)))
    expect_lt(
        node_stats$avg_latency[node_stats$data_node == "fast.node.org"],
        node_stats$avg_latency[node_stats$data_node == "slow.node.org"]
    )
    expect_gt(
        node_stats$avg_throughput[node_stats$data_node == "fast.node.org"],
        node_stats$avg_throughput[node_stats$data_node == "slow.node.org"]
    )

    calls <- 0L
    testthat::local_mocked_bindings(
        query_result__latency_url = function(...) {
            calls <<- calls + 1L
            list(latency = 0.1, throughput = NA_real_)
        },
        .package = "epwshiftr"
    )
    cand_docs <- data.frame(
        id = c("f-slow", "f-fast"),
        dataset_id = c("ds|slow.node.org", "ds|fast.node.org"),
        title = c("target.nc", "target.nc"),
        filename = c("target.nc", "target.nc"),
        master_id = c("m-target", "m-target"),
        version = c(20260101L, 20260101L),
        checksum = c("abc", "abc"),
        checksum_type = c("SHA256", "SHA256"),
        size = c(100, 100),
        data_node = c("slow.node.org", "fast.node.org"),
        stringsAsFactors = FALSE
    )
    cand_docs$url <- I(list(
        "https://slow.node.org/target.nc|application/netcdf|HTTPServer",
        "https://fast.node.org/target.nc|application/netcdf|HTTPServer"
    ))
    files <- query_result_test_object("File", cand_docs)
    ranked <- files$download_plan(
        replica = "current",
        check = FALSE,
        strategy = "fastest",
        node_stats = node_stats,
        node_policy = dl$node_policy
    )
    expect_equal(calls, 0L)
    expect_identical(ranked$data_node, c("fast.node.org", "slow.node.org"))
})
# }}}

# Catalog candidate ranking and ambiguity invariant {{{
test_that("data_node_ranking__rank_catalog_candidates() uses node telemetry below metadata safety and keeps ambiguity detection", {
    now <- as.POSIXct("2026-12-03 12:00:00", tz = "UTC")
    plan <- data.table::data.table(
        target_rel_path = c("a.nc", "a.nc", "b.nc", "b.nc"),
        checksum = c("c1", "c1", "c2", "c2"),
        data_node = c("slow.org", "fast.org", "fast.org", "slow.org"),
        url = c(
            "https://slow.org/a.nc",
            "https://fast.org/a.nc",
            "https://fast.org/b.nc",
            "https://slow.org/b.nc"
        ),
        latest = c(TRUE, TRUE, FALSE, TRUE),
        replica = c(FALSE, TRUE, FALSE, FALSE),
        retracted = c(FALSE, FALSE, FALSE, FALSE),
        deprecated = c(FALSE, FALSE, TRUE, FALSE),
        version = c("20260101", "20260101", "20250101", "20260101")
    )
    stats <- data.table::data.table(
        data_node = c("slow.org", "fast.org"),
        service = "HTTPServer",
        success_count = c(1L, 10L),
        failure_count = c(9L, 0L),
        avg_latency = c(4.0, 0.2),
        avg_throughput = c(100, 50000),
        cooldown_until = c(now + 600, as.POSIXct(NA)),
        updated_at = now
    )

    ranked <- data_node_ranking__rank_catalog_candidates(
        plan,
        node_stats = stats,
        strategy = "fastest",
        now = now
    )
    a_rows <- ranked[ranked$target_rel_path == "a.nc"]
    b_rows <- ranked[ranked$target_rel_path == "b.nc"]
    expect_identical(a_rows$data_node, c("fast.org", "slow.org"))
    expect_identical(b_rows$data_node, c("slow.org", "fast.org"))

    ambig <- data.table::data.table(
        target_rel_path = c("x.nc", "x.nc"),
        checksum = c("aaa", "bbb"),
        data_node = c("slow.org", "fast.org"),
        url = c("https://slow.org/x.nc", "https://fast.org/x.nc"),
        latest = c(TRUE, TRUE),
        replica = c(FALSE, FALSE),
        retracted = c(FALSE, FALSE),
        deprecated = c(FALSE, FALSE),
        version = c("20260101", "20260101")
    )
    ranked_ambig <- data_node_ranking__rank_catalog_candidates(
        ambig,
        node_stats = stats,
        strategy = "fastest",
        now = now
    )
    expect_equal(
        nrow(store_download__ambiguous_catalog_candidates(ranked_ambig)),
        1L
    )
})
# }}}

# OPeNDAP ranking, cooldown, and recovery limits via data_node_ranking__* {{{
test_that("data_node_ranking OPeNDAP helpers enforce ADR-0001 client scope, 0.5 prior, and corroborated cooldown", {
    cands <- data.table::data.table(
        source_key = rep("src-1", 3L),
        url = paste0("https://", c("a", "b", "c"), ".example.org/dods/x.nc"),
        data_node = paste0(c("a", "b", "c"), ".example.org"),
        priority = 1:3
    )
    now <- 10000
    attempts <- data.table::data.table(
        client = c("local", "local", "local", "other"),
        source_key = c("src-1", "src-2", "src-3", "src-1"),
        url = c(
            "https://a.example.org/dods/x.nc",
            "https://b.example.org/dods/y.nc",
            "https://b.example.org/dods/z.nc",
            "https://c.example.org/dods/x.nc"
        ),
        data_node = c(
            "a.example.org",
            "b.example.org",
            "b.example.org",
            "c.example.org"
        ),
        success = c(FALSE, TRUE, TRUE, TRUE),
        native_values = c(0L, 100L, 100L, 1000L),
        elapsed_seconds = c(2, 5, 5, 0.1),
        open_seconds = c(0.5, 1, 1, 0.1),
        error_kind = c(
            "transport",
            NA_character_,
            NA_character_,
            NA_character_
        ),
        error = c(
            "HTTP/1.1 404 Not Found",
            NA_character_,
            NA_character_,
            NA_character_
        ),
        observed_at = c(now - 20, now - 15, now - 10, now - 5)
    )

    # c.example.org is unobserved by "local" (rate = 0.5 > a.example.org 0.0),
    # while b.example.org has rate = 1.0 -> b, c, a.
    ranked <- data_node_ranking__rank_opendap_candidates(
        cands,
        attempts,
        client = "local",
        now = now
    )
    expect_identical(
        ranked$data_node,
        paste0(c("b", "c", "a"), ".example.org")
    )

    # 404 applies 8x endpoint backoff without poisoning node cooldown.
    cool <- data_node_ranking__cooling_until(
        cands,
        attempts,
        client = "local",
        seconds = 60,
        now = now
    )
    expect_equal(cool, c((now - 20) + 60 * 8, 0, 0))

    # Three distinct source_keys with transport timeouts trigger node cooldown + 1L limit.
    outage <- data.table::data.table(
        client = rep("local", 3L),
        source_key = c("src-1", "src-2", "src-3"),
        url = paste0("https://b.example.org/dods/", 1:3, ".nc"),
        data_node = rep("b.example.org", 3L),
        success = rep(FALSE, 3L),
        native_values = rep(0L, 3L),
        elapsed_seconds = rep(1, 3L),
        open_seconds = rep(1, 3L),
        error_kind = rep("transport", 3L),
        error = rep("Connection timed out", 3L),
        observed_at = c(now - 30, now - 20, now - 10)
    )
    expect_equal(
        data_node_ranking__recovery_limits(
            cands,
            outage,
            client = "local",
            seconds = 60,
            workers = 4L,
            now = now
        ),
        c(4L, 1L, 4L)
    )
})

test_that("data_node_ranking OPeNDAP helpers handle plain data.frame inputs and NA keys safely", {
    now <- 10000
    att_df <- data.frame(
        client = c("local", NA_character_, "local", "local"),
        source_key = c("src-1", "src-2", "src-2", "src-3"),
        url = paste0("https://a.example.org/dods/", 1:4, ".nc"),
        data_node = c(
            "a.example.org",
            NA_character_,
            "a.example.org",
            "a.example.org"
        ),
        success = c(FALSE, TRUE, FALSE, FALSE),
        native_values = c(0L, NA_integer_, 0L, 0L),
        elapsed_seconds = c(1, 1, 1, 1),
        open_seconds = c(0.5, 0.5, 0.5, 0.5),
        error_kind = c("transport", NA_character_, "transport", "transport"),
        error = c(
            "Connection timed out",
            NA_character_,
            "Connection timed out",
            "Connection timed out"
        ),
        observed_at = c(now - 30, NA_real_, now - 20, now - 10),
        stringsAsFactors = FALSE
    )

    recent <- data_node_ranking__recent_attempts(
        att_df,
        client = "local",
        now = now
    )
    expect_identical(nrow(recent), 3L)
    expect_false(anyNA(recent$client))
    expect_false(anyNA(recent$observed_at))

    df2 <- data.frame(
        source_key = c("src-1", "src-2"),
        success = c(FALSE, TRUE),
        native_values = c(0L, 10L),
        elapsed_seconds = c(1, 1),
        error_kind = c("transport", NA_character_),
        error = c("Connection timed out", NA_character_),
        observed_at = c(now - 10, now - 20),
        stringsAsFactors = FALSE
    )
    expect_equal(
        data_node_ranking__cooldown_deadline(
            df2,
            seconds = 60,
            node = FALSE,
            now = now
        ),
        (now - 10) + 60
    )
    expect_equal(
        data_node_ranking__cooldown_deadline(
            df2[0L, , drop = FALSE],
            seconds = 60
        ),
        0
    )

    cands_df <- data.frame(
        source_key = c("src-1", "src-1"),
        url = c(
            "https://a.example.org/dods/1.nc",
            "https://b.example.org/dods/1.nc"
        ),
        data_node = c("a.example.org", "b.example.org"),
        priority = c(1L, 2L),
        stringsAsFactors = FALSE
    )
    expect_identical(
        data_node_ranking__rank_opendap_candidates(
            cands_df,
            att_df,
            client = "local",
            now = now
        )$data_node,
        c("b.example.org", "a.example.org")
    )
    expect_equal(
        data_node_ranking__cooling_until(
            cands_df,
            att_df,
            client = "local",
            seconds = 60,
            now = now
        ),
        c((now - 10) + 60, 0)
    )
    expect_identical(
        data_node_ranking__recovery_limits(
            cands_df,
            att_df,
            client = "local",
            seconds = 60,
            workers = 4L,
            now = now
        ),
        c(1L, 4L)
    )
})

test_that("store_download__ambiguous_catalog_candidates() scopes checksum conflicts to top-ranked metadata tier", {
    now <- as.POSIXct("2026-12-03 12:00:00", tz = "UTC")
    stats <- data.table::data.table(
        data_node = c("fast.org", "slow.org", "old.org"),
        service = "HTTPServer",
        success_count = c(10L, 5L, 1L),
        failure_count = c(0L, 1L, 0L),
        avg_latency = c(0.1, 1.0, 0.5),
        avg_throughput = c(50000, 10000, 20000),
        updated_at = now
    )

    # Two agreeing latest=TRUE candidates + one older latest=FALSE candidate with a different checksum: NOT ambiguous.
    agree_top <- data.table::data.table(
        target_rel_path = rep("x.nc", 3L),
        checksum = c("cs_new", "cs_new", "cs_old"),
        data_node = c("slow.org", "fast.org", "old.org"),
        url = c(
            "https://slow.org/x.nc",
            "https://fast.org/x.nc",
            "https://old.org/x.nc"
        ),
        latest = c(TRUE, TRUE, FALSE),
        replica = c(FALSE, FALSE, FALSE),
        retracted = c(FALSE, FALSE, FALSE),
        deprecated = c(FALSE, FALSE, FALSE),
        version = c("20240101", "20240101", "20200101")
    )
    selected <- store_download__select_catalog_candidates(
        agree_top,
        node_stats = stats,
        strategy = "fastest"
    )
    expect_identical(nrow(selected), 1L)
    expect_identical(selected$data_node, "fast.org")
    expect_identical(selected$checksum, "cs_new")

    # Three top-tier candidates where 2 agree and 1 conflicts: MUST still abort across all strategies.
    conflict_three_top <- data.table::data.table(
        target_rel_path = rep("x.nc", 3L),
        checksum = c("cs_a", "cs_a", "cs_b"),
        data_node = c("fast.org", "slow.org", "old.org"),
        url = c(
            "https://fast.org/x.nc",
            "https://slow.org/x.nc",
            "https://old.org/x.nc"
        ),
        latest = c(TRUE, TRUE, TRUE),
        replica = c(FALSE, FALSE, FALSE),
        retracted = c(FALSE, FALSE, FALSE),
        deprecated = c(FALSE, FALSE, FALSE),
        version = c("20240101", "20240101", "20240101")
    )
    for (st in DATA_NODE_STRATEGIES) {
        expect_error(
            store_download__select_catalog_candidates(
                conflict_three_top,
                node_stats = stats,
                strategy = st
            ),
            "different checksums"
        )
    }
})
# }}}

# Edge cases: empty inputs, all-NA keys, and NA data_node guards {{{
test_that("data_node_ranking helpers guard 0-row, all-NA, and NA keys", {
    empty_plan <- data.table::data.table(
        logical_file_id = character(),
        data_node = character(),
        url = character()
    )
    expect_identical(
        nrow(data_node_ranking__apply_http_stats(empty_plan)),
        0L
    )

    # NA data_node or service MUST NOT match NA in node_stats
    plan_na <- data.table::data.table(
        logical_file_id = c("f1", "f2", "f3"),
        data_node = c(NA_character_, "fast.org", "fast.org"),
        url = c("https://a/1", "https://fast.org/2", "https://fast.org/2b")
    )
    stats_na <- data.table::data.table(
        data_node = c(NA_character_, "fast.org"),
        service = c("HTTPServer", "HTTPServer"),
        success_count = c(99L, 5L),
        failure_count = c(0L, 1L),
        avg_latency = c(0.01, 0.12),
        avg_throughput = c(1e7, 2e6)
    )
    applied <- data_node_ranking__apply_http_stats(
        plan_na,
        node_stats = stats_na
    )
    expect_identical(applied$node_success_count, c(NA_integer_, 5L, 5L))

    cands_na <- data.table::data.table(
        source_key = c("sk1", "sk2"),
        data_node = c(NA_character_, "node.org"),
        url = c("https://a/1.nc", "https://node.org/2.nc")
    )
    attempts_na <- data.table::data.table(
        source_key = c("sk-a", "sk-a", "sk-b", "sk-c"),
        data_node = c(NA_character_, "node.org", "node.org", "node.org"),
        client = c("c1", "c1", "c1", "c1"),
        observed_at = c(100, 100, 100, 100),
        elapsed_seconds = c(1, 1, 1, 1),
        native_values = c(10, 0, 0, 0),
        success = c(TRUE, FALSE, FALSE, FALSE),
        error_kind = c("data", "transport", "transport", "transport"),
        error = c(NA_character_, "timed out", "timed out", "timed out")
    )
    expect_identical(
        data_node_ranking__recovery_limits(
            cands_na[0L],
            attempts_na[0L],
            client = "c1",
            seconds = 60,
            workers = 4L
        ),
        integer()
    )
    expect_identical(
        data_node_ranking__recovery_limits(
            cands_na,
            attempts_na,
            client = "c1",
            seconds = 60,
            workers = 4L,
            now = 110
        ),
        c(4L, 1L)
    )
})
# }}}

# Host-owned node policy defaults and validation {{{
test_that("data_node_ranking__policy() validates defaults and overrides independently of standalone downloader", {
    default_policy <- data_node_ranking__policy()
    expect_identical(default_policy$cooldown_after_failures, 3L)
    expect_identical(default_policy$cooldown_seconds, 3600L)
    expect_identical(default_policy$history_ttl_seconds, 14L * 24L * 3600L)
    expect_identical(default_policy$min_attempts, 2L)

    custom <- data_node_ranking__policy(list(
        cooldown_after_failures = 5,
        cooldown_seconds = 600,
        custom_flag = TRUE
    ))
    expect_identical(custom$cooldown_after_failures, 5L)
    expect_identical(custom$cooldown_seconds, 600L)
    expect_true(isTRUE(custom$custom_flag))

    expect_error(data_node_ranking__policy(list(cooldown_after_failures = 0)))
    expect_error(data_node_ranking__policy(list(min_attempts = -1)))
})
# }}}

# vim: fdm=marker :
