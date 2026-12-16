# EsgResultAccess {{{
withr::local_options(list(epwshiftr.ui.progress = FALSE))

# test_that("query_result__run_url_checks drains concurrent staggered HTTP/1.1 handles without pipewait or premature cancellation") {{{
test_that("query_result__run_url_checks drains concurrent staggered HTTP/1.1 handles without pipewait or premature cancellation", {
    skip_on_cran()
    skip_if_not_installed("webfakes")
    withr::local_envvar(c(
        no_proxy = "127.0.0.1,localhost",
        NO_PROXY = "127.0.0.1,localhost"
    ))

    app <- webfakes::new_app()
    # Delay handle 1 (1.0s) and handle 2 (1.55s) so poll = TRUE cancels
    # handle 2 early and pipewait serialization pushes handle 2 past timeout = 2s.
    app$head("/stagger/:idx", function(req, res) {
        if (is.null(res$locals$waited)) {
            res$locals$waited <- TRUE
            delay_sec <- if (identical(req$params$idx, "1")) 1.0 else 1.55
            return(res$delay(delay_sec))
        }
        res$set_status(200L)$send("")
    })
    proc <- webfakes::new_app_process(
        app,
        opts = webfakes::server_opts(num_threads = 4L)
    )
    withr::defer(proc$stop())

    urls <- vapply(
        1:2,
        function(i) proc$url(sprintf("/stagger/%d", i)),
        character(1L)
    )
    serial_called <- character()
    res <- query_result__run_url_checks(
        urls = urls,
        timeout = 2L,
        network_policy = NULL,
        concurrency = 2L,
        retry_failed = FALSE,
        serial_check = function(url) {
            serial_called <<- c(serial_called, url)
            list(reachable = FALSE, error = "unexpected serial fallback")
        },
        done_result = function(response, url, started_at) {
            list(
                reachable = identical(as.integer(response$status_code), 200L),
                error = NA_character_
            )
        }
    )

    expect_length(serial_called, 0L)
    expect_named(res, urls)
    expect_true(all(vapply(res, `[[`, logical(1L), "reachable")))
})
# }}}

# test_that("query_result__check_opendap_urls follows redirected DDS endpoints with cookies concurrently") {{{
test_that("query_result__check_opendap_urls follows redirected DDS endpoints with cookies concurrently", {
    skip_on_cran()
    skip_if_not_installed("webfakes")
    withr::local_envvar(c(
        no_proxy = "127.0.0.1,localhost",
        NO_PROXY = "127.0.0.1,localhost"
    ))

    app <- webfakes::new_app()
    app$get("/hop1.nc.dds", function(req, res) {
        res$set_status(302L)$set_header(
            "Set-Cookie",
            "dds=ok; Path=/"
        )$set_header("Location", "/cookie.nc.dds")$send("")
    })
    app$get("/cookie.nc.dds", function(req, res) {
        cookie <- req$get_header("Cookie")
        if (is.character(cookie) && grepl("dds=ok", cookie, fixed = TRUE)) {
            res$set_status(200L)$send(
                "Dataset { Float32 tas[time = 1]; } valid.nc;"
            )
        } else {
            res$set_status(403L)$send("")
        }
    })
    app$get("/valid.nc.dds", function(req, res) {
        res$set_status(200L)$send(
            "Dataset { Float32 tas[time = 1]; } valid.nc;"
        )
    })
    proc <- webfakes::new_app_process(
        app,
        opts = webfakes::server_opts(num_threads = 4L)
    )
    withr::defer(proc$stop())

    urls <- c(proc$url("/hop1.nc"), proc$url("/valid.nc"))
    res <- query_result__check_opendap_urls(
        urls = urls,
        timeout = 2L,
        network_policy = NULL,
        concurrency = 2L
    )
    expect_named(res, urls)
    expect_true(all(vapply(res, `[[`, logical(1L), "reachable")))
})
# }}}

# test_that("query_result__alloc_slots and query_result__wave_host balance host slots and normalize proxies") {{{
test_that("query_result__alloc_slots and query_result__wave_host balance host slots and normalize proxies", {
    withr::local_envvar(c(
        http_proxy = "",
        HTTP_PROXY = "",
        https_proxy = "",
        HTTPS_PROXY = "",
        all_proxy = "",
        ALL_PROXY = "",
        no_proxy = "",
        NO_PROXY = ""
    ))

    expect_identical(
        query_result__alloc_slots(c(100L, 6L, 4L), c(6L, 6L, 6L), 10L),
        c(6L, 2L, 2L)
    )
    expect_identical(
        query_result__alloc_slots(c(60L, 40L), c(6L, 6L), 8L),
        c(5L, 3L)
    )

    expect_identical(
        query_result__wave_host(c("http://localhost/a", "http://localhost./a")),
        c("localhost", "localhost")
    )

    withr::with_envvar(
        c(
            http_proxy = "http://127.0.0.1:8080/",
            https_proxy = "127.0.0.1:8080"
        ),
        expect_identical(
            query_result__wave_host(c(
                "http://node-a.example.org/f1.nc",
                "https://node-b.example.org/f2.nc"
            )),
            rep("_proxy:127.0.0.1", 2L)
        )
    )

    withr::with_envvar(
        c(
            http_proxy = "http://proxy.example:8080",
            no_proxy = "127.0.0.0/8,.example.org,::1",
            NO_PROXY = "127.0.0.0/8,.example.org,::1"
        ),
        expect_identical(
            query_result__wave_host(c(
                "http://a.example.org/1",
                "http://[::1]:8080/2",
                "http://127.0.0.2/3"
            )),
            c("a.example.org", "[::1]", "_proxy:proxy.example")
        )
    )

    withr::with_envvar(
        c(http_proxy = "http://proxy.example:8080", no_proxy = "*"),
        expect_identical(
            query_result__wave_host("http://127.0.0.2/a"),
            "127.0.0.2"
        )
    )
    withr::with_envvar(
        c(http_proxy = "http://proxy.example:8080", no_proxy = "* "),
        expect_identical(
            query_result__wave_host("http://127.0.0.2/a"),
            "_proxy:proxy.example"
        )
    )
})
# }}}

# }}}
# vim: fdm=marker :
