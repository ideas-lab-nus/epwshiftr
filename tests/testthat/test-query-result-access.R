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

# test_that("query_result__run_url_checks caps redirected host concurrency and recovers contended redirects") {{{
test_that("query_result__run_url_checks caps redirected host concurrency and recovers contended redirects", {
    skip_on_cran()
    skip_if_not_installed("webfakes")
    withr::local_envvar(c(
        no_proxy = "127.0.0.1,localhost",
        NO_PROXY = "127.0.0.1,localhost"
    ))

    target <- webfakes::new_app()
    target$locals$active <- 0L
    target$locals$peak <- 0L
    target$locals$hang_hits <- 0L
    target$head("/slow/:idx", function(req, res, locals) {
        if (is.null(res$locals$waited)) {
            res$locals$waited <- TRUE
            locals$active <- locals$active + 1L
            if (locals$active > locals$peak) {
                locals$peak <- locals$active
            }
            return(res$delay(1.25))
        }
        locals$active <- max(0L, locals$active - 1L)
        res$set_status(200L)$send("")
    })
    target$head("/hang/:idx", function(req, res, locals) {
        if (is.null(res$locals$waited)) {
            res$locals$waited <- TRUE
            locals$hang_hits <- locals$hang_hits + 1L
            return(res$delay(2.4))
        }
        res$set_status(200L)$send("")
    })
    target$head("/fast/:idx", function(req, res) {
        if (is.null(res$locals$waited)) {
            res$locals$waited <- TRUE
            return(res$delay(0.1))
        }
        res$set_status(200L)$send("")
    })
    target$head("/budget-slow/:idx", function(req, res) {
        if (is.null(res$locals$waited)) {
            res$locals$waited <- TRUE
            return(res$delay(0.6))
        }
        res$set_status(200L)$send("")
    })
    target$head("/delay-to/:idx", function(req, res) {
        if (is.null(res$locals$waited)) {
            res$locals$waited <- TRUE
            return(res$delay(1.25))
        }
        res$set_status(302L)$set_header("Location", req$query$loc)$send("")
    })
    target$get("/stats", function(req, res, locals) {
        res$set_status(200L)$send(sprintf(
            "%d %d",
            locals$peak,
            locals$hang_hits
        ))
    })
    p1 <- webfakes::new_app_process(
        target,
        opts = webfakes::server_opts(num_threads = 20L)
    )
    withr::defer(p1$stop())

    redir <- webfakes::new_app()
    redir$locals$slow_base <- p1$url("/slow/")
    redir$locals$fast_base <- p1$url("/fast/")
    redir$locals$hang_base <- p1$url("/hang/")
    redir$locals$budget_base <- p1$url("/budget-slow/")
    redir$get("/ping", function(req, res) res$set_status(200L)$send("ok"))
    redir$head("/hop2/:idx", function(req, res) {
        res$set_header("Set-Cookie", "tok=ok; Path=/")$set_status(
            302L
        )$set_header(
            "Location",
            "/cookie-ok"
        )$send("")
    })
    redir$head("/cookie-ok", function(req, res) {
        cookie <- req$get_header("Cookie")
        if (is.character(cookie) && grepl("tok=ok", cookie, fixed = TRUE)) {
            res$set_status(200L)$send("")
        } else {
            res$set_status(404L)$send("")
        }
    })
    redir$head("/redir-300", function(req, res) {
        res$set_status(300L)$set_header(
            "Location",
            "/choice?name=first last"
        )$send("")
    })
    redir$head("/choice", function(req, res) {
        if (identical(req$query$name, "first last")) {
            res$set_status(200L)$send("")
        } else {
            res$set_status(400L)$send("")
        }
    })
    redir$head("/ttl-redir", function(req, res, locals) {
        locals$ttl_issued <- proc.time()[["elapsed"]]
        res$set_header("Set-Cookie", "ttl=1; Path=/")$set_status(
            302L
        )$set_header("Location", "/ttl-target")$send("")
    })
    redir$head("/ttl-target", function(req, res, locals) {
        cookie <- req$get_header("Cookie")
        age <- proc.time()[["elapsed"]] - locals$ttl_issued
        if (
            is.character(cookie) &&
                grepl("ttl=1", cookie, fixed = TRUE) &&
                age < 1.0
        ) {
            res$set_status(200L)$send("")
        } else {
            res$set_status(403L)$send("")
        }
    })
    redir$get("/hop1.nc.dds", function(req, res) {
        res$set_status(302L)$set_header(
            "Location",
            "/delayed-body.nc.dds"
        )$send("")
    })
    redir$get("/delayed-body.nc.dds", function(req, res) {
        if (is.null(res$locals$waited)) {
            res$locals$waited <- TRUE
            res$set_status(302L)$set_header(
                "Location",
                "/cookie.nc.dds"
            )$set_header("Set-Cookie", "dds=ok; Path=/")$set_header(
                "Connection",
                "close"
            )$send_chunk("wait")
            return(res$delay(3.0))
        }
        res$send("")
    })
    redir$get("/cookie.nc.dds", function(req, res) {
        cookie <- req$get_header("Cookie")
        if (is.character(cookie) && grepl("dds=ok", cookie, fixed = TRUE)) {
            res$set_status(200L)$send(
                "Dataset { Float32 tas[time = 1]; } valid.nc;"
            )
        } else {
            res$set_status(403L)$send("")
        }
    })
    redir$get("/valid.nc.dds", function(req, res) {
        res$set_status(200L)$send(
            "Dataset { Float32 tas[time = 1]; } valid.nc;"
        )
    })
    redir$head("/slow-sibling", function(req, res) {
        if (is.null(res$locals$waited)) {
            res$locals$waited <- TRUE
            return(res$delay(2.0))
        }
        res$set_status(200L)$send("")
    })
    redir$head("/redir-budget/:idx", function(req, res, locals) {
        if (is.null(res$locals$waited)) {
            res$locals$waited <- TRUE
            return(res$delay(0.6))
        }
        res$set_status(302L)$set_header(
            "Location",
            paste0(locals$budget_base, req$params$idx)
        )$send("")
    })
    redir$head("/redir-slow/:idx", function(req, res, locals) {
        if (is.null(res$locals$waited)) {
            res$locals$waited <- TRUE
            return(res$delay(0.05))
        }
        res$set_status(302L)$set_header(
            "Location",
            paste0(locals$slow_base, req$params$idx)
        )$send("")
    })
    redir$head("/redir-slow-fast/:idx", function(req, res, locals) {
        res$set_status(302L)$set_header(
            "Location",
            paste0(locals$slow_base, req$params$idx)
        )$send("")
    })
    redir$head("/redir-fast/:idx", function(req, res, locals) {
        if (is.null(res$locals$waited)) {
            res$locals$waited <- TRUE
            return(res$delay(0.05))
        }
        res$set_status(302L)$set_header(
            "Location",
            paste0(locals$fast_base, req$params$idx)
        )$send("")
    })
    redir$head("/redir-hang/:idx", function(req, res, locals) {
        if (is.null(res$locals$waited)) {
            res$locals$waited <- TRUE
            return(res$delay(0.35))
        }
        res$set_status(302L)$set_header(
            "Location",
            paste0(locals$hang_base, req$params$idx)
        )$send("")
    })
    p2 <- webfakes::new_app_process(
        redir,
        opts = webfakes::server_opts(num_threads = 10L)
    )
    withr::defer(p2$stop())

    ping_url <- sub("127.0.0.1", "localhost", p2$url("/ping"))
    ping_ok <- tryCatch(
        identical(
            curl::curl_fetch_memory(
                ping_url,
                handle = curl::new_handle(timeout = 2L)
            )$status_code,
            200L
        ),
        error = function(e) FALSE
    )
    skip_if_not(ping_ok, "localhost loopback alias unavailable")

    done_ok <- function(response, url, started_at) {
        list(
            reachable = identical(as.integer(response$status_code), 200L),
            latency_ms = (proc.time()[["elapsed"]] - started_at) * 1000,
            error = NA_character_
        )
    }

    # Sub-case A: 6 same-host port redirects + 2 faster cross-host redirects
    # keep peak concurrent connections <= 6L and recover queued same-host
    # redirects even when origin and destination share the same hostname.
    serial_called <- character()
    urls_a <- c(
        vapply(
            1:6,
            function(i) p2$url(sprintf("/redir-slow/%d", i)),
            character(1L)
        ),
        vapply(
            7:8,
            function(i) {
                sub(
                    "127.0.0.1",
                    "localhost",
                    p2$url(sprintf("/redir-slow-fast/%d", i))
                )
            },
            character(1L)
        )
    )
    res_a <- query_result__run_url_checks(
        urls = urls_a,
        timeout = 2L,
        network_policy = NULL,
        concurrency = 8L,
        retry_failed = FALSE,
        serial_check = function(url) {
            serial_called <<- c(serial_called, url)
            list(reachable = FALSE, error = "unexpected serial fallback")
        },
        done_result = done_ok
    )
    expect_length(serial_called, 0L)
    expect_true(all(vapply(res_a, `[[`, logical(1L), "reachable")))
    stats_a <- as.integer(strsplit(
        readLines(p1$url("/stats"), warn = FALSE),
        " "
    )[[1L]])
    expect_lte(stats_a[[1L]], 6L)

    # Sub-case B: all 8 time out (6 hanging direct + 2 redirects to /fast/);
    # only the 2 contended redirects are retried, never the 6 direct timeouts.
    urls_b <- c(
        vapply(1:6, function(i) p1$url(sprintf("/hang/%d", i)), character(1L)),
        vapply(
            7:8,
            function(i) {
                sub(
                    "127.0.0.1",
                    "localhost",
                    p2$url(sprintf("/redir-fast/%d", i))
                )
            },
            character(1L)
        )
    )
    res_b <- query_result__run_url_checks(
        urls = urls_b,
        timeout = 2L,
        network_policy = NULL,
        concurrency = 8L,
        retry_failed = FALSE,
        serial_check = function(url) {
            serial_called <<- c(serial_called, url)
            list(reachable = FALSE, error = "unexpected serial fallback")
        },
        done_result = done_ok
    )
    expect_length(serial_called, 0L)
    expect_false(any(vapply(res_b[1:6], `[[`, logical(1L), "reachable")))
    expect_true(all(vapply(res_b[7:8], `[[`, logical(1L), "reachable")))
    expect_lt(res_b[[7L]]$latency_ms, 1000)
    expect_lt(res_b[[8L]]$latency_ms, 1000)
    stats_b <- as.integer(strsplit(
        readLines(p1$url("/stats"), warn = FALSE),
        " "
    )[[1L]])
    expect_identical(stats_b[[2L]], 6L)

    # Sub-case D: true 2-hop chain with session cookie + 300/space encoding +
    # redirect priority before unrelated slow waves + combined hop budget +
    # 8 redirects to /hang/ issued once per URL.
    p2_hop2 <- sub("127.0.0.1", "localhost", p2$url("/hop2/"))
    urls_d <- c(
        vapply(
            1:6,
            function(i) {
                p1$url(sprintf("/delay-to/%d?loc=%s%d", i, p2_hop2, i))
            },
            character(1L)
        ),
        vapply(
            7:8,
            function(i) {
                sub(
                    "127.0.0.1",
                    "localhost",
                    p2$url(sprintf("/redir-slow/%d", i))
                )
            },
            character(1L)
        )
    )
    res_d <- query_result__run_url_checks(
        urls = urls_d,
        timeout = 2L,
        network_policy = NULL,
        concurrency = 8L,
        retry_failed = FALSE,
        serial_check = function(url) {
            serial_called <<- c(serial_called, url)
            list(reachable = FALSE, error = "unexpected serial fallback")
        },
        done_result = done_ok
    )
    expect_length(serial_called, 0L)
    expect_true(all(vapply(res_d, `[[`, logical(1L), "reachable")))

    urls_prio <- c(
        p2$url("/ttl-redir"),
        sub("127.0.0.1", "localhost", p2$url("/slow-sibling")),
        p2$url("/redir-300")
    )
    res_prio <- query_result__run_url_checks(
        urls = urls_prio,
        timeout = 3L,
        network_policy = list(connect_timeout = 0),
        concurrency = 2L,
        retry_failed = FALSE,
        serial_check = function(url) {
            serial_called <<- c(serial_called, url)
            list(reachable = FALSE, error = "unexpected serial fallback")
        },
        done_result = done_ok
    )
    expect_length(serial_called, 0L)
    expect_true(all(vapply(res_prio, `[[`, logical(1L), "reachable")))

    urls_dds_redir <- c(
        p2$url("/hop1.nc"),
        sub("127.0.0.1", "localhost", p2$url("/valid.nc"))
    )
    res_dds_redir <- query_result__check_opendap_urls(
        urls = urls_dds_redir,
        timeout = 2L,
        network_policy = NULL,
        concurrency = 2L
    )
    expect_named(res_dds_redir, urls_dds_redir)
    expect_true(all(vapply(res_dds_redir, `[[`, logical(1L), "reachable")))

    urls_budget <- vapply(
        1:2,
        function(i) {
            sub(
                "127.0.0.1",
                "localhost",
                p2$url(sprintf("/redir-budget/%d", i))
            )
        },
        character(1L)
    )
    res_budget <- query_result__run_url_checks(
        urls = urls_budget,
        timeout = 1L,
        network_policy = NULL,
        concurrency = 2L,
        retry_failed = FALSE,
        serial_check = function(url) {
            serial_called <<- c(serial_called, url)
            list(reachable = FALSE, error = "unexpected serial fallback")
        },
        done_result = done_ok
    )
    expect_length(serial_called, 0L)
    expect_false(any(vapply(res_budget, `[[`, logical(1L), "reachable")))

    urls_e <- vapply(
        1:8,
        function(i) {
            sub(
                "127.0.0.1",
                "localhost",
                p2$url(sprintf("/redir-hang/%d", i))
            )
        },
        character(1L)
    )
    res_e <- query_result__run_url_checks(
        urls = urls_e,
        timeout = 1L,
        network_policy = NULL,
        concurrency = 8L,
        retry_failed = FALSE,
        serial_check = function(url) {
            serial_called <<- c(serial_called, url)
            list(reachable = FALSE, error = "unexpected serial fallback")
        },
        done_result = done_ok
    )
    expect_length(serial_called, 0L)
    expect_false(any(vapply(res_e, `[[`, logical(1L), "reachable")))
    stats_e <- as.integer(strsplit(
        readLines(p1$url("/stats"), warn = FALSE),
        " "
    )[[1L]])
    expect_identical(stats_e[[2L]], 14L)
})
# }}}

# test_that("OPeNDAP DDS checks survive split-write redirect headers and truncated redirect bodies") {{{
test_that("OPeNDAP DDS checks survive split-write redirect headers and truncated redirect bodies", {
    skip_on_cran()
    skip_if_not_installed("processx")
    skip_if_not(exists("serverSocket", envir = baseenv()))
    withr::local_envvar(c(
        no_proxy = "127.0.0.1,localhost",
        NO_PROXY = "127.0.0.1,localhost"
    ))

    port_file <- tempfile(fileext = ".port")
    srv_script <- tempfile(fileext = ".R")
    withr::defer(unlink(c(port_file, srv_script), force = TRUE, expand = FALSE))

    writeLines(
        c(
            'args <- commandArgs(trailingOnly = TRUE)',
            'port_file <- args[[1L]]',
            'srv <- NULL',
            'port <- NA_integer_',
            'for (cand in sample(25000L:55000L, 60L)) {',
            '    srv <- tryCatch(serverSocket(port = cand), error = function(e) NULL)',
            '    if (!is.null(srv)) { port <- cand; break }',
            '}',
            'if (is.null(srv)) stop("failed to bind test socket")',
            'tmp_port <- paste0(port_file, ".tmp")',
            'writeLines(as.character(port), tmp_port)',
            'file.rename(tmp_port, port_file)',
            'delayed <- list()',
            'delayed_dds <- list()',
            'on.exit({',
            '    for (d in delayed) try(close(d$con), silent = TRUE)',
            '    for (d in delayed_dds) try(close(d$con), silent = TRUE)',
            '    try(close(srv), silent = TRUE)',
            '}, add = TRUE)',
            'dds_body <- "Dataset { Float32 tas[time = 1]; } valid.nc;"',
            'send_dds <- function(con, ok) {',
            '    if (ok) {',
            '        hdr <- sprintf(',
            '            "HTTP/1.1 200 OK\\r\\nContent-Length: %d\\r\\nConnection: close\\r\\n\\r\\n%s",',
            '            nchar(dds_body, type = "bytes"),',
            '            dds_body',
            '        )',
            '        writeBin(charToRaw(hdr), con)',
            '    } else {',
            '        writeBin(charToRaw("HTTP/1.1 403 Forbidden\\r\\nContent-Length: 0\\r\\nConnection: close\\r\\n\\r\\n"), con)',
            '    }',
            '    close(con)',
            '}',
            'deadline <- Sys.time() + 25',
            'while (Sys.time() < deadline) {',
            '    if (length(delayed)) {',
            '        now <- Sys.time()',
            '        keep <- logical(length(delayed))',
            '        for (i in seq_along(delayed)) {',
            '            if (delayed[[i]]$close_at <= now) {',
            '                try(close(delayed[[i]]$con), silent = TRUE)',
            '            } else {',
            '                keep[[i]] <- TRUE',
            '            }',
            '        }',
            '        delayed <- delayed[keep]',
            '    }',
            '    if (length(delayed_dds)) {',
            '        now <- Sys.time()',
            '        keep <- logical(length(delayed_dds))',
            '        for (i in seq_along(delayed_dds)) {',
            '            if (delayed_dds[[i]]$send_at <= now) {',
            '                try(send_dds(delayed_dds[[i]]$con, TRUE), silent = TRUE)',
            '            } else {',
            '                keep[[i]] <- TRUE',
            '            }',
            '        }',
            '        delayed_dds <- delayed_dds[keep]',
            '    }',
            '    if (!isTRUE(socketSelect(list(srv), timeout = 0.02))) next',
            '    con <- socketAccept(srv, blocking = TRUE, open = "r+b")',
            '    req_lines <- character()',
            '    repeat {',
            '        ln <- tryCatch(readLines(con, n = 1L, warn = FALSE), error = function(e) character())',
            '        if (!length(ln)) break',
            '        ln <- sub("\\\\r$", "", ln)',
            '        if (!nzchar(ln)) break',
            '        req_lines <- c(req_lines, ln)',
            '    }',
            '    if (!length(req_lines)) { close(con); next }',
            '    path <- sub("^\\\\S+\\\\s+(\\\\S+).*$", "\\\\1", req_lines[[1L]])',
            '    cookie_hdr <- paste(req_lines[grepl("^cookie:", req_lines, ignore.case = TRUE)], collapse = "; ")',
            '    if (identical(path, "/split.nc.dds")) {',
            '        writeBin(charToRaw("HTTP/1.1 302 Found\\r\\nLocation: /cookie-split.nc.dds\\r\\n"), con)',
            '        Sys.sleep(0.05)',
            '        writeBin(charToRaw("Set-Cookie: split=ok; Path=/\\r\\nConnection: close\\r\\n\\r\\nwait"), con)',
            '        delayed[[length(delayed) + 1L]] <- list(con = con, close_at = Sys.time() + 3)',
            '    } else if (identical(path, "/cookie-split.nc.dds")) {',
            '        send_dds(con, grepl("split=ok", cookie_hdr, fixed = TRUE))',
            '    } else if (identical(path, "/truncated.nc.dds")) {',
            '        writeBin(c(charToRaw("HTTP/1.1 302 Found\\r\\nX-Info: caf"), as.raw(0xe9), charToRaw("\\r\\nLocation: /cookie-trunc.nc.dds\\r\\nSet-Cookie: trunc=ok; Path=/\\r\\nContent-Length: 5000\\r\\nConnection: close\\r\\n\\r\\npartial")), con)',
            '        close(con)',
            '    } else if (identical(path, "/cookie-trunc.nc.dds")) {',
            '        send_dds(con, grepl("trunc=ok", cookie_hdr, fixed = TRUE))',
            '    } else if (identical(path, "/trailer.nc.dds")) {',
            '        writeBin(charToRaw("HTTP/1.1 302 Found\\r\\nLocation: /cookie-trunc.nc.dds\\r\\nSet-Cookie: trunc=ok; Path=/\\r\\nTransfer-Encoding: chunked\\r\\nTrailer: Server-Timing\\r\\nConnection: close\\r\\n\\r\\n0\\r\\nServer-Timing: dur=1\\r\\n"), con)',
            '        close(con)',
            '    } else if (startsWith(path, "http://")) {',
            '        delayed_dds[[length(delayed_dds) + 1L]] <- list(con = con, send_at = Sys.time() + 0.9)',
            '    } else {',
            '        writeBin(charToRaw("HTTP/1.1 404 Not Found\\r\\nContent-Length: 0\\r\\nConnection: close\\r\\n\\r\\n"), con)',
            '        close(con)',
            '    }',
            '}'
        ),
        srv_script
    )

    proc <- processx::process$new(
        file.path(R.home("bin"), "Rscript"),
        args = c(srv_script, port_file),
        stdout = "|",
        stderr = "|"
    )
    withr::defer(try(proc$kill(), silent = TRUE))

    t0 <- proc.time()[["elapsed"]]
    while (
        !file.exists(port_file) &&
            proc$is_alive() &&
            (proc.time()[["elapsed"]] - t0) < 5
    ) {
        Sys.sleep(0.05)
    }
    expect_true(file.exists(port_file))
    port <- as.integer(readLines(port_file, n = 1L, warn = FALSE))
    expect_true(is.finite(port) && port > 0L)

    urls_edge <- c(
        sprintf("http://127.0.0.1:%d/split.nc", port),
        sprintf("http://127.0.0.1:%d/truncated.nc", port),
        sprintf("http://127.0.0.1:%d/trailer.nc", port)
    )
    res_edge <- expect_no_warning(query_result__check_opendap_urls(
        urls = urls_edge,
        timeout = 2L,
        network_policy = NULL,
        concurrency = 3L
    ))
    expect_named(res_edge, urls_edge)
    expect_true(all(vapply(res_edge, `[[`, logical(1L), "reachable")))

    withr::with_envvar(
        c(
            HTTP_PROXY = "",
            https_proxy = "",
            HTTPS_PROXY = "",
            all_proxy = "",
            ALL_PROXY = "",
            http_proxy = sprintf("http://127.0.0.1:%d", port),
            no_proxy = "192.0.2.0/24",
            NO_PROXY = "192.0.2.0/24"
        ),
        {
            urls_proxy_v6 <- c(
                sprintf("http://[::1]:2/f%d.nc", 1:4),
                sprintf("http://127.0.0.2:2/f%d.nc", 5:8)
            )
            res_proxy_v6 <- query_result__check_opendap_urls(
                urls = urls_proxy_v6,
                timeout = 1.5,
                network_policy = NULL,
                concurrency = 8L
            )
            expect_named(res_proxy_v6, urls_proxy_v6)
            expect_true(all(vapply(
                res_proxy_v6,
                `[[`,
                logical(1L),
                "reachable"
            )))
        }
    )
})
# }}}

# test_that("query_result__alloc_slots apportions leftover slots by fractional quota and query_result__proxy_bypassed matches CIDRs") {{{
test_that("query_result__alloc_slots apportions leftover slots by fractional quota and query_result__proxy_bypassed matches CIDRs", {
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
        query_result__proxy_bypassed("127.0.0.2", "*"),
        TRUE
    )
    expect_identical(
        query_result__proxy_bypassed("127.0.0.2", "* "),
        FALSE
    )

    expect_identical(
        query_result__proxy_bypassed(
            c("127.0.0.2", "[::1]", "[fd00::1]"),
            "0.0.0.0/0,::/0,[::1],::1/128,.2"
        ),
        c(FALSE, FALSE, FALSE)
    )
    expect_identical(
        query_result__proxy_bypassed(
            "node-a.example.org",
            "localhost,127.0.0.1,\n.example.org"
        ),
        FALSE
    )
    expect_identical(
        query_result__proxy_bypassed("127.0.0.2", "localhost foo,127.0.0.2"),
        FALSE
    )
    expect_identical(
        query_result__proxy_bypassed("127.0.0.2", "127.0.0.2 foo,bar"),
        TRUE
    )
    expect_identical(
        query_result__wave_host(c("http://localhost/a", "http://localhost./a")),
        c("localhost", "localhost")
    )
    expect_identical(
        query_result__proxy_bypassed(
            c("localhost.", "localhost..", "127.0.0.2"),
            "localhost.,.127.0.0.2,127.0.0.2."
        ),
        c(TRUE, FALSE, FALSE)
    )

    has_cidr <- query_result__curl_has_cidr()
    withr::with_envvar(
        c(
            http_proxy = "http://proxy.example:8080",
            no_proxy = "127.0.0.0/8,192.168.1.0/24,::1,fd00::/8,::1/128,bad/cidr,1.2.3.4/99",
            NO_PROXY = "127.0.0.0/8,192.168.1.0/24,::1,fd00::/8,::1/128,bad/cidr,1.2.3.4/99"
        ),
        {
            expect_identical(
                query_result__wave_host(c(
                    "http://127.0.0.2/a",
                    "http://192.168.1.42/a",
                    "http://[::1]:8080/a",
                    "http://192.168.2.1/a",
                    "http://[fd00::1]/a"
                )),
                c(
                    if (has_cidr) {
                        "127.0.0.2"
                    } else {
                        "_proxy:proxy.example"
                    },
                    if (has_cidr) {
                        "192.168.1.42"
                    } else {
                        "_proxy:proxy.example"
                    },
                    "[::1]",
                    "_proxy:proxy.example",
                    "_proxy:proxy.example"
                )
            )
        }
    )
    withr::with_envvar(
        c(
            HTTP_PROXY = "",
            HTTPS_PROXY = "",
            http_proxy = "http://127.0.0.1:8080/",
            https_proxy = "127.0.0.1:8080",
            no_proxy = "",
            NO_PROXY = ""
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
            HTTP_PROXY = "",
            http_proxy = "http://proxy.example:8080",
            no_proxy = "node-a.example.org:80,node-b.example.org:80",
            NO_PROXY = "node-a.example.org:80,node-b.example.org:80"
        ),
        expect_identical(
            query_result__wave_host(c(
                "http://node-a.example.org/f1.nc",
                "http://node-b.example.org/f1.nc"
            )),
            rep("_proxy:proxy.example", 2L)
        )
    )
    withr::with_envvar(
        c(
            HTTP_PROXY = "",
            http_proxy = "http://proxy.example:8080",
            no_proxy = "localhost,*",
            NO_PROXY = "localhost,*"
        ),
        expect_identical(
            query_result__wave_host(c(
                "http://node-a.example.org/f1.nc",
                "http://node-b.example.org/f1.nc"
            )),
            rep("_proxy:proxy.example", 2L)
        )
    )
    if (!identical(.Platform$OS.type, "windows")) {
        withr::with_envvar(
            c(
                http_proxy = "",
                HTTP_PROXY = "http://proxy.example:8080",
                no_proxy = "",
                NO_PROXY = ""
            ),
            expect_identical(
                query_result__wave_host(c(
                    "http://node-a.example.org/f1.nc",
                    "http://node-b.example.org/f1.nc"
                )),
                c("node-a.example.org", "node-b.example.org")
            )
        )
    }
})
# }}}

# }}}
# vim: fdm=marker :
