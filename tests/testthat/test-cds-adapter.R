# Build a local OGC-shaped webfakes server for testing cds__http() streaming,
# auth scoping, redirects, license errors, polling retries, and partial streams.
cds_test__server <- function(handler_state = NULL) {
    testthat::skip_if_not_installed("webfakes")
    app <- webfakes::new_app()
    app$locals$posts <- 0L
    app$locals$polls <- 0L
    app$locals$auth_headers <- character()
    app$locals$asset_auth_headers <- character()
    app$locals$mode <- if (is.null(handler_state$mode)) {
        "ok"
    } else {
        handler_state$mode
    }

    app$post(
        "/api/profiles/v1/account/verification/pat",
        function(req, res, locals) {
            if (identical(locals$mode, "auth_401")) {
                return(
                    res$set_status(401L)$send_json(
                        list(detail = "invalid token secret-pat-xyz"),
                        auto_unbox = TRUE
                    )
                )
            }
            res$send_json(list(authenticated = TRUE), auto_unbox = TRUE)
        }
    )

    app$post(
        "/api/retrieve/v1/processes/:dataset/execution",
        function(req, res, locals) {
            locals$posts <- locals$posts + 1L
            token <- req$get_header("PRIVATE-TOKEN")
            locals$auth_headers <- c(
                locals$auth_headers,
                if (is.null(token)) "" else token
            )
            if (identical(locals$mode, "auth_401")) {
                return(
                    res$set_status(401L)$send_json(
                        list(detail = "unauthorized token secret-pat-xyz"),
                        auto_unbox = TRUE
                    )
                )
            }
            if (identical(locals$mode, "forbidden_403")) {
                return(
                    res$set_status(403L)$send_json(
                        list(detail = "account suspended"),
                        auto_unbox = TRUE
                    )
                )
            }
            if (
                identical(locals$mode, "license_then_ok") && locals$posts == 1L
            ) {
                return(
                    res$set_status(403L)$send_json(
                        list(
                            detail = "Not all required licences have been accepted"
                        ),
                        auto_unbox = TRUE
                    )
                )
            }
            if (identical(locals$mode, "license_always")) {
                return(
                    res$set_status(403L)$send_json(
                        list(
                            detail = "Not all required licences have been accepted"
                        ),
                        auto_unbox = TRUE
                    )
                )
            }
            res$set_status(201L)$send_json(
                list(
                    status = "accepted",
                    links = list(list(
                        rel = "monitor",
                        href = "/api/retrieve/v1/jobs/job-1"
                    ))
                ),
                auto_unbox = TRUE
            )
        }
    )

    app$get("/api/retrieve/v1/jobs/:job", function(req, res, locals) {
        locals$polls <- locals$polls + 1L
        if (identical(locals$mode, "poll_transient")) {
            if (locals$polls == 1L) {
                return(
                    res$set_status(503L)$send_json(
                        list(detail = "temporary overload"),
                        auto_unbox = TRUE
                    )
                )
            }
            if (locals$polls == 2L) {
                return(res$send_json(
                    list(status = "queued"),
                    auto_unbox = TRUE
                ))
            }
            if (locals$polls == 3L) {
                return(res$send_json(
                    list(status = "running"),
                    auto_unbox = TRUE
                ))
            }
        }
        if (identical(locals$mode, "poll_429")) {
            if (locals$polls <= 2L) {
                return(
                    res$set_status(429L)$send_json(
                        list(detail = "rate limited"),
                        auto_unbox = TRUE
                    )
                )
            }
        }
        if (identical(locals$mode, "poll_always_503")) {
            return(
                res$set_status(503L)$send_json(
                    list(detail = "still unavailable"),
                    auto_unbox = TRUE
                )
            )
        }
        if (identical(locals$mode, "poll_401")) {
            return(
                res$set_status(401L)$send_json(
                    list(detail = "token revoked"),
                    auto_unbox = TRUE
                )
            )
        }
        if (identical(locals$mode, "job_failed")) {
            return(
                res$send_json(
                    list(
                        status = "failed",
                        message = "bad request secret-pat-xyz"
                    ),
                    auto_unbox = TRUE
                )
            )
        }
        res$send_json(list(status = "successful"), auto_unbox = TRUE)
    })

    app$get("/api/retrieve/v1/jobs/:job/results", function(req, res, locals) {
        if (identical(locals$mode, "redirect_asset")) {
            href <- "/redirect-asset"
            sz <- 16L
        } else if (identical(locals$mode, "size_mismatch")) {
            href <- "/cdn-asset"
            sz <- 999L
        } else {
            href <- "/cdn-asset"
            sz <- 16L
        }
        res$send_json(
            list(
                asset = list(
                    value = list(
                        href = href,
                        `file:size` = sz
                    )
                )
            ),
            auto_unbox = TRUE
        )
    })

    app$get("/cdn-asset", function(req, res, locals) {
        token <- req$get_header("PRIVATE-TOKEN")
        locals$asset_auth_headers <- c(
            locals$asset_auth_headers,
            if (is.null(token)) "" else token
        )
        if (identical(locals$mode, "partial_206")) {
            res$set_status(206L)
        }
        if (identical(locals$mode, "slow_asset")) {
            res$send_chunk(as.raw(1:8))
            Sys.sleep(0.3)
            res$send_chunk(as.raw(9:16))
        } else if (identical(locals$mode, "large_asset")) {
            res$send(as.raw(rep(1L, 4096)))
        } else {
            res$send(as.raw(1:16))
        }
    })

    app$get("/redirect-asset", function(req, res, locals) {
        res$set_status(302L)$set_header("Location", "/cdn-asset")$send("")
    })

    app$get("/stats", function(req, res, locals) {
        res$send_json(
            list(
                posts = locals$posts,
                polls = locals$polls,
                auth_headers = locals$auth_headers,
                asset_auth_headers = locals$asset_auth_headers
            ),
            auto_unbox = TRUE
        )
    })

    webfakes::new_app_process(app)
}
environment(cds_test__server) <- baseenv()

cds_test__stats <- function(server) {
    jsonlite::fromJSON(
        rawToChar(
            curl::curl_fetch_memory(paste0(server$url(), "stats"))$content
        ),
        simplifyVector = TRUE
    )
}

test_that("cds__http enforces host-scoped auth, non-redirect, and redaction", {
    server <- cds_test__server()
    withr::defer(server$stop())
    base <- paste0(sub("/$", "", server$url()), "/api")
    config <- list(url = base, key = "secret-pat-xyz")
    target <- tempfile(fileext = ".nc")
    withr::defer(unlink(target))

    res <- cds__retrieve(
        "reanalysis-era5-single-levels",
        list(variable = "2m_temperature"),
        target,
        config = config,
        poll_interval = 0.01
    )
    expect_identical(readBin(res$path, "raw", n = 20L), as.raw(1:16))

    stats <- cds_test__stats(server)
    expect_identical(stats$auth_headers, "secret-pat-xyz")
    # /cdn-asset is outside /api/, so PRIVATE-TOKEN must never be forwarded.
    expect_identical(stats$asset_auth_headers, "")

    # Missing credentials abort before any HTTP call.
    expect_error(
        cds__http(
            "GET",
            paste0(base, "/retrieve/v1/jobs/1"),
            key = "",
            base_url = base
        ),
        class = "epwshiftr_cds_auth_error"
    )
})

test_that("cds__http rejects redirects and cleans up .part files on stream failures", {
    for (mode in c(
        "redirect_asset",
        "partial_206",
        "size_mismatch",
        "slow_asset",
        "large_asset"
    )) {
        server <- cds_test__server(list(mode = mode))
        base <- paste0(sub("/$", "", server$url()), "/api")
        config <- list(url = base, key = "secret-pat-xyz")
        work <- withr::local_tempdir()
        target <- file.path(work, "out.nc")
        asset <- list(
            url = if (mode == "redirect_asset") {
                paste0(sub("/$", "", server$url()), "/redirect-asset")
            } else {
                paste0(sub("/$", "", server$url()), "/cdn-asset")
            },
            size = if (mode == "size_mismatch") 999 else 16
        )
        http_opts <- if (mode == "large_asset") list(max_bytes = 64) else NULL
        dl_timeout <- if (mode == "slow_asset") 0.1 else Inf
        expect_error(
            cds__download(
                asset,
                target,
                config = config,
                timeout = dl_timeout,
                http_options = http_opts
            ),
            info = mode
        )
        expect_false(file.exists(target), info = mode)
        expect_length(
            list.files(work, pattern = "\\.part$", recursive = TRUE),
            0L
        )
        server$stop()
    }
})

test_that("cds__http and shift_check distinguish 401 auth errors and 403 non-license errors", {
    server_401 <- cds_test__server(list(mode = "auth_401"))
    withr::defer(server_401$stop())
    withr::local_envvar(c(
        ECMWF_DATASTORES_URL = paste0(sub("/$", "", server_401$url()), "/api"),
        ECMWF_DATASTORES_KEY = "secret-pat-xyz"
    ))
    diag <- shift_check(shift_era5(2000), network = TRUE)
    expect_identical(diag$code, "cds_auth_invalid")
    expect_false(grepl("secret-pat-xyz", diag$message, fixed = TRUE))

    err_401 <- tryCatch(
        cds__submit("era5", list(variable = "tas")),
        error = identity
    )
    expect_s3_class(err_401, "epwshiftr_cds_auth_error")
    expect_false(grepl(
        "secret-pat-xyz",
        conditionMessage(err_401),
        fixed = TRUE
    ))

    server_403 <- cds_test__server(list(mode = "forbidden_403"))
    withr::defer(server_403$stop())
    config_403 <- list(
        url = paste0(sub("/$", "", server_403$url()), "/api"),
        key = "secret-pat-xyz"
    )
    err_403 <- tryCatch(
        cds__submit("era5", list(variable = "tas"), config = config_403),
        error = identity
    )
    expect_s3_class(err_403, "epwshiftr_cds_request_error")
    expect_false(inherits(err_403, "epwshiftr_cds_license_error"))
})

test_that("cds__submit handles interactive and non-interactive license acceptance prompts", {
    server <- cds_test__server(list(mode = "license_then_ok"))
    withr::defer(server$stop())
    config <- list(
        url = paste0(sub("/$", "", server$url()), "/api"),
        key = "secret-pat-xyz"
    )

    # Non-interactive: immediate abort with dataset license URL and 1 POST.
    testthat::local_mocked_bindings(
        cds__interactive = function() FALSE,
        .package = "epwshiftr"
    )
    err <- tryCatch(
        cds__submit(
            "reanalysis-era5-single-levels",
            list(variable = "tas"),
            config = config
        ),
        error = identity
    )
    expect_s3_class(err, "epwshiftr_cds_license_error")
    expect_match(
        conditionMessage(err),
        cds__dataset_license_url("reanalysis-era5-single-levels"),
        fixed = TRUE
    )
    expect_identical(cds_test__stats(server)$posts, 1L)

    # Interactive confirm -> retries once and succeeds.
    server2 <- cds_test__server(list(mode = "license_then_ok"))
    withr::defer(server2$stop())
    config2 <- list(
        url = paste0(sub("/$", "", server2$url()), "/api"),
        key = "secret-pat-xyz"
    )
    prompted_url <- NULL
    testthat::local_mocked_bindings(
        cds__interactive = function() TRUE,
        cds__license_prompt = function(dataset_id, license_url) {
            prompted_url <<- license_url
            TRUE
        },
        .package = "epwshiftr"
    )
    job <- cds__submit(
        "reanalysis-era5-single-levels",
        list(variable = "tas"),
        config = config2
    )
    expect_identical(
        prompted_url,
        cds__dataset_license_url("reanalysis-era5-single-levels")
    )
    expect_identical(job$request_id, "job-1")
    expect_identical(cds_test__stats(server2)$posts, 2L)

    # Interactive decline -> aborts without retry (never auto-accepts).
    server3 <- cds_test__server(list(mode = "license_always"))
    withr::defer(server3$stop())
    config3 <- list(
        url = paste0(sub("/$", "", server3$url()), "/api"),
        key = "secret-pat-xyz"
    )
    testthat::local_mocked_bindings(
        cds__interactive = function() TRUE,
        cds__license_prompt = function(dataset_id, license_url) FALSE,
        .package = "epwshiftr"
    )
    expect_error(
        cds__submit(
            "reanalysis-era5-single-levels",
            list(variable = "tas"),
            config = config3
        ),
        class = "epwshiftr_cds_license_error"
    )
    expect_identical(cds_test__stats(server3)$posts, 1L)
})

test_that("cds__wait retries transient polling errors and stops on auth or terminal failures", {
    # 503 -> queued -> running -> successful with sub-second poll_interval
    server <- cds_test__server(list(mode = "poll_transient"))
    withr::defer(server$stop())
    config <- list(
        url = paste0(sub("/$", "", server$url()), "/api"),
        key = "secret-pat-xyz"
    )
    target <- tempfile(fileext = ".nc")
    withr::defer(unlink(target))
    started <- proc.time()[["elapsed"]]
    res <- cds__retrieve(
        "reanalysis-era5-single-levels",
        list(variable = "tas"),
        target,
        config = config,
        timeout = 5,
        poll_interval = 0.02
    )
    elapsed <- proc.time()[["elapsed"]] - started
    expect_lt(elapsed, 2)
    expect_identical(res$job$status, "successful")
    stats <- cds_test__stats(server)
    expect_identical(stats$posts, 1L)
    expect_identical(stats$polls, 4L)

    # 429 retries up to max_retries and succeeds
    server_429 <- cds_test__server(list(mode = "poll_429"))
    withr::defer(server_429$stop())
    config_429 <- list(
        url = paste0(sub("/$", "", server_429$url()), "/api"),
        key = "secret-pat-xyz"
    )
    job_429 <- list(
        dataset_id = "era5",
        request_id = "job-1",
        monitor_url = paste0(config_429$url, "/retrieve/v1/jobs/job-1")
    )
    done_429 <- cds__wait(
        job_429,
        config = config_429,
        timeout = 5,
        poll_interval = 0.01
    )
    expect_identical(done_429$status, "successful")
    expect_identical(cds_test__stats(server_429)$polls, 3L)

    # Exhausted 503 aborts after max_retries + 1 attempts
    server_503 <- cds_test__server(list(mode = "poll_always_503"))
    withr::defer(server_503$stop())
    config_503 <- list(
        url = paste0(sub("/$", "", server_503$url()), "/api"),
        key = "secret-pat-xyz"
    )
    job_503 <- list(
        dataset_id = "era5",
        request_id = "job-1",
        monitor_url = paste0(config_503$url, "/retrieve/v1/jobs/job-1")
    )
    expect_error(
        cds__wait(
            job_503,
            config = config_503,
            timeout = 5,
            poll_interval = 0.01,
            max_retries = 2L
        ),
        class = "epwshiftr_cds_request_error"
    )
    expect_identical(cds_test__stats(server_503)$polls, 3L)

    # 401 during polling is NOT retried
    server_401 <- cds_test__server(list(mode = "poll_401"))
    withr::defer(server_401$stop())
    config_401 <- list(
        url = paste0(sub("/$", "", server_401$url()), "/api"),
        key = "secret-pat-xyz"
    )
    job_401 <- list(
        dataset_id = "era5",
        request_id = "job-1",
        monitor_url = paste0(config_401$url, "/retrieve/v1/jobs/job-1")
    )
    expect_error(
        cds__wait(
            job_401,
            config = config_401,
            timeout = 5,
            poll_interval = 0.01
        ),
        class = "epwshiftr_cds_auth_error"
    )
    expect_identical(cds_test__stats(server_401)$polls, 1L)

    # Terminal failed job is NOT retried and secret is redacted
    server_fail <- cds_test__server(list(mode = "job_failed"))
    withr::defer(server_fail$stop())
    config_fail <- list(
        url = paste0(sub("/$", "", server_fail$url()), "/api"),
        key = "secret-pat-xyz"
    )
    job_fail <- list(
        dataset_id = "era5",
        request_id = "job-1",
        monitor_url = paste0(config_fail$url, "/retrieve/v1/jobs/job-1")
    )
    err_fail <- tryCatch(
        cds__wait(
            job_fail,
            config = config_fail,
            timeout = 5,
            poll_interval = 0.01
        ),
        error = identity
    )
    expect_s3_class(err_fail, "epwshiftr_cds_processing_error")
    expect_false(grepl(
        "secret-pat-xyz",
        conditionMessage(err_fail),
        fixed = TRUE
    ))
    expect_identical(cds_test__stats(server_fail)$polls, 1L)
})

test_that("cds__retrieve cancels remote job on epwshiftr_shift_cancelled", {
    methods <- character()
    testthat::local_mocked_bindings(
        cds__http = function(
            method,
            url,
            key = "",
            body = NULL,
            timeout = 120,
            ...
        ) {
            methods <<- c(methods, method)
            if (identical(method, "POST")) {
                return(list(
                    status_code = 201L,
                    body = list(
                        status = "accepted",
                        links = list(list(
                            rel = "monitor",
                            href = "/api/retrieve/v1/jobs/job-9"
                        ))
                    ),
                    url = url
                ))
            }
            if (identical(method, "GET")) {
                return(list(
                    status_code = 200L,
                    body = list(status = "running", links = list()),
                    url = url
                ))
            }
            list(status_code = 200L, body = list(), url = url)
        },
        .package = "epwshiftr"
    )
    reporter <- list(
        heartbeat = function(...) NULL,
        check_cancel = function(...) {
            cli::cli_abort("cancelled", class = "epwshiftr_shift_cancelled")
        }
    )
    expect_error(
        cds__retrieve(
            "era5",
            list(variable = "tas"),
            tempfile(fileext = ".nc"),
            config = list(url = "https://example.test/api", key = "secret"),
            reporter = reporter,
            poll_interval = 0
        ),
        class = "epwshiftr_shift_cancelled"
    )
    expect_identical(methods, c("POST", "GET", "DELETE"))
})

test_that("era_epw__retrieve resumes from receipt.json through the single cds__http seam", {
    work <- withr::local_tempdir()
    request <- list(variable = "2m_temperature")
    calls <- character()
    fail_download <- TRUE
    withr::local_envvar(c(
        ECMWF_DATASTORES_URL = "https://example.test/api",
        ECMWF_DATASTORES_KEY = "secret-epw-token"
    ))
    testthat::local_mocked_bindings(
        cds__http = function(
            method,
            url,
            key = "",
            body = NULL,
            timeout = 120,
            target = NULL,
            base_url = NULL,
            ...
        ) {
            calls <<- c(calls, paste(method, url))
            if (identical(method, "POST")) {
                return(list(
                    status_code = 201L,
                    body = list(
                        status = "accepted",
                        links = list(list(
                            rel = "monitor",
                            href = "/api/retrieve/v1/jobs/epw-job-1"
                        ))
                    ),
                    url = url
                ))
            }
            if (!is.null(target)) {
                if (isTRUE(fail_download)) {
                    writeBin(as.raw(1:4), target)
                    cli::cli_abort(
                        "download failed secret-epw-token",
                        class = "epwshiftr_cds_request_error"
                    )
                }
                writeBin(as.raw(1:8), target)
                return(list(status_code = 200L, headers = raw(), url = url))
            }
            if (endsWith(url, "/results")) {
                return(list(
                    status_code = 200L,
                    body = list(
                        asset = list(
                            value = list(
                                href = "https://cdn.example/data.nc",
                                `file:size` = 8
                            )
                        )
                    ),
                    url = url
                ))
            }
            list(
                status_code = 200L,
                body = list(status = "successful", links = list()),
                url = url
            )
        },
        .package = "epwshiftr"
    )

    expect_error(
        era_epw__retrieve(request, shift_era5(2001, poll_interval = 0.01), work)
    )
    receipt <- jsonlite::read_json(file.path(work, "receipt.json"))
    expect_identical(receipt$status, "retrieval_error")
    expect_identical(receipt$job$request_id, "epw-job-1")
    expect_false(grepl("secret-epw-token", receipt$error, fixed = TRUE))
    expect_length(list.files(work, pattern = "\\.part$", recursive = TRUE), 0L)

    fail_download <- FALSE
    out <- era_epw__retrieve(
        request,
        shift_era5(2001, poll_interval = 0.01),
        work
    )
    expect_identical(readBin(out, "raw", n = 10L), as.raw(1:8))
    # Only 1 POST total across both invocations
    expect_identical(sum(startsWith(calls, "POST ")), 1L)
})

test_that("era_epw__implementation tracks physical_units helpers and constants", {
    baseline <- era_epw__implementation()
    expect_true(is.character(baseline) && nzchar(baseline))

    ns <- asNamespace("epwshiftr")
    expect_true(exists("physical_units__convert_variable_checked", envir = ns))
    expect_true(exists("PHYSICAL_UNITS_VARIABLE_SPECS", envir = ns))
})

test_that("cds__status, cds__result, and cds__cancel never leak PRIVATE-TOKEN off-origin", {
    testthat::skip_if_not_installed("webfakes")

    off_app <- webfakes::new_app()
    off_app$locals$tokens <- list()
    record_off <- function(req, locals, name) {
        token <- req$get_header("PRIVATE-TOKEN")
        locals$tokens[[name]] <- if (is.null(token)) "" else token
    }
    off_app$get("/monitor-trap", function(req, res, locals) {
        record_off(req, locals, "monitor")
        res$send_json(
            list(
                status = "successful",
                links = list(list(rel = "results", href = "/results-trap"))
            ),
            auto_unbox = TRUE
        )
    })
    off_app$get("/results-trap", function(req, res, locals) {
        record_off(req, locals, "results")
        res$send_json(
            list(
                asset = list(
                    value = list(href = "/asset.nc", `file:size` = 8L)
                )
            ),
            auto_unbox = TRUE
        )
    })
    off_app$get("/asset.nc", function(req, res, locals) {
        record_off(req, locals, "asset")
        res$send(as.raw(1:8))
    })
    off_app$delete("/cancel-trap", function(req, res, locals) {
        record_off(req, locals, "cancel")
        res$send_json(list(status = "dismissed"), auto_unbox = TRUE)
    })
    off_app$get("/tokens", function(req, res, locals) {
        res$send_json(locals$tokens, auto_unbox = TRUE)
    })
    off_server <- webfakes::new_app_process(off_app)
    withr::defer(off_server$stop())

    api_app <- webfakes::new_app()
    api_app$locals$cancel_token <- NULL
    off_base <- sub("/$", "", off_server$url())
    api_app$post(
        "/api/retrieve/v1/processes/:dataset/execution",
        function(req, res, locals) {
            res$set_status(201L)$send_json(
                list(
                    status = "accepted",
                    links = list(list(
                        rel = "monitor",
                        href = paste0(off_base, "/monitor-trap")
                    ))
                ),
                auto_unbox = TRUE
            )
        }
    )
    api_app$delete("/api/retrieve/v1/jobs/:job", function(req, res, locals) {
        token <- req$get_header("PRIVATE-TOKEN")
        locals$cancel_token <- if (is.null(token)) "" else token
        res$send_json(list(status = "dismissed"), auto_unbox = TRUE)
    })
    api_app$get("/cancel-token", function(req, res, locals) {
        res$send_json(list(token = locals$cancel_token), auto_unbox = TRUE)
    })
    api_server <- webfakes::new_app_process(api_app)
    withr::defer(api_server$stop())

    config <- list(
        url = paste0(sub("/$", "", api_server$url()), "/api"),
        key = "secret-pat-xyz"
    )
    target <- tempfile(fileext = ".nc")
    withr::defer(unlink(target))

    res <- cds__retrieve(
        "reanalysis-era5-single-levels",
        list(variable = "tas"),
        target,
        config = config,
        poll_interval = 0.01
    )
    expect_identical(readBin(res$path, "raw", n = 10L), as.raw(1:8))

    cds__cancel(
        list(monitor_url = paste0(off_base, "/cancel-trap")),
        config = config
    )
    tokens <- jsonlite::fromJSON(
        rawToChar(
            curl::curl_fetch_memory(paste0(off_server$url(), "tokens"))$content
        ),
        simplifyVector = TRUE
    )
    expect_identical(tokens$monitor, "")
    expect_identical(tokens$results, "")
    expect_identical(tokens$asset, "")
    expect_identical(tokens$cancel, "")

    cds__cancel(
        list(monitor_url = paste0(config$url, "/retrieve/v1/jobs/job-1")),
        config = config
    )
    on_origin <- jsonlite::fromJSON(
        rawToChar(
            curl::curl_fetch_memory(paste0(
                api_server$url(),
                "cancel-token"
            ))$content
        ),
        simplifyVector = TRUE
    )
    expect_identical(on_origin$token, "secret-pat-xyz")
})

test_that("era_epw__retrieve recovers cleanly after pre-job 403 license and 401 auth rejections", {
    testthat::skip_if_not_installed("webfakes")
    app <- webfakes::new_app()
    app$locals$mode <- "license_403"
    app$locals$posts <- 0L
    app$post(
        "/api/retrieve/v1/processes/:dataset/execution",
        function(req, res, locals) {
            locals$posts <- locals$posts + 1L
            if (identical(locals$mode, "license_403")) {
                return(
                    res$set_status(403L)$send_json(
                        list(
                            detail = "Required licences not accepted secret-epw-key"
                        ),
                        auto_unbox = TRUE
                    )
                )
            }
            if (identical(locals$mode, "auth_401")) {
                return(
                    res$set_status(401L)$send_json(
                        list(detail = "invalid token secret-epw-key"),
                        auto_unbox = TRUE
                    )
                )
            }
            res$set_status(201L)$send_json(
                list(
                    status = "accepted",
                    links = list(list(
                        rel = "monitor",
                        href = "/api/retrieve/v1/jobs/job-1"
                    ))
                ),
                auto_unbox = TRUE
            )
        }
    )
    app$get("/api/retrieve/v1/jobs/:job", function(req, res, locals) {
        res$send_json(list(status = "successful"), auto_unbox = TRUE)
    })
    app$get("/api/retrieve/v1/jobs/:job/results", function(req, res, locals) {
        res$send_json(
            list(
                asset = list(
                    value = list(href = "/asset.nc", `file:size` = 8L)
                )
            ),
            auto_unbox = TRUE
        )
    })
    app$get("/asset.nc", function(req, res, locals) {
        res$send(as.raw(1:8))
    })
    app$post("/mode/:mode", function(req, res, locals) {
        locals$mode <- req$params$mode
        res$send_json(list(mode = locals$mode), auto_unbox = TRUE)
    })
    server <- webfakes::new_app_process(app)
    withr::defer(server$stop())

    withr::local_envvar(c(
        ECMWF_DATASTORES_URL = paste0(sub("/$", "", server$url()), "/api"),
        ECMWF_DATASTORES_KEY = "secret-epw-key"
    ))
    testthat::local_mocked_bindings(
        cds__interactive = function() FALSE,
        .package = "epwshiftr"
    )

    work_403 <- withr::local_tempdir()
    request <- list(variable = "2m_temperature")
    source <- shift_era5(2001, poll_interval = 0.01)

    expect_error(
        era_epw__retrieve(request, source, work_403),
        class = "epwshiftr_cds_license_error"
    )
    receipt_403 <- jsonlite::read_json(file.path(work_403, "receipt.json"))
    expect_identical(receipt_403$status, "failed")
    expect_null(receipt_403$job)
    expect_false(grepl("secret-epw-key", receipt_403$error, fixed = TRUE))

    curl::curl_fetch_memory(
        paste0(server$url(), "mode/ok"),
        handle = curl::new_handle(customrequest = "POST")
    )
    out_403 <- era_epw__retrieve(request, source, work_403)
    expect_identical(readBin(out_403, "raw", n = 10L), as.raw(1:8))

    curl::curl_fetch_memory(
        paste0(server$url(), "mode/auth_401"),
        handle = curl::new_handle(customrequest = "POST")
    )
    work_401 <- withr::local_tempdir()
    expect_error(
        era_epw__retrieve(request, source, work_401),
        class = "epwshiftr_cds_auth_error"
    )
    receipt_401 <- jsonlite::read_json(file.path(work_401, "receipt.json"))
    expect_identical(receipt_401$status, "failed")
    expect_null(receipt_401$job)
    expect_false(grepl("secret-epw-key", receipt_401$error, fixed = TRUE))

    curl::curl_fetch_memory(
        paste0(server$url(), "mode/ok"),
        handle = curl::new_handle(customrequest = "POST")
    )
    out_401 <- era_epw__retrieve(request, source, work_401)
    expect_identical(readBin(out_401, "raw", n = 10L), as.raw(1:8))
})

test_that("cds__http, cds__submit, cds__wait, and shift_check never evaluate glue braces in provider payloads", {
    testthat::skip_if_not_installed("webfakes")
    app <- webfakes::new_app()
    app$locals$mode <- "http_403_braces"
    app$post(
        "/api/profiles/v1/account/verification/pat",
        function(req, res, locals) {
            res$set_status(403L)$send_json(
                list(
                    detail = "forbidden {stop('glue_eval')} secret-pat-xyz"
                ),
                auto_unbox = TRUE
            )
        }
    )
    app$post(
        "/api/retrieve/v1/processes/:dataset/execution",
        function(req, res, locals) {
            if (identical(locals$mode, "license_braces")) {
                return(
                    res$set_status(403L)$send_json(
                        list(
                            detail = "Required licence not accepted {stop('glue_eval')} secret-pat-xyz"
                        ),
                        auto_unbox = TRUE
                    )
                )
            }
            res$set_status(403L)$send(
                '{"error": "forbidden {stop(\'glue_eval\')} secret-pat-xyz"}'
            )
        }
    )
    app$get("/api/retrieve/v1/jobs/:job", function(req, res, locals) {
        res$send_json(
            list(
                status = "failed",
                message = "job failed {1+1} secret-pat-xyz"
            ),
            auto_unbox = TRUE
        )
    })
    app$post("/mode/:mode", function(req, res, locals) {
        locals$mode <- req$params$mode
        res$send_json(list(mode = locals$mode), auto_unbox = TRUE)
    })
    server <- webfakes::new_app_process(app)
    withr::defer(server$stop())

    base <- paste0(sub("/$", "", server$url()), "/api")
    config <- list(url = base, key = "secret-pat-xyz")

    err_http <- tryCatch(
        cds__submit("era5", list(variable = "tas"), config = config),
        error = identity
    )
    expect_s3_class(err_http, "epwshiftr_cds_request_error")
    expect_false(inherits(err_http, "epwshiftr_cds_license_error"))
    expect_match(
        conditionMessage(err_http),
        "{stop('glue_eval')}",
        fixed = TRUE
    )
    expect_false(grepl(
        "secret-pat-xyz",
        conditionMessage(err_http),
        fixed = TRUE
    ))

    curl::curl_fetch_memory(
        paste0(server$url(), "mode/license_braces"),
        handle = curl::new_handle(customrequest = "POST")
    )
    testthat::local_mocked_bindings(
        cds__interactive = function() FALSE,
        .package = "epwshiftr"
    )
    err_lic <- tryCatch(
        cds__submit("era5", list(variable = "tas"), config = config),
        error = identity
    )
    expect_s3_class(err_lic, "epwshiftr_cds_license_error")
    expect_match(
        conditionMessage(err_lic),
        "{stop('glue_eval')}",
        fixed = TRUE
    )
    expect_false(grepl(
        "secret-pat-xyz",
        conditionMessage(err_lic),
        fixed = TRUE
    ))

    err_wait <- tryCatch(
        cds__wait(
            list(
                dataset_id = "era5",
                request_id = "job-1",
                monitor_url = paste0(base, "/retrieve/v1/jobs/job-1")
            ),
            config = config,
            timeout = 5,
            poll_interval = 0.01
        ),
        error = identity
    )
    expect_s3_class(err_wait, "epwshiftr_cds_processing_error")
    expect_match(conditionMessage(err_wait), "{1+1}", fixed = TRUE)
    expect_false(grepl(
        "secret-pat-xyz",
        conditionMessage(err_wait),
        fixed = TRUE
    ))

    withr::local_envvar(c(
        ECMWF_DATASTORES_URL = base,
        ECMWF_DATASTORES_KEY = "secret-pat-xyz"
    ))
    diag_403 <- shift_check(shift_era5(2000), network = TRUE)
    expect_identical(diag_403$code, "cds_auth_invalid")
    expect_match(diag_403$message, "{stop('glue_eval')}", fixed = TRUE)
    expect_false(grepl("secret-pat-xyz", diag_403$message, fixed = TRUE))
})

# vim: fdm=marker :
