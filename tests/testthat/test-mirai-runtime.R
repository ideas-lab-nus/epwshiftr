# Unit and lifecycle tests for the unified internal mirai runtime module.

test_that("mirai_runtime error helpers normalize miraiError and errorValue", {
    err_with_msg <- structure(
        "Error: worker exploded",
        class = c("miraiError", "errorValue"),
        message = "worker exploded"
    )
    expect_identical(
        mirai_runtime__error_message(err_with_msg),
        "worker exploded"
    )
    expect_null(mirai_runtime__error_code(err_with_msg))

    err_fallback <- structure(
        "fallback error text",
        class = "miraiError",
        message = ""
    )
    expect_identical(
        mirai_runtime__error_message(err_fallback),
        "fallback error text"
    )

    err_timeout <- structure(5L, class = "errorValue")
    expect_identical(mirai_runtime__error_code(err_timeout), 5L)
    expect_identical(
        mirai_runtime__error_message(err_timeout),
        "mirai worker returned error code 5"
    )

    err_cancelled <- structure(20L, class = "errorValue")
    expect_identical(mirai_runtime__error_code(err_cancelled), 20L)
    expect_identical(
        mirai_runtime__error_message(err_cancelled),
        "mirai worker returned error code 20"
    )

    expect_identical(mirai_runtime__error_message(42L), "")
    expect_null(mirai_runtime__error_code(42L))

    skip_on_cran()
    pool <- mirai_runtime__open_pool(
        n = 1L,
        dispatcher = FALSE,
        prefix = "epwshiftr-err-collect",
        bootstrap = FALSE
    )
    on.exit(
        mirai_runtime__close_pool(pool, force = TRUE, quiet = TRUE),
        add = TRUE
    )
    ok_task <- mirai::mirai(10L + 5L, .compute = pool$profile)
    expect_identical(mirai_runtime__collect(ok_task), 15L)

    fail_task <- mirai::mirai(stop("remote boom"), .compute = pool$profile)
    collected <- mirai_runtime__collect(fail_task)
    expect_s3_class(collected, "simpleError")
    expect_match(conditionMessage(collected), "remote boom")
})

test_that("mirai_runtime__start_pool validates inputs and cleans up on startup failure", {
    expect_error(
        mirai_runtime__start_pool(0L, .compute = "bad-n"),
        "positive|>=|>"
    )
    expect_error(
        mirai_runtime__start_pool(1L, .compute = ""),
        "characters|string"
    )
    expect_error(
        mirai_runtime__start_pool(1L, .compute = "bad-out", output = NA),
        "output|flag|logical"
    )
    expect_error(
        mirai_runtime__start_pool(
            1L,
            .compute = "bad-disp",
            dispatcher = NA
        ),
        "dispatcher|flag|logical"
    )

    skip_on_cran()
    profile <- mirai_runtime__profile("epwshiftr-start-fail")
    local({
        local_mocked_bindings(
            launch_local = function(...) stop("launch failed", call. = FALSE),
            .package = "mirai"
        )
        expect_error(
            mirai_runtime__start_pool(
                1L,
                dispatcher = TRUE,
                .compute = profile
            ),
            "launch failed"
        )
    })
    expect_identical(mirai::status(.compute = profile)$connections, 0L)
    expect_identical(mirai::status(.compute = profile)$daemons, 0L)

    profile_timeout <- mirai_runtime__profile("epwshiftr-start-timeout")
    local({
        local_mocked_bindings(
            launch_local = function(...) invisible(NULL),
            status = function(...) list(connections = 0L, daemons = 1L),
            .package = "mirai"
        )
        expect_error(
            mirai_runtime__start_pool(
                1L,
                dispatcher = TRUE,
                .compute = profile_timeout,
                timeout = 0.05
            ),
            "connection wait exceeded"
        )
    })
    expect_identical(mirai::status(.compute = profile_timeout)$connections, 0L)
    expect_identical(mirai::status(.compute = profile_timeout)$daemons, 0L)
})

test_that("open_pool captures worker identities and bootstraps single and multi workers", {
    skip_on_cran()
    owner <- Sys.getpid()

    for (cfg in list(
        list(n = 1L, dispatcher = FALSE, bootstrap = TRUE),
        list(n = 2L, dispatcher = TRUE, bootstrap = TRUE),
        list(n = 1L, dispatcher = TRUE, bootstrap = FALSE)
    )) {
        pool <- mirai_runtime__open_pool(
            n = cfg$n,
            dispatcher = cfg$dispatcher,
            prefix = "epwshiftr-boot",
            bootstrap = cfg$bootstrap
        )
        pids <- mirai_runtime__pool_pids(pool)
        expect_length(pids, cfg$n)
        expect_length(unique(pids), cfg$n)
        expect_false(owner %in% pids)
        expect_true(all(vapply(
            pool$workers,
            function(w) ps::ps_is_running(w$handle),
            logical(1L)
        )))

        if (isTRUE(cfg$bootstrap)) {
            info <- mirai_runtime__await(
                mirai::everywhere(
                    list(
                        pid = Sys.getpid(),
                        ns = isNamespaceLoaded("epwshiftr"),
                        dt_threads = data.table::getDTthreads(),
                        workers_opt = getOption("epwshiftr.mirai_workers"),
                        progress_opt = getOption("epwshiftr.progress")
                    ),
                    .compute = pool$profile
                )
            )
            expect_length(info, cfg$n)
            expect_setequal(vapply(info, `[[`, integer(1L), "pid"), pids)
            expect_true(all(vapply(info, `[[`, logical(1L), "ns")))
            expect_true(all(
                vapply(info, `[[`, integer(1L), "dt_threads") == 1L
            ))
            expect_true(all(
                vapply(info, `[[`, integer(1L), "workers_opt") == 1L
            ))
            expect_true(all(
                vapply(info, `[[`, logical(1L), "progress_opt") == FALSE
            ))
        }

        mirai_runtime__close_pool(pool)
        expect_true(pool$closed)
        expect_false(any(vapply(
            pool$workers,
            function(w) ps::ps_is_running(w$handle),
            logical(1L)
        )))
        expect_identical(mirai::status(.compute = pool$profile)$connections, 0L)
        expect_identical(mirai::status(.compute = pool$profile)$daemons, 0L)
        # Idempotent second close and NULL close.
        expect_null(mirai_runtime__close_pool(pool))
        expect_null(mirai_runtime__close_pool(NULL))
    }
})

test_that("capture identity failure kills already-started worker and closes profile", {
    skip_on_cran()
    captured_handles <- list()
    captured_profile <- NULL
    withr::defer({
        for (h in captured_handles) {
            if (ps::ps_is_running(h)) {
                try(ps::ps_kill(h), silent = TRUE)
            }
        }
        if (!is.null(captured_profile)) {
            try(mirai::daemons(0L, .compute = captured_profile), silent = TRUE)
        }
    })

    local({
        orig_daemons <- mirai::daemons
        local_mocked_bindings(
            daemons = function(n, ..., .compute = NULL) {
                if (!is.null(n) && n > 0L && !is.null(.compute)) {
                    captured_profile <<- .compute
                }
                orig_daemons(n, ..., .compute = .compute)
            },
            .package = "mirai"
        )
        orig_cmdline <- ps::ps_cmdline
        local_mocked_bindings(
            ps_cmdline = function(p = ps::ps_handle()) {
                if (ps::ps_pid(p) != Sys.getpid()) {
                    captured_handles[[length(captured_handles) + 1L]] <<- p
                    stop("controlled identity failure", call. = FALSE)
                }
                orig_cmdline(p)
            },
            .package = "ps"
        )
        expect_error(
            mirai_runtime__open_pool(
                n = 2L,
                dispatcher = TRUE,
                prefix = "epwshiftr-id-fail",
                bootstrap = FALSE
            ),
            "controlled identity failure"
        )
    })

    expect_true(length(captured_handles) >= 1L)
    expect_false(is.null(captured_profile))
    expect_false(any(vapply(captured_handles, ps::ps_is_running, logical(1L))))
    expect_identical(
        mirai::status(.compute = captured_profile)$connections,
        0L
    )
    expect_identical(mirai::status(.compute = captured_profile)$daemons, 0L)
})

test_that("pre-Pass1 capture await failure propagates immediately without leaking daemons", {
    skip_on_cran()
    captured_profile <- NULL
    withr::defer({
        if (!is.null(captured_profile)) {
            try(mirai::daemons(0L, .compute = captured_profile), silent = TRUE)
        }
    })

    elapsed <- NULL
    local({
        orig_daemons <- mirai::daemons
        local_mocked_bindings(
            daemons = function(n, ..., .compute = NULL) {
                if (!is.null(n) && n > 0L && !is.null(.compute)) {
                    captured_profile <<- .compute
                }
                orig_daemons(n, ..., .compute = .compute)
            },
            .package = "mirai"
        )
        local_mocked_bindings(
            mirai_runtime__await = function(...) {
                stop("simulated capture await failure", call. = FALSE)
            },
            .package = "epwshiftr"
        )
        started <- proc.time()[["elapsed"]]
        expect_error(
            mirai_runtime__open_pool(
                n = 1L,
                dispatcher = TRUE,
                prefix = "epwshiftr-cap-await-fail",
                bootstrap = FALSE
            ),
            "simulated capture await failure"
        )
        elapsed <<- proc.time()[["elapsed"]] - started
    })

    expect_false(is.null(captured_profile))
    expect_lt(elapsed, 2)
    expect_identical(
        mirai::status(.compute = captured_profile)$connections,
        0L
    )
    expect_identical(mirai::status(.compute = captured_profile)$daemons, 0L)
})

test_that("partial Pass-1 capture failure kills captured worker and closes profile immediately", {
    skip_on_cran()
    captured_profile <- NULL
    worker_handles <- list()
    withr::defer({
        for (h in worker_handles) {
            if (ps::ps_is_running(h)) {
                try(ps::ps_kill(h), silent = TRUE)
            }
        }
        if (!is.null(captured_profile)) {
            try(mirai::daemons(0L, .compute = captured_profile), silent = TRUE)
        }
    })

    elapsed <- NULL
    local({
        orig_daemons <- mirai::daemons
        orig_await <- mirai_runtime__await
        local_mocked_bindings(
            daemons = function(n, ..., .compute = NULL) {
                if (!is.null(n) && n > 0L && !is.null(.compute)) {
                    captured_profile <<- .compute
                }
                orig_daemons(n, ..., .compute = .compute)
            },
            .package = "mirai"
        )
        local_mocked_bindings(
            mirai_runtime__await = function(...) {
                pids <- orig_await(...)
                worker_handles <<- lapply(pids, function(pid) {
                    ps::ps_handle(as.integer(pid))
                })
                pids[[2L]] <- structure(19L, class = "errorValue")
                pids
            },
            .package = "epwshiftr"
        )
        started <- proc.time()[["elapsed"]]
        expect_error(
            mirai_runtime__open_pool(
                n = 2L,
                dispatcher = TRUE,
                prefix = "epwshiftr-pass1-partial",
                bootstrap = FALSE
            ),
            "mirai worker returned error code 19"
        )
        elapsed <<- proc.time()[["elapsed"]] - started
    })

    expect_false(is.null(captured_profile))
    expect_length(worker_handles, 2L)
    expect_lt(elapsed, 2)
    expect_false(ps::ps_is_running(worker_handles[[1L]]))
    expect_identical(
        mirai::status(.compute = captured_profile)$connections,
        0L
    )
    expect_identical(mirai::status(.compute = captured_profile)$daemons, 0L)
})

test_that("forced teardown kills recursive child process trees and drains connections", {
    skip_on_cran()
    pool <- mirai_runtime__open_pool(
        n = 1L,
        dispatcher = TRUE,
        prefix = "epwshiftr-child-kill",
        bootstrap = FALSE
    )
    on.exit(
        mirai_runtime__close_pool(pool, force = TRUE, quiet = TRUE),
        add = TRUE
    )

    child_pid_file <- withr::local_tempfile(fileext = ".pid")
    task <- mirai::mirai(
        {
            proc <- processx::process$new(
                "Rscript",
                c("--vanilla", "-e", "Sys.sleep(30)")
            )
            writeLines(as.character(proc$get_pid()), child_pid_file)
            Sys.sleep(30)
        },
        child_pid_file = child_pid_file,
        .compute = pool$profile
    )

    deadline <- proc.time()[["elapsed"]] + 10
    while (
        !file.exists(child_pid_file) && proc.time()[["elapsed"]] < deadline
    ) {
        Sys.sleep(0.02)
    }
    expect_true(file.exists(child_pid_file))
    child_pid <- as.integer(readLines(child_pid_file, n = 1L))
    child_handle <- ps::ps_handle(child_pid)
    expect_true(ps::ps_is_running(child_handle))

    mirai_runtime__close_pool(pool, force = TRUE)
    expect_true(pool$closed)
    expect_false(ps::ps_is_running(pool$workers[[1L]]$handle))
    expect_false(ps::ps_is_running(child_handle))
    expect_identical(mirai::status(.compute = pool$profile)$connections, 0L)
    expect_identical(mirai::status(.compute = pool$profile)$daemons, 0L)
    expect_true(mirai::is_error_value(mirai::collect_mirai(task)))
})

test_that("retire_workers guards against identity mismatch and concurrent exit race", {
    skip_on_cran()
    pool <- mirai_runtime__open_pool(
        n = 1L,
        dispatcher = FALSE,
        prefix = "epwshiftr-guard",
        bootstrap = FALSE
    )
    on.exit(
        mirai_runtime__close_pool(pool, force = TRUE, quiet = TRUE),
        add = TRUE
    )

    killed <- FALSE
    local({
        local_mocked_bindings(
            ps_cmdline = function(...) c("unrelated-process"),
            ps_kill = function(...) {
                killed <<- TRUE
                NULL
            },
            .package = "ps"
        )
        expect_error(
            mirai_runtime__retire_workers(
                pool$workers,
                pool$profile,
                force = TRUE
            ),
            "identity changed"
        )
    })
    expect_false(killed)
    expect_true(ps::ps_is_running(pool$workers[[1L]]$handle))

    # Concurrent exit before forced retire must succeed without error.
    mirai::daemons(0L, .compute = pool$profile)
    deadline <- proc.time()[["elapsed"]] + 5
    while (
        ps::ps_is_running(pool$workers[[1L]]$handle) &&
            proc.time()[["elapsed"]] < deadline
    ) {
        Sys.sleep(0.01)
    }
    expect_false(ps::ps_is_running(pool$workers[[1L]]$handle))
    expect_null(mirai_runtime__close_pool(pool, force = TRUE))
})

test_that("source__apply mid-flight reporter cancellation leaves zero orphaned workers", {
    skip_on_cran()
    withr::local_options(epwshiftr.mirai_workers = 2L)
    baseline_children <- vapply(
        ps::ps_children(ps::ps_handle()),
        ps::ps_pid,
        integer(1L)
    )

    marker_dir <- withr::local_tempdir()
    checks <- 0L
    reporter <- list(
        check_cancel = function() {
            checks <<- checks + 1L
            started_files <- list.files(marker_dir, pattern = "^started-")
            if (length(started_files) >= 1L) {
                stop("cancelled by reporter", call. = FALSE)
            }
            invisible(NULL)
        },
        heartbeat = function(...) invisible(NULL)
    )

    expect_error(
        source__apply(
            as.list(1:4),
            function(job) {
                writeLines(
                    as.character(Sys.getpid()),
                    file.path(marker_dir, paste0("started-", job))
                )
                Sys.sleep(20)
                job
            },
            function(job, value) NULL,
            reporter = reporter
        ),
        "cancelled by reporter"
    )

    worker_pids <- unique(as.integer(unlist(lapply(
        list.files(marker_dir, full.names = TRUE),
        readLines
    ))))
    expect_true(length(worker_pids) >= 1L)
    for (pid in worker_pids) {
        h <- tryCatch(ps::ps_handle(pid), error = function(e) NULL)
        if (!is.null(h)) {
            expect_false(ps::ps_is_running(h))
        }
    }

    after_children <- vapply(
        ps::ps_children(ps::ps_handle()),
        ps::ps_pid,
        integer(1L)
    )
    expect_length(setdiff(after_children, baseline_children), 0L)
})

test_that("mirai runtime survives 20x repeated start/timeout/cancel/stop cycles", {
    skip_on_cran()
    for (dispatcher in c(TRUE, FALSE)) {
        for (iteration in seq_len(20L)) {
            pool <- mirai_runtime__open_pool(
                n = 1L,
                dispatcher = dispatcher,
                prefix = "epwshiftr-stress",
                bootstrap = FALSE
            )
            if (isTRUE(dispatcher)) {
                job <- if (iteration %% 2L) {
                    mirai::mirai(
                        Sys.sleep(5),
                        .timeout = 25,
                        .compute = pool$profile
                    )
                } else {
                    task <- mirai::mirai(Sys.sleep(5), .compute = pool$profile)
                    mirai::stop_mirai(task)
                    task
                }
                expect_true(mirai::is_error_value(mirai::collect_mirai(job)))
            } else {
                mirai::mirai(Sys.sleep(5), .compute = pool$profile)
                Sys.sleep(0.02)
            }
            mirai_runtime__close_pool(pool, force = TRUE)
            expect_false(ps::ps_is_running(pool$workers[[1L]]$handle))
            expect_identical(
                mirai::status(.compute = pool$profile)$connections,
                0L
            )
            expect_identical(mirai::status(.compute = pool$profile)$daemons, 0L)
        }
    }
})

test_that("standalone-downloader and mirai-runtime remain mutually decoupled", {
    runtime_path <- testthat::test_path("../../R/mirai-runtime.R")
    downloader_path <- testthat::test_path("../../R/standalone-downloader.R")
    skip_if_not(file.exists(runtime_path) && file.exists(downloader_path))

    runtime_lines <- readLines(runtime_path, warn = FALSE)
    downloader_lines <- readLines(downloader_path, warn = FALSE)

    expect_false(any(grepl("downloader__", runtime_lines, fixed = TRUE)))
    expect_false(any(grepl("mirai_runtime__", downloader_lines, fixed = TRUE)))
})

# vim: fdm=marker :
