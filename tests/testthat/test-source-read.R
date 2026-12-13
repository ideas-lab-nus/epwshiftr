# Keep source-pool tests independent of machine defaults and global daemons.
test_that("source workers overlap tasks and collect in the owning process", {
    withr::local_options(epwshiftr.execution.workers = 2L)
    owner <- Sys.getpid()
    result <- vector("list", 3L)
    source__apply(
        as.list(1:3),
        function(job) {
            start <- as.numeric(Sys.time())
            Sys.sleep(0.15)
            list(
                pid = Sys.getpid(),
                start = start,
                stop = as.numeric(Sys.time())
            )
        },
        function(job, value) {
            expect_identical(Sys.getpid(), owner)
            result[[job]] <<- value
        }
    )
    expect_length(unique(vapply(result, `[[`, integer(1L), "pid")), 2L)
    expect_true(all(vapply(result, `[[`, integer(1L), "pid") != owner))
    expect_lt(
        max(result[[1L]]$start, result[[2L]]$start),
        min(result[[1L]]$stop, result[[2L]]$stop)
    )
    withr::local_options(epwshiftr.execution.workers = 0L)
    expect_error(
        source__apply(list(1), identity, function(...) NULL),
        "positive|>=|greater"
    )
})

test_that("fatal source failures drain active work without dispatching more", {
    withr::local_options(epwshiftr.execution.workers = 2L)
    paths <- file.path(
        tempdir(),
        paste0("source-pool-", Sys.getpid(), "-", 1:3)
    )
    on.exit(unlink(paths), add = TRUE)
    jobs <- Map(
        function(index, path) list(index = index, path = path),
        1:3,
        paths
    )
    expect_error(
        source__apply(
            jobs,
            function(job) {
                if (job$index == 1L) {
                    stop("source failed")
                }
                Sys.sleep(0.1)
                file.create(job$path)
            },
            function(job, value) NULL
        ),
        "source failed"
    )
    expect_true(file.exists(paths[[2L]]))
    expect_false(file.exists(paths[[3L]]))
    # A separate pool must still be usable after failure cleanup.
    value <- NULL
    source__apply(list(1), identity, function(job, result) value <<- result)
    expect_identical(value, 1)
})

test_that("native worker payloads preserve actual CF bounds and site results", {
    skip_on_cran()
    withr::local_options(
        epwshiftr.execution.workers = 2L,
        epwshiftr.cache.mode = FALSE
    )
    paths <- c(tempfile(fileext = ".nc"), tempfile(fileext = ".nc"))
    on.exit(unlink(paths), add = TRUE)
    jobs <- lapply(seq_along(paths), function(index) {
        path <- paths[[index]]
        write_local_cmip6_netcdf_fixture(path, 2060L, calendar = "360_day")
        list(
            indices = index,
            file = data.table::data.table(
                file_key = basename(path),
                filename = basename(path),
                url_opendap = path,
                variable_id = "tas",
                experiment_id = "ssp245"
            ),
            plans = data.table::data.table(
                variable_id = "tas",
                lon = c(103.98, -106),
                lat = c(1.37, 41),
                method = "nearest",
                time_start = as.POSIXct("2060-01-02", tz = "UTC"),
                time_stop = as.POSIXct("2060-01-03 23:59:59", tz = "UTC")
            )
        )
    })
    # Read the tiny native files directly, independently of the extraction and
    # worker implementations. This catches errors shared by serial and parallel
    # paths; the fixture's two requested sites resolve to cells (2, 1) and (4, 3).
    native <- lapply(paths, function(path) {
        nc <- RNetCDF::open.nc(path)
        on.exit(RNetCDF::close.nc(nc))
        list(
            values = RNetCDF::var.get.nc(nc, "tas"),
            time = RNetCDF::var.get.nc(nc, "time"),
            bounds = RNetCDF::var.get.nc(nc, "time_bnds"),
            units = RNetCDF::att.get.nc(nc, "tas", "units")
        )
    })
    expected <- lapply(jobs, store__read_task)
    actual <- vector("list", 2L)
    source__apply(jobs, store__read_task, function(job, value) {
        actual[[job$indices]] <<- value
    })
    for (index in seq_along(jobs)) {
        for (site in 1:2) {
            expect_equal(
                actual[[index]]$results[[site]]$payload,
                expected[[index]]$results[[site]]$payload,
                tolerance = 0
            )
            expect_identical(
                unique(
                    actual[[index]]$results[[site]]$payload$data$cf_calendar
                ),
                "360_day"
            )
            payload <- actual[[index]]$results[[site]]$payload
            source <- native[[index]]
            lon_index <- c(2L, 4L)[[site]]
            lat_index <- c(1L, 3L)[[site]]
            expect_equal(
                payload$data$value,
                source$values[lon_index, lat_index, 2:3],
                tolerance = 0
            )
            expect_identical(unique(payload$data$units), source$units)
            expect_identical(payload$data$cf_day, 2:3)
            expect_equal(payload$grid_sources$grid_lon, c(104, 254)[[site]])
            expect_equal(payload$grid_sources$grid_lat, c(1, 41)[[site]])
            origin <- as.POSIXct("2060-01-01", tz = "UTC")
            expect_equal(
                payload$data$time,
                origin + as.numeric(source$time[2:3]) * 86400
            )
            expect_equal(
                payload$data$time_bound_start,
                origin + source$bounds[1L, 2:3] * 86400
            )
            expect_equal(
                payload$data$time_bound_end,
                origin + source$bounds[2L, 2:3] * 86400
            )
        }
    }
    # Cache references cross the process boundary; a later offline read must
    # succeed even after the native sources have been removed.
    cache <- tempfile("source-cache-")
    withr::local_options(
        epwshiftr.cache.mode = TRUE,
        epwshiftr.dir.cache = cache
    )
    on.exit(unlink(cache, recursive = TRUE), add = TRUE)
    # HTTP recovery can read valid native data yet fail to publish the cache.
    # Reuse these files to retain both causes and release the recovered handle.
    local({
        job <- jobs[[1L]]
        job$file <- data.table::copy(job$file)
        invalid <- withr::local_tempfile(fileext = ".nc")
        writeBin(charToRaw("invalid NetCDF"), invalid)
        data.table::set(job$file, j = "url_opendap", value = invalid)
        job$http <- list(manifest = tempfile())
        open_dataset <- store__open_dataset
        opened <- NULL
        local_mocked_bindings(
            store__pool_http_download = function(job) list(path = paths[[1L]]),
            store__extract_cache_write = function(...) {
                stop("cache write failed")
            },
            store__open_dataset = function(target, service) {
                opened <<- open_dataset(target, service)
                opened
            }
        )
        errors <- vapply(
            store__read_task(job)$results,
            conditionMessage,
            character(1L)
        )
        expect_true(all(grepl("OPeNDAP open failed", errors, fixed = TRUE)))
        expect_true(all(grepl("cache write failed", errors, fixed = TRUE)))
        expect_false(opened$dataset$is_open)
    })
    source__apply(jobs, store__read_task, function(job, value) {
        for (site in seq_along(value$results)) {
            resolved <- value$results[[site]]
            expect_null(resolved$payload)
            expect_equal(
                store__extract_cache_read(resolved$cache_path),
                expected[[job$indices]]$results[[site]]$payload,
                tolerance = 0
            )
        }
    })
    unlink(paths)
    withr::local_options(epwshiftr.cache.mode = "offline")
    source__apply(jobs, store__read_task, function(job, value) {
        expect_true(all(vapply(
            value$results,
            function(x) isTRUE(x$cache_reused),
            logical(1L)
        )))
    })
})


# A one-file interactive workflow must retain cancellation and heartbeat polling.
test_that("a single visible source read leaves the reporter responsive", {
    withr::local_options(epwshiftr.execution.workers = 1L)
    owner <- Sys.getpid()
    heartbeats <- 0L
    pid <- NULL
    reporter <- list(
        check_cancel = function() invisible(NULL),
        heartbeat = function(...) heartbeats <<- heartbeats + 1L
    )
    source__apply(
        list(1L),
        function(job) {
            Sys.sleep(0.1)
            Sys.getpid()
        },
        function(job, value) pid <<- value,
        reporter = reporter
    )
    expect_false(identical(pid, owner))
    expect_gt(heartbeats, 0L)
})

# A persistence error belongs to the owning process, but must not destroy the
# other reader's already started work or dispatch an additional source.
test_that("collector failures drain readers and stop dispatching", {
    withr::local_options(epwshiftr.execution.workers = 2L)
    root <- withr::local_tempdir()
    jobs <- lapply(1:3, function(index) list(index = index, root = root))
    expect_error(
        source__apply(
            jobs,
            function(job) {
                if (job$index == 1L) {
                    deadline <- Sys.time() + 10
                    while (
                        !file.exists(file.path(job$root, "started-2")) &&
                            Sys.time() < deadline
                    ) {
                        Sys.sleep(0.01)
                    }
                }
                file.create(file.path(job$root, paste0("started-", job$index)))
                if (job$index == 2L) {
                    Sys.sleep(0.3)
                }
                file.create(file.path(job$root, paste0("done-", job$index)))
            },
            function(job, result) {
                stop("persist conflict")
            }
        ),
        "persist conflict"
    )
    expect_true(file.exists(file.path(root, "done-2")))
    expect_false(file.exists(file.path(root, "started-3")))
})

test_that("file isolation callbacks allow independent sources to finish", {
    for (workers in c(1L, 2L)) {
        withr::local_options(epwshiftr.execution.workers = workers)
        done <- integer()
        failed <- integer()
        source__apply(
            as.list(1:3),
            function(job) {
                if (job == 1L) {
                    stop("unavailable source")
                }
                job
            },
            function(job, value) done <<- c(done, job),
            on_error = function(job, error) failed <<- c(failed, job)
        )
        expect_setequal(done, 2:3)
        expect_identical(failed, 1L)
    }
})

test_that("store__read_source reuses one source-scoped async pool and closes cleanly on close or error", {
    skip_on_cran()
    withr::local_options(epwshiftr.cache.mode = FALSE)
    path <- withr::local_tempfile(fileext = ".nc")
    write_local_cmip6_netcdf_fixture(path, 2060L, calendar = "360_day")

    file_row <- data.table::data.table(
        file_key = basename(path),
        filename = basename(path),
        url_opendap = path,
        variable_id = "tas",
        experiment_id = "ssp245"
    )
    plans <- data.table::data.table(
        variable_id = c("tas", "tas"),
        lon = c(103.98, -106),
        lat = c(1.37, 41),
        method = c("nearest", "nearest"),
        time_start = as.POSIXct(
            c("2060-01-02 00:00:00", "2060-01-03 00:00:00"),
            tz = "UTC"
        ),
        time_stop = as.POSIXct(
            c("2060-01-03 23:59:59", "2060-01-04 23:59:59"),
            tz = "UTC"
        )
    )

    make_reporter <- function() {
        env <- new.env(parent = emptyenv())
        env$heartbeats <- 0L
        env$notices <- list()
        list(
            heartbeat = function(...) {
                env$heartbeats <- env$heartbeats + 1L
                invisible(TRUE)
            },
            notice = function(message, outcome = NULL, details = NULL) {
                env$notices[[length(env$notices) + 1L]] <- list(
                    message = message,
                    outcome = outcome,
                    details = details
                )
                invisible(TRUE)
            },
            state = env
        )
    }

    # Synchronous reference payloads for both plans.
    sync_source <- new.env(parent = emptyenv())
    sync_source$target <- path
    sync_source$service <- "OPeNDAP"
    sync_ds <- EsgDataset$new(path)
    sync_ds$open()
    sync_source$opened <- list(
        dataset = sync_ds,
        target = path,
        access_method = "OPeNDAP"
    )
    on.exit(source__close_opened(sync_source), add = TRUE)
    expected_1 <- store__read_source(
        plans[1L],
        file_row,
        sync_source,
        reporter = NULL
    )
    expected_2 <- store__read_source(
        plans[2L],
        file_row,
        sync_source,
        reporter = NULL
    )
    source__close_opened(sync_source)

    # Async multi-plan OPeNDAP read with reporter: lazy-open ONE pool, reuse
    # across plans with 1 worker open.nc, and close cleanly on source__close_opened().
    trace_log <- withr::local_tempfile(fileext = ".log")
    log_norm <- normalizePath(trace_log, winslash = "/", mustWork = FALSE)
    pool_opens <- 0L
    opened_pools <- list()
    original_open <- mirai_runtime__open_pool

    source <- new.env(parent = emptyenv())
    source$target <- path
    source$service <- "OPeNDAP"
    ds <- EsgDataset$new(path)
    ds$open()
    source$opened <- list(
        dataset = ds,
        target = path,
        access_method = "OPeNDAP"
    )
    on.exit(source__close_opened(source), add = TRUE)
    reporter <- make_reporter()

    testthat::with_mocked_bindings(
        {
            res_1 <- store__read_source(
                plans[1L],
                file_row,
                source,
                reporter = reporter
            )
            expect_identical(pool_opens, 1L)
            expect_false(isTRUE(opened_pools[[1L]]$closed))
            expect_null(res_1$opened$dataset)

            res_2 <- store__read_source(
                plans[2L],
                file_row,
                source,
                reporter = reporter
            )
            expect_identical(pool_opens, 1L)
            expect_false(isTRUE(opened_pools[[1L]]$closed))
            expect_equal(res_1$payload, expected_1$payload, tolerance = 0)
            expect_equal(res_2$payload, expected_2$payload, tolerance = 0)
        },
        mirai_runtime__open_pool = function(...) {
            pool_opens <<- pool_opens + 1L
            pool <- original_open(...)
            opened_pools[[length(opened_pools) + 1L]] <<- pool
            mirai_runtime__await(
                mirai::everywhere(
                    {
                        loadNamespace("RNetCDF")
                        open_tracer <- bquote({
                            cat(
                                paste0(
                                    "open\t",
                                    normalizePath(
                                        con,
                                        winslash = "/",
                                        mustWork = FALSE
                                    ),
                                    "\n"
                                ),
                                file = .(log_norm),
                                append = TRUE
                            )
                        })
                        close_tracer <- bquote({
                            cat("close\n", file = .(log_norm), append = TRUE)
                        })
                        suppressMessages(base::trace(
                            RNetCDF::open.nc,
                            tracer = open_tracer,
                            print = FALSE
                        ))
                        suppressMessages(base::trace(
                            RNetCDF::close.nc,
                            tracer = close_tracer,
                            print = FALSE
                        ))
                        TRUE
                    },
                    log_norm = log_norm,
                    .compute = pool$profile
                ),
                timeout = 60
            )
            pool
        }
    )

    source__close_opened(source)
    expect_true(isTRUE(opened_pools[[1L]]$closed))
    expect_false(ps::ps_is_running(opened_pools[[1L]]$workers[[1L]]$handle))
    lines <- readLines(trace_log, warn = FALSE)
    expect_identical(
        sub("^open\t", "", lines[startsWith(lines, "open\t")]),
        normalizePath(path, winslash = "/", mustWork = FALSE)
    )
    expect_identical(sum(lines == "close"), 1L)

    # Error during read releases the owned pool immediately before ds$close().
    err_ds <- EsgDataset$new(path)
    err_ds$open()
    on.exit(err_ds$close(), add = TRUE)
    err_opened <- list(
        dataset = err_ds,
        target = path,
        access_method = "OPeNDAP"
    )
    err_pools <- list()
    bad_plan <- data.table::copy(plans[1L])
    data.table::set(bad_plan, j = "variable_id", value = "missing_var")
    testthat::with_mocked_bindings(
        {
            expect_error(
                store__read_extract_dataset(
                    err_ds,
                    bad_plan,
                    file_row,
                    err_opened,
                    reporter = reporter
                ),
                class = "epwshiftr_store_access_error"
            )
        },
        mirai_runtime__open_pool = function(...) {
            pool <- original_open(...)
            err_pools[[length(err_pools) + 1L]] <<- pool
            pool
        }
    )
    expect_length(err_pools, 1L)
    expect_true(isTRUE(err_pools[[1L]]$closed))
    expect_false(ps::ps_is_running(err_pools[[1L]]$workers[[1L]]$handle))
    err_ds$close()

    # Worker launch failure falls back cleanly to synchronous OPeNDAP read.
    fb_ds <- EsgDataset$new(path)
    fb_ds$open()
    on.exit(fb_ds$close(), add = TRUE)
    fb_opened <- list(
        dataset = fb_ds,
        target = path,
        access_method = "OPeNDAP"
    )
    fb_reporter <- make_reporter()
    testthat::with_mocked_bindings(
        {
            fb_payload <- store__read_extract_dataset(
                fb_ds,
                plans[1L],
                file_row,
                fb_opened,
                reporter = fb_reporter
            )
            expect_equal(
                fb_payload,
                expected_1$payload[names(fb_payload)],
                tolerance = 0
            )
        },
        mirai_runtime__open_pool = function(...) {
            stop("worker launch blocked", call. = FALSE)
        }
    )
    expect_length(fb_reporter$state$notices, 1L)
    expect_identical(fb_reporter$state$notices[[1L]]$outcome, "fallback")
    fb_ds$close()
})

# vim: fdm=marker :
