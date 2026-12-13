# Unified internal mirai worker-pool lifecycle runtime.
# Owns loopback TCP startup, worker process identity capture, optional package
# bootstrap, error normalization, and ps-backed process-tree teardown.
# R/standalone-downloader.R remains independently self-contained with zero
# references to or from this module.

# Extract a human-readable message from a miraiError or errorValue, returning
# "" when the collected result is a normal value.
# mirai_runtime__error_message {{{
mirai_runtime__error_message <- function(result) {
    if (inherits(result, "miraiError")) {
        message <- attr(result, "message", exact = TRUE)
        if (is.null(message) || !nzchar(message)) {
            message <- as.character(result)
        }
        return(message)
    }

    if (inherits(result, "errorValue")) {
        code <- unclass(result)[[1L]]
        return(sprintf("mirai worker returned error code %s", code))
    }

    ""
}
# }}}

# Return the integer/scalar mirai errorValue code, or NULL for non-errorValue
# results so callers can map timeout (5L) and cancellation (20L) distinctly.
# mirai_runtime__error_code {{{
mirai_runtime__error_code <- function(result) {
    if (inherits(result, "miraiError") || !inherits(result, "errorValue")) {
        return(NULL)
    }
    raw_value <- unclass(result)
    if (!length(raw_value)) {
        return(NULL)
    }
    raw_value[[1L]]
}
# }}}

# Collect a resolved mirai task and normalize worker/transport errors into an R
# simpleError condition so callers share one error-handling path.
# mirai_runtime__collect {{{
mirai_runtime__collect <- function(task) {
    value <- mirai::collect_mirai(task)
    message <- mirai_runtime__error_message(value)
    if (nzchar(message)) {
        return(simpleError(message))
    }
    value
}
# }}}

# Poll an unresolved mirai or mirai_map up to `timeout` seconds, collect it,
# and raise an error if the request timed out or returned a mirai failure.
# mirai_runtime__await {{{
mirai_runtime__await <- function(
    task,
    timeout = 30,
    timeout_message = "Mirai worker request timed out.",
    clock = NULL
) {
    checkmate::assert_number(timeout, lower = 0.01, finite = TRUE)
    checkmate::assert_string(timeout_message, min.chars = 1L)

    now_fn <- if (is.function(clock)) {
        clock
    } else {
        function() proc.time()[["elapsed"]]
    }
    deadline <- now_fn() + timeout
    while (mirai::unresolved(task)) {
        if (now_fn() > deadline) {
            stop(timeout_message, call. = FALSE)
        }
        Sys.sleep(0.01)
    }

    value <- mirai::collect_mirai(task)
    message <- mirai_runtime__error_message(value)
    if (nzchar(message)) {
        stop(message, call. = FALSE)
    }
    if (inherits(task, "mirai_map") && is.list(value)) {
        for (elem in value) {
            elem_message <- mirai_runtime__error_message(elem)
            if (nzchar(elem_message)) {
                stop(elem_message, call. = FALSE)
            }
        }
    }
    value
}
# }}}

# Build a unique mirai compute profile name scoped to the owning process.
# mirai_runtime__profile {{{
mirai_runtime__profile <- function(prefix = "epwshiftr", slot = NULL) {
    checkmate::assert_string(prefix, min.chars = 1L)
    base <- paste0(prefix, "-", Sys.getpid(), "-", basename(tempfile()))
    if (is.null(slot)) {
        return(base)
    }
    checkmate::assert_scalar(slot)
    paste0(base, "-", as.character(slot))
}
# }}}

# Return the single bound loopback TCP listener URL from a mirai status list,
# or NULL when `status$daemons` is absent, numeric, or not a single loopback URL.
# mirai_runtime__loopback_listener {{{
mirai_runtime__loopback_listener <- function(status) {
    daemons <- if (is.list(status)) status$daemons else NULL
    if (
        is.character(daemons) &&
            length(daemons) == 1L &&
            !is.na(daemons) &&
            grepl("^tcp://127\\.0\\.0\\.1:[0-9]+$", daemons)
    ) {
        return(daemons)
    }
    NULL
}
# }}}

# Format a human-readable listener label from a mirai status list for timeout
# diagnostics.
# mirai_runtime__listener_label {{{
mirai_runtime__listener_label <- function(status) {
    daemons <- if (is.list(status)) status$daemons else NULL
    if (
        is.character(daemons) &&
            length(daemons) >= 1L &&
            any(nzchar(daemons))
    ) {
        return(paste(daemons, collapse = ", "))
    }
    if (!is.null(daemons) && length(daemons) >= 1L) {
        return(paste(as.character(daemons), collapse = ", "))
    }
    "<unavailable>"
}
# }}}

# Find OS worker handles (excluding the current process) whose command line
# references the exact single loopback TCP listener URL `listener`.
# mirai_runtime__listener_workers {{{
mirai_runtime__listener_workers <- function(listener) {
    if (is.null(listener)) {
        return(list())
    }
    procs <- tryCatch(ps::ps(), error = function(e) NULL)
    if (
        !is.data.frame(procs) ||
            !nrow(procs) ||
            !"ps_handle" %in% names(procs)
    ) {
        return(list())
    }
    self_pid <- Sys.getpid()
    keep <- !is.na(procs$pid) & procs$pid != self_pid
    if ("name" %in% names(procs)) {
        keep <- keep &
            (is.na(procs$name) |
                grepl(
                    "^r(script)?([.]exe)?$",
                    as.character(procs$name),
                    ignore.case = TRUE
                ))
    }
    handles <- procs$ps_handle[keep]
    if (!length(handles)) {
        return(list())
    }
    pattern <- paste0(gsub(".", "\\.", listener, fixed = TRUE), "([^0-9]|$)")
    matched <- list()
    for (h in handles) {
        if (is.null(h)) {
            next
        }
        cmd <- tryCatch(
            ps::ps_cmdline(h),
            no_such_process = function(e) character(),
            zombie_process = function(e) character(),
            error = function(e) character()
        )
        if (length(cmd) && any(grepl(pattern, cmd))) {
            matched[[length(matched) + 1L]] <- h
        }
    }
    matched
}
# }}}

# Terminate any orphan local worker processes bound to `listener` and wait
# briefly for OS exit before retrying or returning from a failed startup.
# mirai_runtime__reap_listener_workers {{{
# Kill a process handle and its recursive descendant tree bottom-up, returning
# the flat list of tracked handles (children plus root) for exit confirmation.
# mirai_runtime__kill_handle_tree {{{
mirai_runtime__kill_handle_tree <- function(handle, safe = FALSE) {
    is_alive <- function(p) {
        if (isTRUE(safe)) {
            isTRUE(tryCatch(ps::ps_is_running(p), error = function(e) FALSE))
        } else {
            ps::ps_is_running(p)
        }
    }
    kill_one <- function(p) {
        if (isTRUE(safe)) {
            tryCatch(
                ps::ps_kill(p),
                no_such_process = function(e) NULL,
                zombie_process = function(e) NULL,
                error = function(e) NULL
            )
        } else {
            tryCatch(
                ps::ps_kill(p),
                no_such_process = function(e) NULL,
                zombie_process = function(e) NULL
            )
        }
    }
    children <- if (isTRUE(safe)) {
        tryCatch(
            ps::ps_children(handle, recursive = TRUE),
            no_such_process = function(e) list(),
            zombie_process = function(e) list(),
            error = function(e) list()
        )
    } else {
        tryCatch(
            ps::ps_children(handle, recursive = TRUE),
            no_such_process = function(e) list(),
            zombie_process = function(e) list()
        )
    }
    for (child in rev(children)) {
        if (is_alive(child)) {
            kill_one(child)
        }
    }
    if (is_alive(handle)) {
        kill_one(handle)
    }
    c(children, list(handle))
}
# }}}

mirai_runtime__reap_listener_workers <- function(
    listener,
    timeout = 2,
    clock = NULL
) {
    handles <- mirai_runtime__listener_workers(listener)
    if (!length(handles)) {
        return(invisible(0L))
    }
    now_fn <- if (is.function(clock)) {
        clock
    } else {
        function() proc.time()[["elapsed"]]
    }
    tracked_groups <- vector("list", length(handles))
    for (i in seq_along(handles)) {
        tracked_groups[[i]] <- mirai_runtime__kill_handle_tree(
            handles[[i]],
            safe = TRUE
        )
    }
    tracked <- unlist(tracked_groups, recursive = FALSE, use.names = FALSE)
    deadline <- now_fn() + timeout
    while (
        any(vapply(
            tracked,
            function(p) {
                isTRUE(tryCatch(ps::ps_is_running(p), error = function(e) {
                    FALSE
                }))
            },
            logical(1L)
        )) &&
            now_fn() < deadline
    ) {
        Sys.sleep(0.01)
    }
    invisible(length(handles))
}
# }}}

# Start an owned local mirai pool using loopback TCP transport and wait up to
# `timeout` seconds for all `n` workers to connect. Loopback TCP avoids the
# default local IPC transport implicated in macOS shutdown waits while keeping
# caller-requested worker count and dispatcher settings intact. When
# `timeout >= 15`, performs a bounded mid-budget reset and single retry if the
# first launch stalls before dialing, reaping any orphan listener-bound workers.
# mirai_runtime__start_pool {{{
mirai_runtime__start_pool <- function(
    n,
    dispatcher = TRUE,
    .compute,
    output = FALSE,
    timeout = 30,
    clock = NULL
) {
    checkmate::assert_count(n, positive = TRUE)
    checkmate::assert_flag(dispatcher)
    checkmate::assert_string(.compute, min.chars = 1L)
    checkmate::assert_flag(output)
    checkmate::assert_number(timeout, lower = 0.01, finite = TRUE)

    now_fn <- if (is.function(clock)) {
        clock
    } else {
        function() proc.time()[["elapsed"]]
    }

    started <- FALSE
    active_listener <- NULL
    on.exit(
        {
            if (!started) {
                listener <- active_listener
                if (is.null(listener)) {
                    status <- tryCatch(
                        mirai::status(.compute = .compute),
                        error = function(e) NULL
                    )
                    listener <- mirai_runtime__loopback_listener(status)
                }
                try(mirai::daemons(0L, .compute = .compute), silent = TRUE)
                if (!is.null(listener)) {
                    try(
                        mirai_runtime__reap_listener_workers(
                            listener,
                            clock = now_fn
                        ),
                        silent = TRUE
                    )
                }
            }
        },
        add = TRUE
    )

    overall_deadline <- now_fn() + timeout
    max_attempts <- if (timeout >= 15) 2L else 1L

    for (attempt in seq_len(max_attempts)) {
        active_listener <- NULL
        attempt_start <- now_fn()
        attempt_deadline <- if (attempt < max_attempts) {
            min(overall_deadline, attempt_start + min(15, timeout / 2))
        } else {
            overall_deadline
        }

        mirai::daemons(
            n,
            url = mirai::local_url(tcp = TRUE),
            dispatcher = dispatcher,
            output = output,
            .compute = .compute
        )
        # Explicit URLs configure a listener; launch_local() connects workers to
        # its actual bound port.
        mirai::launch_local(n, .compute = .compute)

        status <- NULL
        connections <- 0L
        repeat {
            status <- mirai::status(.compute = .compute)
            connections <- if (
                is.list(status) && !is.null(status$connections)
            ) {
                status$connections
            } else {
                0L
            }
            if (
                is.numeric(connections) &&
                    length(connections) == 1L &&
                    !is.na(connections) &&
                    connections >= n
            ) {
                started <- TRUE
                return(invisible(TRUE))
            }
            if (now_fn() >= attempt_deadline) {
                break
            }
            Sys.sleep(0.01)
        }

        loopback <- mirai_runtime__loopback_listener(status)
        active_listener <- loopback

        if (attempt < max_attempts && now_fn() < overall_deadline) {
            try(mirai::daemons(0L, .compute = .compute), silent = TRUE)
            if (!is.null(loopback)) {
                try(
                    mirai_runtime__reap_listener_workers(
                        loopback,
                        clock = now_fn
                    ),
                    silent = TRUE
                )
            }
            active_listener <- NULL
            next
        }

        listener_label <- mirai_runtime__listener_label(status)
        presence_desc <- if (is.null(loopback)) {
            "worker presence unavailable (no loopback listener URL)"
        } else {
            matched <- mirai_runtime__listener_workers(loopback)
            if (length(matched)) {
                pids <- vapply(
                    matched,
                    function(h) {
                        tryCatch(ps::ps_pid(h), error = function(e) NA_integer_)
                    },
                    integer(1L)
                )
                sprintf(
                    "%d worker(s) alive/slow (pid %s)",
                    length(matched),
                    paste(pids, collapse = ", ")
                )
            } else {
                "0 worker(s) alive for listener (exited before connecting)"
            }
        }
        lib_paths <- paste(.libPaths(), collapse = .Platform$path.sep)
        r_libs_user <- Sys.getenv("R_LIBS_USER", unset = "")

        stop(
            sprintf(
                paste0(
                    "Local mirai connection wait exceeded %.2f seconds ",
                    "for profile '%s' after %d attempt(s): expected %d worker(s), ",
                    "connected %d; listener=%s; %s; .libPaths=%s; R_LIBS_USER=%s."
                ),
                timeout,
                .compute,
                attempt,
                n,
                connections,
                listener_label,
                presence_desc,
                lib_paths,
                if (nzchar(r_libs_user)) r_libs_user else "<unset>"
            ),
            call. = FALSE
        )
    }

    invisible(TRUE)
}
# }}}

# Build deterministic single-threaded worker options for bootstrapped workers.
# Immediate transfer warnings ride in the serialized option list so static
# checks see no unevaluated worker globals.
# mirai_runtime__worker_settings {{{
mirai_runtime__worker_settings <- function(output = FALSE) {
    checkmate::assert_flag(output)
    settings <- shift_execution__options()
    settings$epwshiftr.ui.progress <- FALSE
    settings$epwshiftr.execution.workers <- 1L
    settings$epwshiftr.cmip6.workers <- 1L
    settings$epwshiftr.reanalysis.workers <- 1L
    if (isTRUE(output)) {
        settings$warn <- 1L
    }
    settings
}
# }}}

# Capture ps handles and process identities for all `n` workers in `profile`
# before any application work is dispatched. Each ps_handle is recorded in
# `pool$workers` (or local cleanup state) BEFORE ps_cmdline()/ps_ppid() so a
# real or mocked identity inspection failure still kills the spawned worker and
# drains its profile cleanly.
# mirai_runtime__capture_workers {{{
mirai_runtime__capture_workers <- function(
    profile,
    n = 1L,
    timeout = 30,
    clock = NULL,
    pool = NULL
) {
    checkmate::assert_string(profile, min.chars = 1L)
    checkmate::assert_count(n, positive = TRUE)
    checkmate::assert_number(timeout, lower = 0.01, finite = TRUE)

    pids <- mirai_runtime__await(
        mirai::everywhere(Sys.getpid(), .compute = profile),
        timeout = timeout,
        timeout_message = "Mirai worker identity capture timed out.",
        clock = clock
    )
    if (!is.list(pids)) {
        pids <- as.list(pids)
    }
    if (length(pids) != n) {
        stop(
            sprintf(
                "Expected %d mirai worker PID(s) for profile '%s', got %d.",
                n,
                profile,
                length(pids)
            ),
            call. = FALSE
        )
    }

    captured <- vector("list", n)
    ok <- FALSE
    on.exit(
        {
            if (!ok && is.null(pool)) {
                live <- Filter(Negate(is.null), captured)
                try(
                    mirai_runtime__retire_workers(
                        live,
                        profile,
                        force = TRUE,
                        clock = clock,
                        quiet = TRUE,
                        expected_n = n
                    ),
                    silent = TRUE
                )
            }
        },
        add = TRUE
    )

    seen_pids <- integer(n)
    # Pass 1: validate every returned PID and track every ps_handle before
    # querying cmdline/ppid so partial failures still kill all started workers.
    for (i in seq_len(n)) {
        pid <- pids[[i]]
        # Mirai errorValue objects can be positive integers; reject them first.
        msg <- mirai_runtime__error_message(pid)
        if (nzchar(msg)) {
            stop(msg, call. = FALSE)
        }
        checkmate::assert_count(pid, positive = TRUE)
        pid <- as.integer(pid)
        seen_pids[[i]] <- pid
        handle <- ps::ps_handle(pid)
        entry <- list(
            handle = handle,
            command = NULL,
            parent = NULL
        )
        captured[[i]] <- entry
        if (!is.null(pool)) {
            pool$workers[[i]] <- entry
        }
    }

    if (length(unique(seen_pids)) != n) {
        stop(
            sprintf(
                "Expected %d distinct mirai worker PID(s) for profile '%s', got %d.",
                n,
                profile,
                length(unique(seen_pids))
            ),
            call. = FALSE
        )
    }

    # Pass 2: record immutable command line and parent PID to guard forced kills
    # against OS PID reuse.
    for (i in seq_len(n)) {
        entry <- captured[[i]]
        entry$command <- ps::ps_cmdline(entry$handle)
        entry$parent <- ps::ps_ppid(entry$handle)
        captured[[i]] <- entry
        if (!is.null(pool)) {
            pool$workers[[i]] <- entry
        }
    }

    ok <- TRUE
    captured
}
# }}}

# Bootstrap worker library paths, epwshiftr namespace, options, and single
# data.table thread count across all connected daemons in `profile`.
# mirai_runtime__bootstrap_workers {{{
mirai_runtime__bootstrap_workers <- function(
    profile,
    libraries = shift_execution__library_paths(),
    settings = mirai_runtime__worker_settings(),
    timeout = 30,
    clock = NULL
) {
    checkmate::assert_string(profile, min.chars = 1L)
    checkmate::assert_character(libraries, any.missing = FALSE, min.len = 1L)
    checkmate::assert_list(settings, names = "named")
    checkmate::assert_number(timeout, lower = 0.01, finite = TRUE)

    ready <- mirai_runtime__await(
        mirai::everywhere(
            {
                .libPaths(libraries)
                loadNamespace("epwshiftr")
                options(settings)
                data.table::setDTthreads(1L)
                TRUE
            },
            .args = list(
                libraries = libraries,
                settings = settings
            ),
            .compute = profile
        ),
        timeout = timeout,
        timeout_message = "Mirai worker bootstrap timed out.",
        clock = clock
    )
    if (!is.list(ready)) {
        ready <- as.list(ready)
    }
    if (!length(ready) || !all(vapply(ready, isTRUE, logical(1L)))) {
        cli::cli_abort("Could not initialize the mirai workers.")
    }

    invisible(TRUE)
}
# }}}

# Terminate captured workers and close `profile` safely on macOS/all platforms.
# When `force = FALSE`, closes daemons gracefully and polls up to `timeout`s
# for OS exit, escalating to forced teardown only if any worker remains alive.
# Forced teardown verifies process identity (when captured), kills recursive
# child trees first, polls OS exit, and — when every expected worker was
# captured and killed via ps_kill — waits for mirai connections == 0L before
# closing daemons so an active dispatcher socket never blocks in native NNG.
# When worker capture is incomplete (or no tracked workers remained alive),
# daemons(0L) runs first so uncaptured workers are shut down instead of stalling.
# mirai_runtime__retire_workers {{{
mirai_runtime__retire_workers <- function(
    workers,
    profile,
    force = FALSE,
    timeout = 5,
    clock = NULL,
    quiet = FALSE,
    expected_n = NULL
) {
    checkmate::assert_flag(force)
    checkmate::assert_number(timeout, lower = 0.01, finite = TRUE)
    checkmate::assert_flag(quiet)
    if (!is.null(expected_n)) {
        checkmate::assert_count(expected_n, positive = TRUE)
    }

    now_fn <- if (is.function(clock)) {
        clock
    } else {
        function() proc.time()[["elapsed"]]
    }

    if (is.null(workers)) {
        workers <- list()
    }
    handles <- Filter(
        Negate(is.null),
        lapply(workers, function(w) w$handle)
    )
    complete <- length(handles) > 0L &&
        (is.null(expected_n) || length(handles) >= expected_n)

    if (!isTRUE(force)) {
        if (!is.null(profile) && nzchar(profile)) {
            if (isTRUE(quiet)) {
                try(mirai::daemons(0L, .compute = profile), silent = TRUE)
            } else {
                mirai::daemons(0L, .compute = profile)
            }
        }
        if (length(handles)) {
            deadline <- now_fn() + timeout
            while (
                any(vapply(handles, ps::ps_is_running, logical(1L))) &&
                    now_fn() < deadline
            ) {
                Sys.sleep(0.01)
            }
        }
        if (
            !length(handles) ||
                !any(vapply(handles, ps::ps_is_running, logical(1L)))
        ) {
            return(invisible(NULL))
        }
    }

    # Forced (or escalated) teardown: verify identity when available, kill
    # descendant process trees bottom-up, confirm OS exit, and observe
    # transport disconnect before closing the dispatcher socket.
    tracked_groups <- vector("list", length(workers))
    for (i in seq_along(workers)) {
        w <- workers[[i]]
        h <- w$handle
        if (is.null(h) || !ps::ps_is_running(h)) {
            next
        }
        if (!is.null(w$command) && !is.null(w$parent)) {
            alive <- TRUE
            cmd <- tryCatch(
                ps::ps_cmdline(h),
                no_such_process = function(e) {
                    alive <<- FALSE
                    NULL
                },
                zombie_process = function(e) {
                    alive <<- FALSE
                    NULL
                }
            )
            if (!alive) {
                next
            }
            ppid <- tryCatch(
                ps::ps_ppid(h),
                no_such_process = function(e) {
                    alive <<- FALSE
                    NULL
                },
                zombie_process = function(e) {
                    alive <<- FALSE
                    NULL
                }
            )
            if (!alive) {
                next
            }
            if (!identical(cmd, w$command) || !identical(ppid, w$parent)) {
                stop(
                    "Refusing to terminate worker handle whose process identity changed.",
                    call. = FALSE
                )
            }
        }
        tracked_groups[[i]] <- mirai_runtime__kill_handle_tree(h, safe = FALSE)
    }
    tracked <- unlist(tracked_groups, recursive = FALSE, use.names = FALSE)

    if (length(tracked)) {
        deadline <- now_fn() + timeout
        while (any(vapply(tracked, ps::ps_is_running, logical(1L)))) {
            if (now_fn() >= deadline) {
                if (!isTRUE(quiet)) {
                    if (!is.null(profile) && nzchar(profile)) {
                        try(
                            mirai::daemons(0L, .compute = profile),
                            silent = TRUE
                        )
                    }
                    stop("Owned mirai worker did not exit.", call. = FALSE)
                }
                break
            }
            Sys.sleep(0.01)
        }
    }

    if (!is.null(profile) && nzchar(profile)) {
        close_daemons <- function() {
            if (isTRUE(quiet)) {
                try(mirai::daemons(0L, .compute = profile), silent = TRUE)
            } else {
                mirai::daemons(0L, .compute = profile)
            }
        }
        wait_disconnect <- function() {
            deadline <- now_fn() + timeout
            while (isTRUE(mirai::status(.compute = profile)$connections > 0L)) {
                if (now_fn() >= deadline) {
                    if (!isTRUE(quiet)) {
                        try(
                            mirai::daemons(0L, .compute = profile),
                            silent = TRUE
                        )
                        stop(
                            "Owned mirai worker did not disconnect.",
                            call. = FALSE
                        )
                    }
                    break
                }
                Sys.sleep(0.01)
            }
        }

        if (complete && length(tracked) > 0L) {
            wait_disconnect()
            close_daemons()
        } else {
            # Uncaptured workers may still be connected (or all tracked workers
            # already exited), so close daemons first before draining status.
            close_daemons()
            wait_disconnect()
        }
    }

    invisible(NULL)
}
# }}}

# Open an owned mirai worker pool, capture worker process handles, and
# optionally bootstrap the epwshiftr package and options on each worker. Any
# failure during startup, capture, or bootstrap retires captured workers and
# closes the profile before propagating the error.
# mirai_runtime__open_pool {{{
mirai_runtime__open_pool <- function(
    n = 1L,
    dispatcher = TRUE,
    prefix = "epwshiftr",
    slot = NULL,
    bootstrap = TRUE,
    output = FALSE,
    libraries = NULL,
    settings = NULL,
    timeout = 30,
    clock = NULL
) {
    checkmate::assert_count(n, positive = TRUE)
    checkmate::assert_flag(dispatcher)
    checkmate::assert_string(prefix, min.chars = 1L)
    checkmate::assert_flag(bootstrap)
    checkmate::assert_flag(output)
    checkmate::assert_number(timeout, lower = 0.01, finite = TRUE)

    if (isTRUE(bootstrap)) {
        if (is.null(libraries)) {
            libraries <- shift_execution__library_paths()
        }
        if (is.null(settings)) {
            settings <- mirai_runtime__worker_settings(output = output)
        }
    }

    profile <- mirai_runtime__profile(prefix = prefix, slot = slot)
    pool <- new.env(parent = emptyenv())
    pool$profile <- profile
    pool$n <- as.integer(n)
    pool$dispatcher <- dispatcher
    pool$output <- output
    pool$workers <- list()
    pool$closed <- FALSE
    class(pool) <- "epwshiftr_mirai_pool"

    initialized <- FALSE
    on.exit(
        {
            if (!initialized) {
                try(
                    mirai_runtime__close_pool(
                        pool,
                        force = TRUE,
                        clock = clock,
                        quiet = TRUE
                    ),
                    silent = TRUE
                )
            }
        },
        add = TRUE
    )

    mirai_runtime__start_pool(
        n = n,
        dispatcher = dispatcher,
        .compute = profile,
        output = output,
        timeout = timeout,
        clock = clock
    )
    pool$workers <- mirai_runtime__capture_workers(
        profile = profile,
        n = n,
        timeout = timeout,
        clock = clock,
        pool = pool
    )
    if (isTRUE(bootstrap)) {
        mirai_runtime__bootstrap_workers(
            profile = profile,
            libraries = libraries,
            settings = settings,
            timeout = timeout,
            clock = clock
        )
    }

    initialized <- TRUE
    pool
}
# }}}

# Idempotently close an owned mirai runtime pool, retiring its worker handles
# and releasing its compute profile.
# mirai_runtime__close_pool {{{
mirai_runtime__close_pool <- function(
    pool,
    force = FALSE,
    timeout = 5,
    clock = NULL,
    quiet = FALSE
) {
    if (is.null(pool) || isTRUE(pool$closed)) {
        return(invisible(NULL))
    }

    mirai_runtime__retire_workers(
        workers = pool$workers,
        profile = pool$profile,
        force = force,
        timeout = timeout,
        clock = clock,
        quiet = quiet,
        expected_n = pool$n
    )
    pool$closed <- TRUE
    invisible(NULL)
}
# }}}

# Return integer OS process IDs for the workers captured in `pool`.
# mirai_runtime__pool_pids {{{
mirai_runtime__pool_pids <- function(pool) {
    if (is.null(pool) || !length(pool$workers)) {
        return(integer())
    }
    vapply(pool$workers, function(w) ps::ps_pid(w$handle), integer(1L))
}
# }}}

# vim: fdm=marker :
