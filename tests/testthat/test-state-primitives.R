test_that("state__pid_alive handles current, exited, and invalid PIDs", {
    expect_true(state__pid_alive(Sys.getpid()))

    exited_pid <- suppressWarnings(as.integer(trimws(paste(
        system2(
            file.path(R.home("bin"), "Rscript"),
            c("--vanilla", "-e", shQuote("cat(Sys.getpid())")),
            stdout = TRUE,
            stderr = FALSE
        ),
        collapse = ""
    ))))
    expect_true(!is.na(exited_pid) && exited_pid > 0L)
    expect_false(state__pid_alive(exited_pid))

    expect_false(state__pid_alive(NA_integer_))
    expect_false(state__pid_alive(0L))
    expect_false(state__pid_alive(-1L))
    expect_false(state__pid_alive(NULL))
    expect_false(state__pid_alive(character()))

    for (edge in list(
        list(NULL),
        list(integer(0)),
        list(character()),
        list(),
        list(NA_integer_),
        list(list(NULL))
    )) {
        expect_false(state__pid_alive(edge))
        expect_false(state__pid_kill(edge))
    }

    expect_false(state__pid_kill(NULL))
    expect_false(state__pid_kill(NA_integer_))
    expect_false(state__pid_kill(0L))
    expect_false(state__pid_kill(-1L))
    expect_false(state__pid_kill(Sys.getpid()))
    expect_true(state__pid_alive(list(Sys.getpid())))
})

test_that("state__acquire_lock enforces contention, timeout, stale recovery, and safety guards", {
    root <- withr::local_tempdir()
    target <- file.path(root, "manifest")
    lock_dir <- state__lock_path(target)
    owner_path <- state__lock_metadata(lock_dir)

    # Active lock contention and clean release
    release <- state__acquire_lock(target, timeout = 0)
    expect_true(dir.exists(lock_dir))
    expect_error(
        state__acquire_lock(target, timeout = 0),
        "Manifest is locked by another process"
    )
    release()
    expect_false(dir.exists(lock_dir))

    # Timeout (> 0) waits on an alive child process without stealing its lock
    skip_if_not_installed("processx")
    child <- processx::process$new(
        file.path(R.home("bin"), "Rscript"),
        c("--vanilla", "-e", "Sys.sleep(5)"),
        cleanup = TRUE
    )
    on.exit(try(child$kill(), silent = TRUE), add = TRUE)
    dir.create(lock_dir, recursive = TRUE, showWarnings = FALSE)
    jsonlite::write_json(
        list(
            pid = child$get_pid(),
            hostname = unname(Sys.info()[["nodename"]]),
            token = "live-child-token",
            created_at = "2026-01-01T00:00:00Z"
        ),
        owner_path,
        auto_unbox = TRUE
    )
    expect_error(
        state__acquire_lock(target, timeout = 1L),
        "Manifest is locked by another process"
    )
    expect_identical(state__lock_owner(lock_dir)$token, "live-child-token")
    child$kill()
    child$wait(2000)

    # Stale-lock immediate recovery once owner PID has exited
    reclaimed <- state__acquire_lock(target, timeout = 0)
    expect_identical(state__lock_owner(lock_dir)$pid, Sys.getpid())
    expect_true(
        length(list.files(
            root,
            pattern = "^manifest\\.lock\\.orphan-",
            all.files = TRUE
        )) >=
            1L
    )
    reclaimed()
    expect_false(dir.exists(lock_dir))

    # Safety guards: foreign host, fractional PID, corrupt owner never allow takeover
    exited_pid <- as.integer(trimws(paste(
        system2(
            file.path(R.home("bin"), "Rscript"),
            c("--vanilla", "-e", shQuote("cat(Sys.getpid())")),
            stdout = TRUE,
            stderr = FALSE
        ),
        collapse = ""
    )))
    dir.create(lock_dir, recursive = TRUE, showWarnings = FALSE)
    on.exit(unlink(lock_dir, recursive = TRUE, force = TRUE), add = TRUE)

    jsonlite::write_json(
        list(
            pid = exited_pid,
            hostname = "foreign-host.invalid",
            token = "foreign-token"
        ),
        owner_path,
        auto_unbox = TRUE
    )
    expect_error(state__acquire_lock(target, timeout = 0), "locked")

    jsonlite::write_json(
        list(
            pid = exited_pid + 1e-8,
            hostname = unname(Sys.info()[["nodename"]]),
            token = "fractional-token"
        ),
        owner_path,
        auto_unbox = TRUE,
        digits = NA
    )
    expect_error(state__acquire_lock(target, timeout = 0), "locked")

    writeLines("{corrupt", owner_path)
    expect_error(state__acquire_lock(target, timeout = 0), "locked")

    unlink(lock_dir, recursive = TRUE, force = TRUE)

    # Release closure must never remove a newer owner's lock
    old_release <- state__acquire_lock(target, timeout = 0)
    jsonlite::write_json(
        list(
            pid = Sys.getpid(),
            hostname = unname(Sys.info()[["nodename"]]),
            token = "newer-token",
            created_at = "2026-01-01T00:00:01Z"
        ),
        owner_path,
        auto_unbox = TRUE
    )
    old_release()
    expect_true(dir.exists(lock_dir))
    expect_identical(state__lock_owner(lock_dir)$token, "newer-token")
    unlink(lock_dir, recursive = TRUE, force = TRUE)

    # state__with_lock releases on normal return and on error
    res <- state__with_lock(target, {
        expect_true(dir.exists(lock_dir))
        42L
    })
    expect_identical(res, 42L)
    expect_false(dir.exists(lock_dir))

    expect_error(
        state__with_lock(target, {
            expect_true(dir.exists(lock_dir))
            stop("boom")
        }),
        "boom"
    )
    expect_false(dir.exists(lock_dir))
})

test_that("state__write_json_atomic writes, falls back, and rolls back cleanly", {
    root <- withr::local_tempdir()
    path <- file.path(root, "nested", "payload.json")

    written <- state__write_json_atomic(
        list(version = 1L, status = "ok"),
        path,
        auto_unbox = TRUE
    )
    expect_identical(
        written,
        normalizePath(path, winslash = "/", mustWork = TRUE)
    )
    expect_identical(
        jsonlite::read_json(path, simplifyVector = TRUE),
        list(version = 1L, status = "ok")
    )

    # Write failure rollback leaves previous file intact and removes temp file
    local({
        local_mocked_bindings(
            write_json = function(x, file, ...) {
                writeLines('{"partial":', file)
                stop("simulated write failure")
            },
            .package = "jsonlite"
        )
        expect_error(
            state__write_json_atomic(
                list(version = 2L),
                path,
                auto_unbox = TRUE
            ),
            "simulated write failure"
        )
    })
    expect_identical(
        jsonlite::read_json(path, simplifyVector = TRUE)$version,
        1L
    )
    expect_identical(
        list.files(dirname(path), all.files = TRUE, no.. = TRUE),
        "payload.json"
    )

    # Rename failure with allow_copy = FALSE rolls back even if file.copy works
    local({
        local_mocked_bindings(
            file.rename = function(...) FALSE,
            .package = "base"
        )
        expect_error(
            state__write_json_atomic(
                list(version = 2L),
                path,
                auto_unbox = TRUE,
                allow_copy = FALSE,
                error_message = "Custom publish failure."
            ),
            "Custom publish failure"
        )
    })
    expect_identical(
        jsonlite::read_json(path, simplifyVector = TRUE)$version,
        1L
    )
    expect_identical(
        list.files(dirname(path), all.files = TRUE, no.. = TRUE),
        "payload.json"
    )

    # Rename + copy failure rollback
    local({
        local_mocked_bindings(
            file.rename = function(...) FALSE,
            file.copy = function(...) FALSE,
            .package = "base"
        )
        expect_error(
            state__write_json_atomic(
                list(version = 2L),
                path,
                auto_unbox = TRUE,
                allow_copy = TRUE,
                error_message = "Copy fallback also failed."
            ),
            "Copy fallback also failed"
        )
    })
    expect_identical(
        jsonlite::read_json(path, simplifyVector = TRUE)$version,
        1L
    )
    expect_identical(
        list.files(dirname(path), all.files = TRUE, no.. = TRUE),
        "payload.json"
    )

    # Rename failure with allow_copy = TRUE succeeds via copy fallback with no leaked temp files
    local({
        local_mocked_bindings(
            file.rename = function(...) FALSE,
            .package = "base"
        )
        state__write_json_atomic(
            list(version = 3L, status = "copied"),
            path,
            auto_unbox = TRUE,
            allow_copy = TRUE
        )
    })
    expect_identical(
        jsonlite::read_json(path, simplifyVector = TRUE),
        list(version = 3L, status = "copied")
    )
    expect_identical(
        list.files(dirname(path), all.files = TRUE, no.. = TRUE),
        "payload.json"
    )
})

test_that("state UTC clock, hashing, and scalar coercers behave consistently", {
    ts <- state__now_utc()
    expect_s3_class(ts, "POSIXct")
    expect_identical(attr(ts, "tzone"), "UTC")
    expect_length(ts, 1L)

    h1 <- state__hash("a", "b")
    h2 <- state__hash("ab")
    expect_match(h1, "^[0-9a-f]{64}$")
    expect_false(identical(h1, h2))
    expect_identical(state__hash(1L), state__hash("1"))
    expect_false(identical(
        state__hash_object(1L),
        state__hash_object(1.0)
    ))

    # state__chr1 preserves "" while state__nonempty_chr1 converts "" to default
    expect_identical(state__chr1(NULL), NA_character_)
    expect_identical(state__chr1(character()), NA_character_)
    expect_identical(state__chr1(list(character())), NA_character_)
    expect_identical(state__chr1(NA), NA_character_)
    expect_identical(state__chr1(""), "")
    expect_identical(state__chr1(c(10L, 20L)), "10")

    expect_null(state__nonempty_chr1(NULL))
    expect_null(state__nonempty_chr1(character()))
    expect_null(state__nonempty_chr1(list(character())))
    expect_null(state__nonempty_chr1(NA))
    expect_null(state__nonempty_chr1(""))
    expect_identical(state__nonempty_chr1("", default = "fallback"), "fallback")
    expect_identical(state__nonempty_chr1(c("ok", "next")), "ok")

    expect_identical(state__chr_nonempty(c("a", "", NA, "b")), c("a", "b"))
    expect_identical(state__chr(NULL), character())
    expect_null(state__chr(NULL, default = NULL))
    expect_identical(state__chr(c(1L, NA)), c("1", NA_character_))
    expect_identical(state__chr_vec(list("a", c("b", "c"))), c("a", "b", "c"))
    expect_false(state__flag(NULL))
    expect_false(state__flag(NA))
    expect_false(state__flag(list(NULL)))
    expect_false(state__flag(list(integer(0))))
    expect_false(state__flag(list(character())))
    expect_false(state__flag(list()))
    expect_false(state__flag(list(NA_integer_)))
    expect_false(state__flag(list(list(NULL))))
    expect_true(state__flag(TRUE))
    expect_true(state__flag(list(TRUE)))
    expect_identical(state__pluck(list(a = "x"), "a"), "x")
    expect_identical(state__pluck(list(a = "x"), "missing"), NA_character_)
    expect_identical(state__coalesce(NULL, "fallback"), "fallback")
    expect_identical(state__coalesce(character(), "fallback"), character())
})

test_that("state__fold_status enforces canonical precedence and aligns inspect and UI", {
    expect_identical(state__fold_status(NULL), "empty")
    expect_identical(state__fold_status(character()), "empty")
    expect_identical(state__fold_status(NULL, empty = "none"), "none")

    expect_identical(state__fold_status(NA_character_), "unavailable")
    expect_identical(
        state__fold_status(c(NA_character_, NA_character_)),
        "unavailable"
    )
    expect_identical(state__fold_status(""), "unavailable")
    expect_identical(state__fold_status("   "), "unavailable")
    expect_identical(
        state__fold_status(c("completed", NA_character_)),
        "unavailable"
    )
    expect_identical(
        state__fold_status(c("failed", NA_character_)),
        "unavailable"
    )
    expect_identical(state__fold_status(list(NULL)), "unavailable")
    expect_identical(
        state__fold_status(list("completed", NULL)),
        "unavailable"
    )
    expect_identical(
        state__fold_status(list("completed", character())),
        "unavailable"
    )
    expect_identical(
        state__fold_status(list("completed", "planned")),
        "planned"
    )

    expect_identical(state__fold_status("unknown_state"), "partial")
    expect_identical(
        state__fold_status(c("completed", "unknown_state")),
        "partial"
    )
    expect_identical(
        state__fold_status(c("failed", "unknown_state")),
        "failed"
    )

    # Homogeneous stage-only states remain intact; mixed stage states fold to partial
    expect_identical(state__fold_status("collected"), "collected")
    expect_identical(
        state__fold_status(c("collected", "collected")),
        "collected"
    )
    expect_identical(state__fold_status(c("collected", "extracted")), "partial")
    expect_identical(state__fold_status(c("completed", "collected")), "partial")
    expect_identical(state__fold_status(c("failed", "collected")), "failed")

    # Every canonical precedence status is idempotent
    for (st in STATE_STATUS_PRECEDENCE) {
        expect_identical(state__fold_status(st), st)
        expect_identical(state__fold_status(c(st, st)), st)
    }

    # Exhaustive 55-pair precedence matrix in both orders
    n <- length(STATE_STATUS_PRECEDENCE)
    for (i in seq_len(n - 1L)) {
        for (j in seq.int(i + 1L, n)) {
            higher <- STATE_STATUS_PRECEDENCE[[i]]
            lower <- STATE_STATUS_PRECEDENCE[[j]]
            expect_identical(state__fold_status(c(higher, lower)), higher)
            expect_identical(state__fold_status(c(lower, higher)), higher)
            expect_identical(shift_inspect__status(c(lower, higher)), higher)
        }
    }

    expect_identical(
        state__fold_status(c("completed", "stopping", "running", "queued")),
        "stopping"
    )
    expect_identical(
        state__fold_status(c("completed", "cancelled", "planned")),
        "planned"
    )
    expect_identical(
        state__fold_status(c("completed", "blocked", "unavailable")),
        "unavailable"
    )

    # UI markers must preserve waiting/queued semantics without turning blocked/unavailable/planned into running
    expect_identical(shift_ui_render__status_marker("waiting"), "completed")
    expect_identical(
        shift_ui_render__status_marker("queued", include_queued = FALSE),
        "running"
    )
    expect_identical(
        shift_ui_render__status_marker("queued", include_queued = TRUE),
        "queued"
    )
    expect_identical(shift_ui_render__status_marker("blocked"), "blocked")
    expect_identical(
        shift_ui_render__status_marker("unavailable"),
        "unavailable"
    )
    expect_identical(shift_ui_render__status_marker("planned"), "planned")
})

test_that("shared diagnostic helpers handle shift and morpher schemas, nested binding, and brace-safe aborts", {
    shift_empty <- state__diagnostics_empty(STATE_SHIFT_DIAGNOSTIC_SCHEMA)
    expect_identical(nrow(shift_empty), 0L)
    expect_named(shift_empty, STATE_SHIFT_DIAGNOSTIC_COLUMNS)
    expect_type(shift_empty$month, "character")

    morph_empty <- state__diagnostics_empty(STATE_MORPHER_DIAGNOSTIC_SCHEMA)
    expect_identical(nrow(morph_empty), 0L)
    expect_named(morph_empty, STATE_MORPHER_DIAGNOSTIC_COLUMNS)
    expect_type(morph_empty$month, "integer")

    # Normalize partial/reordered/extra columns
    partial_df <- data.frame(
        extra = "drop-me",
        month = "7",
        message = "check",
        stage = "morph",
        severity = "warning",
        code = "w1",
        stringsAsFactors = FALSE
    )
    norm_morph <- state__diagnostics_normalize(
        partial_df,
        STATE_MORPHER_DIAGNOSTIC_SCHEMA
    )
    expect_named(norm_morph, STATE_MORPHER_DIAGNOSTIC_COLUMNS)
    expect_identical(norm_morph$month, 7L)
    expect_identical(norm_morph$plan_id, NA_character_)

    norm_null <- state__diagnostics_normalize(
        NULL,
        STATE_MORPHER_DIAGNOSTIC_SCHEMA
    )
    expect_identical(nrow(norm_null), 0L)
    expect_type(norm_null$month, "integer")

    norm_zero <- state__diagnostics_normalize(
        data.frame(code = character(), stringsAsFactors = FALSE),
        STATE_MORPHER_DIAGNOSTIC_SCHEMA
    )
    expect_identical(nrow(norm_zero), 0L)
    expect_named(norm_zero, STATE_MORPHER_DIAGNOSTIC_COLUMNS)
    expect_type(norm_zero$month, "integer")

    # Scalar row construction safely coerces NULL/character(0)/""
    d_morph <- state__diagnostic(
        "morph",
        "warning",
        "c1",
        "warn",
        plan_id = character(),
        case_id = "",
        month = NULL,
        schema = STATE_MORPHER_DIAGNOSTIC_SCHEMA
    )
    expect_identical(d_morph$plan_id, NA_character_)
    expect_identical(d_morph$case_id, "")
    expect_identical(d_morph$month, NA_integer_)

    # Nested list binding preserves morpher integer month and promotes into shift schema
    d_morph_2 <- state__diagnostic(
        "morph",
        "error",
        "c2",
        "bad {braces} value",
        month = 3L,
        schema = STATE_MORPHER_DIAGNOSTIC_SCHEMA
    )
    bound_morph <- state__bind_diagnostics(
        NULL,
        morph_empty,
        list(d_morph, list(d_morph_2)),
        schema = STATE_MORPHER_DIAGNOSTIC_SCHEMA
    )
    expect_identical(nrow(bound_morph), 2L)
    expect_identical(bound_morph$month, c(NA_integer_, 3L))
    expect_false(state__diagnostics_has_errors(
        d_morph,
        schema = STATE_MORPHER_DIAGNOSTIC_SCHEMA
    ))
    expect_true(state__diagnostics_has_errors(
        bound_morph,
        schema = STATE_MORPHER_DIAGNOSTIC_SCHEMA
    ))

    promoted <- state__bind_diagnostics(
        d_morph_2,
        schema = STATE_SHIFT_DIAGNOSTIC_SCHEMA
    )
    expect_named(promoted, STATE_SHIFT_DIAGNOSTIC_COLUMNS)
    expect_identical(promoted$month, "3")
    expect_identical(promoted$query_id, NA_character_)

    # Abort is silent without errors and escapes cli braces when error rows exist
    expect_invisible(state__abort_diagnostics(
        d_morph,
        schema = STATE_MORPHER_DIAGNOSTIC_SCHEMA
    ))
    expect_error(
        state__abort_diagnostics(
            bound_morph,
            message = "Custom abort header.",
            schema = STATE_MORPHER_DIAGNOSTIC_SCHEMA,
            max_errors = 1L
        ),
        "bad \\{braces\\} value"
    )
    expect_error(
        state__abort_diagnostics(
            bound_morph,
            message = "Top {brace} abort.",
            schema = STATE_MORPHER_DIAGNOSTIC_SCHEMA
        ),
        "Top \\{brace\\} abort\\."
    )
})

# vim: fdm=marker :
