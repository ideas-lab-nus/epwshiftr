test_that("shift_run_store__live_snapshot_write scopes single and multi-member outputs to owning run", {
    tmp <- withr::local_tempdir()
    store <- EsgStore$new(tmp)
    on.exit(try(store$close(), silent = TRUE), add = TRUE)
    now <- state__now_utc()
    dir_a <- normalizePath(
        file.path(tmp, "out-a"),
        winslash = "/",
        mustWork = FALSE
    )
    dir_b <- normalizePath(
        file.path(tmp, "out-b"),
        winslash = "/",
        mustWork = FALSE
    )
    exp_a <- file.path(dir_a, "a.epw")
    exp_b <- file.path(dir_b, "b.epw")

    store__replace_rows(
        store,
        "shift_run",
        data.frame(
            run_id = c("run-a", "run-b"),
            task = c("future_epw", "future_epw"),
            status = c("completed", "completed"),
            morph_id = c("m-snap", "m-snap"),
            output_dir = c(dir_a, dir_b),
            started_at = c(now, now),
            stringsAsFactors = FALSE
        ),
        "run_id"
    )
    store__replace_rows(
        store,
        "shift_run_case",
        data.frame(
            run_case_id = c("rc-a", "rc-b"),
            run_id = c("run-a", "run-b"),
            case_id = c("c1", "c1"),
            source_id = c("EC-Earth3", "EC-Earth3"),
            experiment_id = c("ssp585", "ssp585"),
            variant_label = c("r1i1p1f1", "r1i1p1f1"),
            grid_label = c("gr", "gr"),
            period = c("2060s", "2060s"),
            required = c(TRUE, TRUE),
            status = c("completed", "completed"),
            output_id = c("out-a", "out-b"),
            export_path = c(exp_a, exp_b),
            stringsAsFactors = FALSE
        ),
        "run_case_id"
    )
    store__replace_rows(
        store,
        "epw_output",
        data.frame(
            output_id = c("out-a", "out-b"),
            morph_id = c("m-snap", "m-snap"),
            case_id = c("c1", "c1"),
            result_id = c("r1", "r1"),
            artifact_id = c(NA_character_, NA_character_),
            path = c(NA_character_, NA_character_),
            source_id = c("EC-Earth3", "EC-Earth3"),
            experiment_id = c("ssp585", "ssp585"),
            variant_label = c("r1i1p1f1", "r1i1p1f1"),
            period = c("2060s", "2060s"),
            output_type = c("representative_year", "representative_year"),
            member_count = c(1L, 1L),
            storage_state = c("external", "external"),
            export_path = c(exp_a, exp_b),
            created_at = c(now, now),
            stringsAsFactors = FALSE
        ),
        "output_id"
    )

    snap <- shift_run_store__live_snapshot_write(store, "run-a")
    expect_identical(snap$outputs$output_id, "out-a")
    expect_identical(snap$outputs$export_path, exp_a)

    # Multi-member internal dual-copy runs sharing a morph_id recompute
    # per-member export_path under the owning run's output_dir and layout.
    spec_nested <- jsonlite::toJSON(
        list(control = list(output_layout = "nested")),
        auto_unbox = TRUE
    )
    spec_flat <- jsonlite::toJSON(
        list(control = list(output_layout = "flat")),
        auto_unbox = TRUE
    )
    store__replace_rows(
        store,
        "shift_run",
        data.frame(
            run_id = c("run-m-a", "run-m-b"),
            task = c("future_epw", "future_epw"),
            status = c("completed", "completed"),
            morph_id = c("m-dual", "m-dual"),
            output_dir = c(dir_a, dir_b),
            spec_json = c(spec_nested, spec_flat),
            started_at = c(now, now),
            stringsAsFactors = FALSE
        ),
        "run_id"
    )
    store__replace_rows(
        store,
        "shift_run_case",
        data.frame(
            run_case_id = c("rc-ma", "rc-mb"),
            run_id = c("run-m-a", "run-m-b"),
            case_id = c("c1", "c1"),
            source_id = c("EC-Earth3", "EC-Earth3"),
            experiment_id = c("ssp585", "ssp585"),
            variant_label = c("r1i1p1f1", "r1i1p1f1"),
            grid_label = c("gr", "gr"),
            period = c("2050s", "2050s"),
            required = c(TRUE, TRUE),
            status = c("completed", "completed"),
            output_id = c("om-1", "om-1"),
            export_path = c(
                file.path(
                    dir_a,
                    "EC-Earth3/ssp585/r1i1p1f1/2050s/seq1/2050/y2050.epw"
                ),
                file.path(dir_b, "y2050.epw")
            ),
            stringsAsFactors = FALSE
        ),
        "run_case_id"
    )
    store__replace_rows(
        store,
        "epw_output",
        data.frame(
            output_id = c("om-1", "om-2"),
            morph_id = c("m-dual", "m-dual"),
            case_id = c("c1", "c1"),
            result_id = c("r1", "r2"),
            artifact_id = c("a1", "a2"),
            path = c(
                "outputs/future-epw/EC-Earth3/ssp585/r1i1p1f1/2050s/seq1/2050/y2050.epw",
                "outputs/future-epw/EC-Earth3/ssp585/r1i1p1f1/2050s/seq1/2051/y2051.epw"
            ),
            source_id = c("EC-Earth3", "EC-Earth3"),
            experiment_id = c("ssp585", "ssp585"),
            variant_label = c("r1i1p1f1", "r1i1p1f1"),
            period = c("2050s", "2050s"),
            output_type = c("annual_sequence", "annual_sequence"),
            sequence_id = c("seq1", "seq1"),
            weather_year = c(2050L, 2051L),
            member_count = c(2L, 2L),
            storage_state = c("internal", "internal"),
            export_path = c(
                file.path(dir_b, "y2050.epw"),
                file.path(dir_b, "y2051.epw")
            ),
            created_at = c(now, now),
            stringsAsFactors = FALSE
        ),
        "output_id"
    )

    snap_multi <- shift_run_store__live_snapshot_write(store, "run-m-a")
    expect_identical(snap_multi$outputs$output_id, c("om-1", "om-2"))
    expect_true(all(startsWith(
        snap_multi$outputs$export_path,
        paste0(dir_a, "/")
    )))
    expect_true(all(grepl(
        "2050/y2050\\.epw|2051/y2051\\.epw",
        snap_multi$outputs$export_path
    )))
})

test_that("shift_run_store__retry_locked retries only manifest lock errors until timeout", {
    now_clock <- as.POSIXct("2026-01-01 00:00:00", tz = "UTC")
    attempts <- 0L
    res <- shift_run_store__retry_locked(
        function() {
            attempts <<- attempts + 1L
            if (attempts < 3L) {
                stop(simpleError(
                    'Could not set lock on file "manifest.duckdb"'
                ))
            }
            "connected"
        },
        timeout = 2,
        interval = 0.1,
        now_fn = function() now_clock,
        sleep_fn = function(sec) now_clock <<- now_clock + sec
    )
    expect_identical(res, "connected")
    expect_identical(attempts, 3L)

    non_lock <- 0L
    expect_error(
        shift_run_store__retry_locked(
            function() {
                non_lock <<- non_lock + 1L
                stop(simpleError("corrupt database header"))
            },
            timeout = 2,
            interval = 0.1,
            now_fn = function() now_clock,
            sleep_fn = function(sec) now_clock <<- now_clock + sec
        ),
        "corrupt database header"
    )
    expect_identical(non_lock, 1L)

    timeout_attempts <- 0L
    expect_error(
        shift_run_store__retry_locked(
            function() {
                timeout_attempts <<- timeout_attempts + 1L
                stop(simpleError(
                    'Could not set lock on file "manifest.duckdb"'
                ))
            },
            timeout = 0.25,
            interval = 0.1,
            now_fn = function() now_clock,
            sleep_fn = function(sec) now_clock <<- now_clock + sec
        ),
        "Could not set lock"
    )
    expect_identical(timeout_attempts, 4L)
})

# vim: fdm=marker :
