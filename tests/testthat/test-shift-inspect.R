# Plan against shared local catalogs; no live ESGF request is needed.
test_local_dependencies(list(
    availability = test_cmip6_availability,
    shift_resolve__cmip6_period_coverage = test_cmip6_period_coverage
))

test_that("catalog reads distinguish empty results from a closed Store", {
    store <- EsgStore$new(tempfile("inspection-store-"))
    on.exit(store$close(), add = TRUE)
    expect_equal(nrow(shift_inspect__file_catalog(store, "absent")), 0L)

    store$close()
    expect_error(shift_inspect__file_catalog(store, "absent"), "closed")
})

test_that("artifact row reader preserves order, metadata, and global limits", {
    root <- tempfile("shift-artifact-reader-")
    dir.create(root)
    paths <- file.path(root, paste0("part-", 1:3, ".data"))
    expect_true(all(file.create(paths)))
    on.exit(unlink(root, recursive = TRUE), add = TRUE)

    records <- data.frame(
        relative_path = basename(paths),
        artifact_label = c("first", "second", "third"),
        check.names = FALSE
    )
    reader <- function(path, limit, columns) {
        rows <- data.table::data.table(value = c(1L, 2L))
        if (!is.infinite(limit)) {
            rows <- utils::head(rows, limit)
        }
        rows
    }

    out <- shift_inspect__read_artifact_rows(
        store = list(path = root),
        records = records,
        n = 3L,
        columns = c("artifact_label", "value"),
        path_column = "relative_path",
        reader = reader,
        metadata = function(records, i) {
            list(artifact_label = records$artifact_label[[i]])
        },
        missing = c(
            "Fixture artifact is missing.",
            "x" = "{.path {path}}"
        ),
        stage = "fixture"
    )

    expect_named(out, c("artifact_label", "value"))
    expect_identical(out$artifact_label, c("first", "first", "second"))
    expect_identical(out$value, c(1L, 2L, 1L))

    unlink(paths[[1L]])
    expect_error(
        shift_inspect__read_artifact_rows(
            store = list(path = root),
            records = records[1L, , drop = FALSE],
            n = Inf,
            path_column = "relative_path",
            reader = reader,
            missing = c(
                "Fixture artifact is missing.",
                "x" = "{.path {path}}"
            ),
            stage = "fixture"
        ),
        "Fixture artifact is missing"
    )
})

test_that("history and summary inspect saved dry-run matrices without discovery", {
    root <- tempfile("ui-history-")
    batch <- ui_workflows__batch(root)
    testthat::local_mocked_bindings(shift_batch__discover_models = function(
        ...
    ) {
        stop("Unexpected network")
    })
    history <- shift_history(root, type = "batch")
    expect_equal(nrow(history), 1L)
    expect_identical(history$status, "planned")
    expect_identical(history$id, batch@ids$batch_id)
    expect_equal(nrow(shift_history(root, status = "failed")), 0L)
    output <- capture.output(
        result <- epwshiftr_cli(c(
            "--json",
            "--store",
            root,
            "shift",
            "list",
            "--type",
            "batch"
        ))
    )
    expect_equal(result$status, 0L, info = result$error)
    expect_true(jsonlite::validate(paste(output, collapse = "\n")))
    summary <- shift_summary(batch, refresh = FALSE)
    expect_equal(nrow(summary), 4L)
    expect_equal(sum(summary$cases), 4L)
    expect_true(all(summary$epw_files == 0L))
    expect_setequal(summary$method, c("original_morphing", "bws_btws"))
    cli <- epwshiftr_cli(c(
        "--quiet",
        "--store",
        root,
        "shift",
        "summary",
        "--batch",
        batch@ids$batch_id
    ))
    expect_equal(cli$status, 0L, info = cli$error)
    missing <- tempfile("no-store-")
    expect_equal(nrow(shift_history(missing)), 0L)
    expect_false(dir.exists(missing))
    writeBin(charToRaw("broken"), shift_batch__receipt_path(batch@store_path))
    expect_identical(shift_history(root, type = "batch")$status, "unavailable")
    expect_equal(nrow(shift_history(root, type = "run")), 0L)
})

test_that("malformed batch receipts do not hide healthy history or break JSON output", {
    root <- tempfile("ui-malformed-history-")
    batch <- ui_workflows__batch(root)
    original <- shift_batch__receipt_from_json(jsonlite::read_json(
        shift_batch__receipt_path(batch@store_path),
        simplifyVector = FALSE
    ))
    for (kind in c("child", "manifest", "identity")) {
        receipt <- original
        receipt$batch_id <- paste0("batch-malformed-", kind)
        if (kind == "child") {
            receipt$children <- list("invalid-child")
        }
        if (kind == "manifest") {
            receipt$manifest <- "invalid-manifest"
        }
        if (kind == "identity") {
            receipt$children[[1L]]$child_key <- "missing-child"
        }
        path <- file.path(root, "batches", receipt$batch_id)
        dir.create(path)
        state__json_write_typed(
            shift_batch__receipt_to_json(receipt),
            shift_batch__receipt_path(path)
        )
    }
    receipts <- list.files(
        file.path(root, "batches"),
        recursive = TRUE,
        full.names = TRUE
    )
    before <- tools::md5sum(receipts)
    history <- shift_history(root)
    expect_equal(nrow(history), 4L)
    expect_equal(sum(history$status == "planned"), 1L)
    expect_equal(sum(history$status == "unavailable"), 3L)
    expect_true(all(nzchar(history$error[history$status == "unavailable"])))
    expect_equal(nrow(shift_history(root, type = "run")), 0L)
    expect_equal(
        nrow(shift_history(root, type = "batch", status = "unavailable")),
        3L
    )
    output <- capture.output(
        result <- epwshiftr_cli(c(
            "--json",
            "--store",
            root,
            "shift",
            "list",
            "--type",
            "batch"
        ))
    )
    expect_equal(result$status, 0L, info = result$error)
    expect_true(jsonlite::validate(paste(output, collapse = "\n")))
    expect_match(
        paste(output, collapse = "\n"),
        batch@ids$batch_id,
        fixed = TRUE
    )
    expect_identical(tools::md5sum(receipts), before)
})

test_that("history retains unavailable children after reading an earlier child", {
    root <- tempfile("ui-unavailable-")
    batch <- ui_workflows__batch(root)
    path <- shift_batch__receipt_path(batch@store_path)
    receipt <- shift_batch__receipt_from_json(
        jsonlite::read_json(path, simplifyVector = FALSE)
    )
    for (index in seq_along(receipt$children)) {
        receipt$children[[index]]$run_id <- paste0("missing-run-", index)
    }
    state__json_write_typed(shift_batch__receipt_to_json(receipt), path)
    rows <- shift_history(root, type = "run")
    expect_equal(nrow(rows), 4L)
    expect_setequal(
        rows$id,
        paste0("missing-run-", seq_along(receipt$children))
    )
    expect_true(all(rows$status == "unavailable"))
    expect_true(all(nzchar(rows$error)))
    expect_false(any(grepl("allow.cartesian", rows$error, fixed = TRUE)))
    expect_equal(nrow(shift_history(root, status = "planned")), 0L)
})

test_that("staged summaries preserve output identities, transforms and weather groups", {
    original <- get_cache_epw()
    baseline <- epw_file_read(original)$data()
    paths <- vapply(
        c(10, 20, 40),
        function(temperature) {
            path <- tempfile(fileext = ".epw")
            writeLines(readLines(original, n = 8L), path)
            values <- data.table::copy(baseline[1L])
            values[, dry_bulb_temperature := temperature]
            data.table::fwrite(
                values[, EPW_FILE_COLUMNS, with = FALSE],
                path,
                append = TRUE,
                col.names = FALSE,
                quote = FALSE,
                na = ""
            )
            path
        },
        character(1L)
    )
    withr::defer(unlink(paths))
    outputs <- data.table::data.table(
        source_id = c("Model-A", "Model-A", "Model-B"),
        experiment_id = c("ssp126", "ssp126", "ssp585"),
        variant_label = "r1i1p1f1",
        grid_label = "gn",
        period = "2060s",
        case_id = c("morph-1", "morph-1", "morph-2"),
        path = paths,
        output_type = "actual_year",
        weather_year = c(2060L, 2061L, 2060L)
    )
    transform <- daily_transform("epwshiftr")
    morphed <- shift_stage__new(
        ShiftMorphed,
        "morphed",
        meta = list(transform = transform)
    )
    stage <- shift_stage__new(
        ShiftOutputs,
        "outputs",
        store_path = tempdir(),
        meta = list(outputs = outputs, morphed = morphed)
    )
    run <- shift_stage__new(
        ShiftRun,
        "run",
        store_path = tempdir(),
        ids = list(run_id = "staged-run"),
        meta = list(
            run = data.table::data.table(
                task = "collect",
                status = "completed",
                spec_json = '{"task":"collect"}'
            ),
            cases = data.table::data.table()
        )
    )
    # Isolate result restoration; exercise real public grouping and EPW reads.
    testthat::local_mocked_bindings(shift_inspect__result = function(...) stage)
    summary <- shift_summary(
        run,
        refresh = FALSE,
        weather = TRUE,
        ui = shift_ui("none")
    )
    data.table::setorder(summary, model)
    expect_equal(nrow(summary), 2L)
    expect_identical(summary$model, c("Model-A", "Model-B"))
    expect_identical(summary$scenario, c("ssp126", "ssp585"))
    expect_true(all(
        summary$member == "r1i1p1f1" &
            summary$grid == "gn" &
            summary$period == "2060s"
    ))
    expect_true(all(
        summary$method == transform@method & summary$scale == transform@scale
    ))
    expect_true(all(summary$reconstruction == transform@reconstruction))
    expect_equal(summary$cases, c(1L, 1L))
    expect_equal(summary$completed_cases, c(1L, 1L))
    expect_equal(summary$epw_files, c(2L, 1L))
    expect_equal(summary$mean_temperature_c, c(15, 40))
    expect_equal(summary$temperature_hours, c(2L, 1L))
})

# Identity-row reads must match store$query(), including empty results and
# errors from a closed store.
test_that("identity row reads match store queries", {
    path <- tempfile("inspect-rows-")
    on.exit(unlink(path, recursive = TRUE), add = TRUE)
    store <- EsgStore$new(path)
    on.exit(store$close(), add = TRUE)
    store$set_meta("sentinel", "keep")

    expected <- store$query(
        "SELECT * FROM \"store_meta\" WHERE \"key\" IN ('sentinel')"
    )
    expect_identical(
        store_catalog__read_in(store, "store_meta", "key", "sentinel"),
        expected
    )
    expect_identical(
        store_catalog__read_in(store, "store_meta", "key", "no-such-key"),
        store$query(
            "SELECT * FROM \"store_meta\" WHERE \"key\" IN ('no-such-key')"
        )
    )
    ns <- asNamespace("epwshiftr")
    expect_false(exists("shift_inspect__rows", envir = ns, inherits = FALSE))
    expect_false(exists(
        "shift_inspect__rows_conn",
        envir = ns,
        inherits = FALSE
    ))
    expect_false(exists(
        "shift_run_store__rows_conn",
        envir = ns,
        inherits = FALSE
    ))
})

test_that("identity row reads reject a closed store", {
    path <- tempfile("inspect-rows-closed-")
    on.exit(unlink(path, recursive = TRUE), add = TRUE)
    store <- EsgStore$new(path)
    store$close()
    expect_error(
        store_catalog__read_in(store, "store_meta", "key", "schema_version"),
        "closed"
    )
})

test_that("shift_inspect__read_artifact_rows batches multi-file Parquet reads for n = Inf and finite n", {
    store_path <- tempfile("inspect-batched-parquet-")
    on.exit(unlink(store_path, recursive = TRUE), add = TRUE)
    store <- EsgStore$new(store_path)
    on.exit(store$close(), add = TRUE)

    rel_paths <- file.path("data", sprintf("part-%02d.parquet", 1:4))
    abs_paths <- vapply(
        rel_paths,
        function(rel) store_abs_path(rel, root = store$path),
        character(1L)
    )
    for (i in seq_along(abs_paths)) {
        dt <- data.table::data.table(
            filename = sprintf("user-file-%02d", i),
            file_no = rep(as.integer(i), 3L),
            row_no = seq_len(3L),
            value = as.double(i * 10 + seq_len(3L))
        )
        priv(store)$write_parquet(dt, abs_paths[[i]], overwrite = TRUE)
    }

    records <- data.table::data.table(
        output_path = rel_paths,
        case_id = sprintf("case-%02d", 1:4),
        weather_year = 2060L + seq_len(4L)
    )

    # Spy on ddb_query to confirm multi-file n = Inf issues ONE batched query.
    query_count <- 0L
    orig_ddb_query <- ddb_query
    testthat::local_mocked_bindings(
        ddb_query = function(conn, sql) {
            query_count <<- query_count + 1L
            orig_ddb_query(conn, sql)
        },
        .package = "epwshiftr"
    )

    all_rows <- shift_inspect__read_artifact_rows(
        store = store,
        records = records,
        n = Inf,
        columns = NULL,
        path_column = "output_path",
        metadata = function(recs, i) {
            list(
                case_id = recs$case_id[[i]],
                weather_year = recs$weather_year[[i]]
            )
        },
        missing = c("Missing Parquet.", "x" = "{.path {path}}"),
        stage = "morphed"
    )
    expect_equal(query_count, 1L)
    expect_equal(nrow(all_rows), 12L)
    expect_identical(
        names(all_rows),
        c("case_id", "weather_year", "filename", "file_no", "row_no", "value")
    )
    expect_identical(all_rows$case_id, rep(records$case_id, each = 3L))
    expect_identical(all_rows$file_no, rep(1:4, each = 3L))
    expect_identical(all_rows$row_no, rep(1:3, times = 4L))
    expect_identical(
        all_rows$filename,
        rep(sprintf("user-file-%02d", 1:4), each = 3L)
    )

    # Finite n preserves exact record ordering, column filtering, and metadata.
    query_count <- 0L
    lim_rows <- shift_inspect__read_artifact_rows(
        store = store,
        records = records,
        n = 5L,
        columns = c("case_id", "file_no", "row_no", "value"),
        path_column = "output_path",
        metadata = function(recs, i) {
            list(
                case_id = recs$case_id[[i]],
                weather_year = recs$weather_year[[i]]
            )
        },
        missing = c("Missing Parquet.", "x" = "{.path {path}}"),
        stage = "morphed"
    )
    # Stops after reading only the first 2 of 4 files needed for n = 5L in order.
    expect_equal(query_count, 2L)
    expect_equal(nrow(lim_rows), 5L)
    expect_named(lim_rows, c("case_id", "file_no", "row_no", "value"))
    expect_identical(
        lim_rows$case_id,
        c("case-01", "case-01", "case-01", "case-02", "case-02")
    )
    expect_identical(lim_rows$row_no, c(1L, 2L, 3L, 1L, 2L))

    # Column projection without metadata (ShiftClimate path) uses one query.
    query_count <- 0L
    proj_rows <- shift_inspect__read_artifact_rows(
        store = store,
        records = records,
        n = Inf,
        columns = c("file_no", "value"),
        path_column = "output_path",
        missing = c("Missing Parquet.", "x" = "{.path {path}}"),
        stage = "extracted"
    )
    expect_equal(query_count, 1L)
    expect_equal(nrow(proj_rows), 12L)
    expect_named(proj_rows, c("file_no", "value"))
    expect_identical(proj_rows$file_no, rep(1:4, each = 3L))

    # Unknown columns still raise stage-specific error when metadata is attached.
    expect_error(
        shift_inspect__read_artifact_rows(
            store = store,
            records = records,
            n = 2L,
            columns = "does_not_exist",
            path_column = "output_path",
            metadata = function(recs, i) list(case_id = recs$case_id[[i]]),
            missing = c("Missing Parquet.", "x" = "{.path {path}}"),
            stage = "morphed"
        ),
        "Unknown morphed data column"
    )

    # Missing file reports the exact missing path cleanly.
    unlink(abs_paths[[3L]])
    expect_error(
        shift_inspect__read_artifact_rows(
            store = store,
            records = records,
            n = Inf,
            path_column = "output_path",
            missing = c("Missing Parquet.", "x" = "{.path {path}}"),
            stage = "extracted"
        ),
        "Missing Parquet"
    )
})

test_that("shift_get(), shift_inspect(), string-ID inspectors, and as.data.table() work across runs and batches", {
    root <- tempfile("shift-unified-inspect-")
    on.exit(unlink(root, recursive = TRUE), add = TRUE)
    site <- shift_site(epw = get_cache_epw(), id = "SIN")

    expect_false(S7::S7_inherits(site, ShiftStage))
    expect_true(S7::S7_inherits(site, S7::S7_object))
    site_dt <- data.table::as.data.table(site)
    expect_s3_class(site_dt, "data.table")
    expect_identical(site_dt$id, "SIN")
    expect_true(site_dt$has_epw)

    batch <- shift_epw_future(
        sites = site,
        climate = shift_cmip6(
            "EC-Earth3",
            "ssp585",
            member = "r1i1p1f1",
            grid = "gr",
            frequency = "mon",
            table = "Amon"
        ),
        periods = list(`2060s` = 2060L),
        transform = monthly_transform("epwshiftr"),
        dir = tempfile("shift-unified-inspect-out-"),
        store = root,
        control = shift_control(dry_run = TRUE),
        ui = shift_ui("none")
    )
    batch_id <- batch@ids$batch_id
    plan <- batch@meta$children[[1L]]

    # as.data.table() returns informative tables for ShiftPlan and ShiftBatch
    plan_dt <- data.table::as.data.table(plan)
    batch_dt <- data.table::as.data.table(batch)
    expect_s3_class(plan_dt, "data.table")
    expect_true(nrow(plan_dt) >= 1L)
    expect_s3_class(batch_dt, "data.table")
    expect_true(nrow(batch_dt) >= 1L)

    # shift_get() auto-detects batch IDs and run IDs
    reopened_batch <- shift_get(batch_id, store = root)
    expect_true(S7::S7_inherits(reopened_batch, ShiftBatch))
    expect_identical(reopened_batch@ids$batch_id, batch_id)

    # Everyday inspectors and shift_inspect() accept string batch IDs + store
    expect_identical(shift_status(batch_id, store = root), "planned")
    expect_true(nrow(shift_summary(batch_id, store = root)) >= 1L)
    expect_equal(nrow(shift_outputs(batch_id, store = root)), 0L)
    expect_equal(nrow(shift_data(batch_id, store = root)), 0L)
    expect_true(nrow(shift_inspect(batch_id, "cases", store = root)) >= 1L)
    expect_true(nrow(shift_inspect(batch_id, "missing", store = root)) >= 1L)
    expect_s3_class(
        shift_inspect(batch_id, "diagnostics", store = root),
        "data.table"
    )
    expect_true(nrow(shift_inspect(batch_id, "explain", store = root)) >= 1L)
    expect_type(shift_inspect(batch_id, "selection", store = root), "list")

    # Register a child run and verify shift_get() + inspectors on string run ID
    run_id <- shift_run_store__run_register(plan)
    run_store <- plan@store_path
    reopened_run <- shift_get(run_id, store = run_store)
    expect_true(S7::S7_inherits(reopened_run, ShiftRun))
    expect_identical(reopened_run@ids$run_id, run_id)
    run_dt <- data.table::as.data.table(reopened_run)
    expect_s3_class(run_dt, "data.table")
    expect_true(nrow(run_dt) >= 1L)
    expect_identical(
        shift_status(run_id, store = run_store),
        shift_status(reopened_run, refresh = FALSE)
    )
    expect_true(nrow(shift_summary(run_id, store = run_store)) >= 1L)
    expect_equal(nrow(shift_outputs(run_id, store = run_store)), 0L)
    expect_s3_class(
        shift_inspect(run_id, "diagnostics", store = run_store),
        "data.table"
    )
    expect_s3_class(
        shift_inspect(run_id, "logs", store = run_store),
        "data.table"
    )
    expect_true(nrow(shift_inspect(run_id, "explain", store = run_store)) >= 1L)
})

test_that("shift_inspect__filter_run_outputs isolates external runs across nested and flat layouts in the same directory", {
    out_dir <- normalizePath(
        withr::local_tempdir(),
        winslash = "/",
        mustWork = TRUE
    )
    nested_p <- file.path(out_dir, "EC-Earth3", "ssp585", "r1i1p1f1", "a.epw")
    flat_p <- file.path(out_dir, "a.epw")
    outputs <- data.table::data.table(
        output_id = c("out-nested", "out-flat"),
        storage_state = c("external", "external"),
        export_path = c(nested_p, flat_p),
        member_count = c(2L, 2L)
    )
    run_nested <- data.frame(
        output_dir = out_dir,
        spec_json = jsonlite::toJSON(
            list(
                control = list(
                    output_layout = "nested",
                    keep_internal_outputs = FALSE
                )
            ),
            auto_unbox = TRUE
        ),
        stringsAsFactors = FALSE
    )
    run_flat <- data.frame(
        output_dir = out_dir,
        spec_json = jsonlite::toJSON(
            list(
                control = list(
                    output_layout = "flat",
                    keep_internal_outputs = FALSE
                )
            ),
            auto_unbox = TRUE
        ),
        stringsAsFactors = FALSE
    )

    expect_identical(
        shift_inspect__filter_run_outputs(outputs, run = run_nested)$output_id,
        "out-nested"
    )
    expect_identical(
        shift_inspect__filter_run_outputs(outputs, run = run_flat)$output_id,
        "out-flat"
    )
})

test_that("shift_history reads multi-child unified-store batches without column shadowing", {
    root <- tempfile("ui-history-multi-")
    withr::defer(unlink(root, recursive = TRUE, expand = FALSE))
    withr::defer(unlink(
        paste0(root, "-exports"),
        recursive = TRUE,
        expand = FALSE
    ))
    batch <- ui_workflows__batch(root)
    store <- esg_store(root, create = TRUE)
    withr::defer(store$close())
    path <- shift_batch__receipt_path(batch@store_path)
    receipt <- shift_batch__receipt_from_json(
        jsonlite::read_json(path, simplifyVector = FALSE)
    )
    statuses <- c("completed", "completed", "failed", "completed")
    run_ids <- vapply(
        seq_along(receipt$children),
        function(i) {
            run_id <- shift_run_store__task_run_register(
                store,
                task = "future_epw",
                status = "queued"
            )
            shift_run_store__table_update(
                store,
                "shift_run",
                "run_id",
                run_id,
                "run",
                list(status = statuses[[i]])
            )
            receipt$children[[i]]$run_id <<- run_id
            run_id
        },
        character(1L)
    )
    state__json_write_typed(shift_batch__receipt_to_json(receipt), path)

    hist_runs <- shift_history(root, type = "run")
    expect_equal(nrow(hist_runs), 4L)
    expect_true(all(is.na(hist_runs$error)))
    expect_identical(
        hist_runs$status[match(run_ids, hist_runs$id)],
        statuses
    )

    hist_batch <- shift_history(root, type = "batch")
    expect_equal(nrow(hist_batch), 1L)
    expect_true(is.na(hist_batch$error))
    expect_identical(hist_batch$status, "failed")
})

# vim: fdm=marker :
