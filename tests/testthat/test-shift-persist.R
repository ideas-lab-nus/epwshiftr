# Plan against shared local catalogs; no live ESGF request is needed.
test_local_dependencies(list(
    availability = test_cmip6_availability,
    shift_resolve__cmip6_period_coverage = test_cmip6_period_coverage
))

test_that("an identical complete workflow returns its original durable run", {
    store_path <- tempfile("shift-idempotent-run-store-")
    output_dir <- tempfile("shift-idempotent-run-output-")
    plan <- shift_epw_future(
        sites = shift_site(epw = get_cache_epw()),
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
        dir = output_dir,
        store = store_path,
        control = shift_control(dry_run = TRUE)
    )@meta$children[[1L]]
    store_path <- plan@store_path
    run_id <- shift_run_store__run_register(plan)
    store <- shift_inspect__store(plan)
    cases <- store__read_table(store, "shift_run_case")
    cases <- cases[cases[["run_id"]] == run_id]

    canonical <- file.path(store_path, "outputs", "future.epw")
    exported <- file.path(output_dir, "future.epw")
    dir.create(dirname(canonical), recursive = TRUE, showWarnings = FALSE)
    dir.create(dirname(exported), recursive = TRUE, showWarnings = FALSE)
    writeLines("EPW-IDEMPOTENT", canonical)
    writeLines("EPW-IDEMPOTENT", exported)
    art_id <- store$register_artifact("output", canonical)
    output_id <- "output-idempotent"
    morph_id <- "morph-idempotent"
    cases[, `:=`(
        status = "completed",
        output_id = "output-idempotent",
        export_path = exported,
        missing_reason = NA_character_
    )]
    shift_run_store__cases_write(store, run_id, cases)
    store__append_new_rows(
        store,
        "epw_output",
        data.frame(
            output_id = output_id,
            morph_id = morph_id,
            case_id = cases$case_id[[1L]],
            result_id = "result-idempotent",
            artifact_id = art_id,
            path = store_rel_path(canonical, root = store_path),
            export_path = exported,
            export_sha256 = checksum_file(exported),
            export_size = as.numeric(
                file.info(exported, extra_cols = FALSE)$size
            ),
            source_id = cases$source_id[[1L]],
            experiment_id = cases$experiment_id[[1L]],
            variant_label = cases$variant_label[[1L]],
            period = cases$period[[1L]],
            output_type = "representative_year",
            sequence_id = NA_character_,
            weather_year = NA_integer_,
            calendar = "365_day",
            stochastic_seed = NA_integer_,
            member_count = 1L,
            provenance_json = "[]",
            created_at = state__now_utc(),
            stringsAsFactors = FALSE
        ),
        "output_id"
    )
    shift_run_store__run_update(
        store,
        run_id,
        status = "completed",
        current_stage = "completed",
        morph_id = morph_id,
        completed_at = state__now_utc()
    )
    stored_run <- store__read_table(store, "shift_run")
    stored_run <- stored_run[stored_run[["run_id"]] == run_id]
    stored_cases <- store__read_table(store, "shift_run_case")
    stored_cases <- stored_cases[stored_cases[["run_id"]] == run_id]
    stored_outputs <- store__read_table(store, "epw_output")
    expect_identical(stored_run$status[[1L]], "completed")
    expect_true(all(stored_cases$status == "completed"))
    expect_true(all(file.exists(stored_cases$export_path)))
    expect_identical(stored_run$morph_id[[1L]], morph_id)
    expect_true(output_id %in% stored_outputs$output_id)
    expect_true(file.exists(store_abs_path(
        stored_outputs$path[[1L]],
        root = store_path
    )))
    expect_true(shift_run__run_artifacts_complete(store, run_id))
    expected_hash <- state__hash(shift_persist__spec_json(shift_persist__plan_spec(
        plan
    )))
    expect_identical(
        stored_run[["spec_hash"]][[1L]],
        expected_hash
    )
    store$close()
    before <- file.info(c(canonical, exported))[, "mtime", drop = TRUE]
    checksums <- unname(tools::md5sum(c(canonical, exported)))

    # A receipt produced before mandatory-fragment validation cannot certify
    # the corrected workflow merely because its EPW files still exist.
    current_spec <- shift_persist__plan_spec(plan)
    expect_identical(current_spec$coverage_version, 2L)
    earlier_spec <- current_spec
    earlier_spec$coverage_version <- NULL
    earlier_json <- shift_persist__spec_json(earlier_spec)
    earlier_hash <- state__hash(earlier_json)
    expect_false(identical(earlier_hash, expected_hash))
    store <- shift_inspect__store(plan)
    shift_run_store__run_update(
        store,
        run_id,
        spec_json = earlier_json,
        spec_hash = earlier_hash
    )
    store$close()
    expect_null(shift_run__run_existing(plan))
    store <- shift_inspect__store(plan)
    shift_run_store__run_update(
        store,
        run_id,
        spec_json = shift_persist__spec_json(current_spec),
        spec_hash = expected_hash
    )
    store$close()

    existing <- shift_run__run_existing(plan)
    expect_s7_class(existing, ShiftRun)
    expect_identical(existing@ids$run_id, run_id)
    reused <- shift_run(plan, ui = shift_ui("none"))

    expect_s7_class(reused, ShiftRun)
    expect_identical(reused@ids$run_id, run_id)
    expect_identical(shift_status(reused, refresh = FALSE), "completed")
    expect_identical(
        file.info(c(canonical, exported))[, "mtime", drop = TRUE],
        before
    )
    expect_identical(
        unname(tools::md5sum(c(canonical, exported))),
        checksums
    )
    reopened <- shift_inspect__store(plan)
    on.exit(reopened$close(), add = TRUE)
    runs <- store__read_table(reopened, "shift_run")
    expect_equal(
        nrow(runs[
            runs[["spec_hash"]] ==
                runs[runs[["run_id"]] == run_id][["spec_hash"]][[1L]]
        ]),
        1L
    )
})

test_that("an identical interrupted workflow resumes its original run ID", {
    store_path <- tempfile("shift-idempotent-resume-store-")
    plan <- shift_epw_future(
        sites = shift_site(epw = get_cache_epw()),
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
        dir = tempfile("shift-idempotent-resume-output-"),
        store = store_path,
        control = shift_control(dry_run = TRUE)
    )@meta$children[[1L]]
    store_path <- plan@store_path
    run_id <- shift_run_store__run_register(plan)
    store <- shift_inspect__store(plan)
    shift_run_store__run_update(
        store,
        run_id,
        status = "failed",
        current_stage = "resolve",
        last_error = "interrupted fixture"
    )
    store$close()

    resumed_ids <- character()
    testthat::local_mocked_bindings(
        shift_job__resume_one = function(x, background, ui, execution = NULL) {
            resumed_ids <<- c(resumed_ids, x@ids$run_id)
            x
        },
        .package = "epwshiftr"
    )
    resumed <- shift_run(plan, ui = shift_ui("none"))

    expect_identical(resumed@ids$run_id, run_id)
    expect_identical(resumed_ids, run_id)
    reopened <- shift_inspect__store(plan)
    on.exit(reopened$close(), add = TRUE)
    runs <- store__read_table(reopened, "shift_run")
    expect_equal(nrow(runs), 1L)
})

test_that("delivery and store paths may be distinct siblings", {
    root <- withr::local_tempdir()
    paths <- shift_path__validate_delivery_store_paths(
        file.path(root, "delivery"),
        file.path(root, "store")
    )

    expect_named(paths, c("dir", "store"))
    expect_false(identical(paths$dir, paths$store))

    # A lexical prefix alone is not an ancestor relationship.
    expect_no_error(shift_path__validate_delivery_store_paths(
        file.path(root, "output"),
        file.path(root, "output-cache")
    ))
})

test_that("equal delivery and store paths are rejected canonically", {
    root <- withr::local_tempdir()
    output <- file.path(root, "output")

    expect_error(
        shift_path__validate_delivery_store_paths(
            output,
            file.path(output, ".")
        ),
        "separate, non-overlapping directories",
        fixed = TRUE
    )
    expect_error(
        shift_path__validate_delivery_store_paths(
            output,
            file.path(root, "missing", "..", "output")
        ),
        "separate, non-overlapping directories",
        fixed = TRUE
    )
    expect_error(
        shift_path__validate_delivery_store_paths(output, output),
        "dir.*receives exported EPW files only"
    )
})

test_that("delivery and store paths cannot contain one another", {
    root <- withr::local_tempdir()

    # Neither descendant needs to exist for the relationship to be detected.
    expect_error(
        shift_path__validate_delivery_store_paths(
            file.path(root, "delivery"),
            file.path(root, "delivery", "internal", "store")
        ),
        "separate, non-overlapping directories",
        fixed = TRUE
    )
    expect_error(
        shift_path__validate_delivery_store_paths(
            file.path(root, "store", "exports"),
            file.path(root, "store")
        ),
        "omit.*store.*epwshiftr.dir.store"
    )
})

test_that("symbolic-link aliases cannot bypass path isolation", {
    skip_on_os("windows")
    root <- withr::local_tempdir()
    real <- file.path(root, "real")
    link <- file.path(root, "alias")
    dir.create(real)
    if (!isTRUE(file.symlink(real, link))) {
        skip("Symbolic links are unavailable on this filesystem")
    }

    expect_error(
        shift_path__validate_delivery_store_paths(
            file.path(real, "delivery"),
            file.path(link, "delivery", "store")
        ),
        "separate, non-overlapping directories",
        fixed = TRUE
    )
})

test_that("path comparison follows case-insensitive filesystem semantics", {
    root <- withr::local_tempdir()
    output <- file.path(root, "delivery")
    case_variant <- file.path(root, "DELIVERY")

    if (isTRUE(shift_path__workflow_path_case_sensitive(root))) {
        expect_no_error(shift_path__validate_delivery_store_paths(
            output,
            case_variant
        ))
    } else {
        expect_error(
            shift_path__validate_delivery_store_paths(output, case_variant),
            "separate, non-overlapping directories",
            fixed = TRUE
        )
    }
})

test_that("shift_epw_future rejects an overlapping delivery and store tree", {
    root <- withr::local_tempdir()
    common <- file.path(root, "workflow")
    make_plan <- function(dir, store) {
        shift_epw_future(
            sites = shift_site(epw = get_cache_epw()),
            climate = shift_cmip6("BCC-CSM2-MR", "ssp126"),
            periods = list(`2060s` = 2060L),
            transform = monthly_transform("epwshiftr"),
            dir = dir,
            store = store,
            control = shift_control(dry_run = TRUE)
        )
    }

    expect_error(
        make_plan(common, common),
        "separate, non-overlapping directories",
        fixed = TRUE
    )
    expect_error(
        make_plan(file.path(common, "delivery"), common),
        "dir.*receives exported EPW files only"
    )
    expect_s7_class(
        make_plan(file.path(root, "delivery"), file.path(root, "store")),
        ShiftBatch
    )
})

test_that("shift_run_store__events_append batches manifest writes, deduplicates event_id, and flushes snapshot once", {
    store_path <- tempfile("shift-events-batch-")
    on.exit(unlink(store_path, recursive = TRUE), add = TRUE)
    store <- EsgStore$new(store_path)
    on.exit(store$close(), add = TRUE)

    run_id <- shift_run_store__task_run_register(
        store,
        "future_epw",
        list(
            task = "future_epw",
            stages = list(epw = list(export_dir = store_path))
        )
    )

    append_calls <- 0L
    snapshot_calls <- 0L
    snapshot_urgents <- logical()
    orig_append <- store__append_new_rows
    orig_snapshot <- shift_run_store__live_snapshot
    testthat::local_mocked_bindings(
        store__append_new_rows = function(store, table, rows, key) {
            if (identical(table, "shift_run_event")) {
                append_calls <<- append_calls + 1L
            }
            orig_append(store, table, rows, key)
        },
        shift_run_store__live_snapshot = function(
            store,
            run_id,
            urgent = FALSE,
            ...
        ) {
            snapshot_calls <<- snapshot_calls + 1L
            snapshot_urgents <<- c(snapshot_urgents, isTRUE(urgent))
            orig_snapshot(store, run_id, urgent = urgent, ...)
        },
        .package = "epwshiftr"
    )

    # Empty batch is a no-op with zero DB writes or snapshots.
    empty_out <- shift_run_store__events_append(
        store,
        run_id,
        data.table::data.table(stage = character(), status = character()),
        snapshot = TRUE
    )
    expect_equal(nrow(empty_out), 0L)
    expect_equal(append_calls, 0L)
    expect_equal(snapshot_calls, 0L)

    # Multiple rows including an intra-batch duplicate event_id write in 1 call + 1 snapshot.
    batch <- data.table::data.table(
        event_id = c("evt-1", "evt-2", "evt-1", NA_character_),
        stage = c("resolve", "extract", "resolve", "morph"),
        status = c("running", "running", "running", "completed"),
        message = c("first", "second", "duplicate-ignored", "done"),
        details_json = c('{"a":1}', '{"a":2}', '{"a":99}', NA_character_)
    )
    written <- shift_run_store__events_append(
        store,
        run_id,
        batch,
        snapshot = TRUE
    )
    expect_equal(append_calls, 1L)
    expect_equal(snapshot_calls, 1L)
    expect_true(snapshot_urgents[[1L]])
    expect_equal(nrow(written), 3L)
    expect_identical(written$message[[1L]], "first")

    stored <- store_catalog__read_in(store, "shift_run_event", "run_id", run_id)
    expect_true(all(written$event_id %in% stored$event_id))

    # shift_run_store__diagnostics_record batches multiple diagnostics into 1 write + 1 snapshot.
    append_calls <- 0L
    snapshot_calls <- 0L
    diags <- data.table::data.table(
        stage = c("extract", "morph", "extract"),
        severity = c("warning", "info", "warning"),
        code = c("w1", "i1", "w1"),
        message = c("warn one", "info one", "warn one")
    )
    shift_run_store__diagnostics_record(store, run_id, diags)
    expect_equal(append_calls, 1L)
    expect_equal(snapshot_calls, 1L)
    diag_events <- store_catalog__read_in(
        store,
        "shift_run_event",
        "run_id",
        run_id
    )[status == "diagnostic"]
    expect_equal(nrow(diag_events), 2L)
})

test_that("shift_run_store__run_register batches selection_records into one event append", {
    store_path <- tempfile("shift-register-batch-")
    on.exit(unlink(store_path, recursive = TRUE), add = TRUE)
    plan <- shift_epw_future(
        sites = shift_site(epw = get_cache_epw()),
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
        dir = tempfile("shift-register-batch-out-"),
        store = store_path,
        control = shift_control(dry_run = TRUE)
    )@meta$children[[1L]]
    plan@meta$shared_inputs$selection_records <- list(
        list(source = "catalog-a", count = 2L),
        jsonlite::toJSON(
            list(source = "catalog-b", count = 3L),
            auto_unbox = TRUE
        ),
        list(source = "catalog-a", count = 2L)
    )

    event_appends <- 0L
    orig_append <- store__append_new_rows
    testthat::local_mocked_bindings(
        store__append_new_rows = function(store, table, rows, key) {
            if (identical(table, "shift_run_event")) {
                event_appends <<- event_appends + 1L
            }
            orig_append(store, table, rows, key)
        },
        .package = "epwshiftr"
    )

    run_id <- shift_run_store__run_register(plan)
    # 1 append for task registration event + 1 batched append for all 3 selection records.
    expect_equal(event_appends, 2L)
    reopened <- shift_inspect__store(plan)
    on.exit(reopened$close(), add = TRUE)
    sel_events <- store_catalog__read_in(
        reopened,
        "shift_run_event",
        "run_id",
        run_id
    )[status == "selection"]
    expect_equal(nrow(sel_events), 2L)
})

test_that("shift_persist stage round-trip preserves clean export_path column across unexported and exported outputs", {
    store_path <- tempfile("shift-persist-export-col-")
    on.exit(unlink(store_path, recursive = TRUE), add = TRUE)
    store <- EsgStore$new(store_path)
    on.exit(store$close(), add = TRUE, after = FALSE)

    morph_id <- "morph-1"
    epw_dir <- file.path(store_path, "outputs", "future-epw")
    dir.create(epw_dir, recursive = TRUE)
    epw_file <- file.path(epw_dir, "case1.epw")
    writeLines("EPW", epw_file)

    outputs <- data.table::data.table(
        output_id = "out-1",
        morph_id = morph_id,
        case_id = "case-1",
        result_id = "res-1",
        artifact_id = NA_character_,
        path = "outputs/future-epw/case1.epw",
        source_id = "EC-Earth3",
        experiment_id = "ssp585",
        variant_label = "r1i1p1f1",
        period = "2060s",
        output_type = "representative_year",
        sequence_id = NA_character_,
        weather_year = NA_integer_,
        calendar = NA_character_,
        stochastic_seed = NA_integer_,
        member_count = 1L,
        provenance_json = "[]",
        qa_status = "pass",
        readback_verified = TRUE,
        qa_json = "{}",
        package_version = "0.1.4.9001",
        storage_state = "internal",
        pruned_at = state__na_utc(),
        export_path = NA_character_,
        export_sha256 = NA_character_,
        export_size = NA_real_,
        created_at = state__now_utc()
    )
    morph_store__save_outputs(store, morph_id, outputs)
    # A concurrent external delivery for the same morph_id must stay isolated.
    other_output <- data.table::data.table(
        output_id = "out-other-ext",
        morph_id = morph_id,
        case_id = "case-1",
        result_id = "res-1",
        artifact_id = NA_character_,
        path = NA_character_,
        source_id = "EC-Earth3",
        experiment_id = "ssp585",
        variant_label = "r1i1p1f1",
        period = "2060s",
        output_type = "representative_year",
        sequence_id = NA_character_,
        weather_year = NA_integer_,
        calendar = "365_day",
        stochastic_seed = NA_integer_,
        member_count = 1L,
        provenance_json = "[]",
        qa_status = "pass",
        readback_verified = TRUE,
        qa_json = NA_character_,
        package_version = "0.1.4.9001",
        storage_state = "external",
        pruned_at = state__na_utc(),
        export_path = "/other/case1.epw",
        export_sha256 = "abc",
        export_size = 10,
        created_at = state__now_utc()
    )
    morph_store__save_outputs(store, morph_id, other_output)
    store$close()

    unexported_stage <- shift_stage__new(
        ShiftOutputs,
        "outputs",
        store_path = store_path,
        ids = list(morph_id = morph_id),
        meta = list(
            format = "epw",
            outputs = outputs,
            paths = outputs$path,
            export_dir = NULL
        )
    )
    ref_unexported <- shift_persist__stage_ref(unexported_stage)
    expect_null(ref_unexported$meta$exports)
    restored_unexported <- shift_persist__stage_from_ref(ref_unexported)
    expect_identical(restored_unexported@meta$outputs$output_id, "out-1")
    expect_false(any(
        c("export_path.x", "export_path.y") %in%
            names(restored_unexported@meta$outputs)
    ))
    expect_identical(
        restored_unexported@meta$outputs$export_path,
        NA_character_
    )
    expect_identical(
        shift_run__task_output_paths(restored_unexported),
        "outputs/future-epw/case1.epw"
    )

    exported_outputs <- data.table::copy(outputs)
    data.table::set(
        exported_outputs,
        j = "export_path",
        value = "/export/case1.epw"
    )
    exported_stage <- shift_stage__new(
        ShiftOutputs,
        "outputs",
        store_path = store_path,
        ids = list(morph_id = morph_id),
        meta = list(
            format = "epw",
            outputs = exported_outputs,
            paths = exported_outputs$path,
            export_dir = "/export"
        )
    )
    restored_exported <- shift_persist__stage_from_ref(
        shift_persist__stage_ref(exported_stage)
    )
    expect_identical(restored_exported@meta$outputs$output_id, "out-1")
    expect_false(any(
        c("export_path.x", "export_path.y") %in%
            names(restored_exported@meta$outputs)
    ))
    expect_identical(
        restored_exported@meta$outputs$export_path,
        "/export/case1.epw"
    )
    expect_identical(
        shift_run__task_output_paths(restored_exported),
        "/export/case1.epw"
    )
})

test_that("state__float_vec_from_json preserves exact IEEE-754 double values", {
    x <- as.double(jsonlite::fromJSON("[97.094228930072859]"))
    rt <- state__value_from_json(state__value_to_json(x))
    expect_identical(rt, x)
    expect_identical(sprintf("%.17g", rt), "97.094228930072859")
})

# vim: fdm=marker :
