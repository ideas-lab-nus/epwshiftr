# Plan against shared local catalogs; no live ESGF request is needed.
test_local_dependencies(list(
    availability = test_cmip6_availability,
    shift_resolve__cmip6_period_coverage = test_cmip6_period_coverage
))

test_that("shift_prune() previews and applies safe default scopes while verifying exported EPW hashes", {
    skip_on_cran()

    tmp <- withr::local_tempdir()
    test_local_serial_source_apply()
    fix <- repro_test__future_fixture(
        tmp,
        future_years = 2060L,
        hist_year = 2019L,
        n_hist_years = 1L,
        frequency = "day"
    )
    shift_test__mock_collect(fix$docs)
    tr <- daily_transform("epwshiftr", variables = "temperature")
    store_dir <- file.path(tmp, "store")
    out_dir <- file.path(tmp, "out")

    # Standalone shift_morph() retains intermediate morph Parquet; dual-copy
    # future_epw keeps internal EPW alongside its external delivery.
    clim <- suppressWarnings(shift_extract(
        fix$climate,
        sites = fix$site,
        years = list(historical = 2019L, ssp585 = 2060L),
        variables = "tas",
        extraction_method = "nearest",
        acquisition = "http",
        store = store_dir,
        ui = shift_ui("none")
    ))
    morphed <- suppressWarnings(shift_morph(
        clim,
        baseline = fix$site,
        transform = tr,
        reference = shift_reference(2019L),
        ui = shift_ui("none")
    ))
    suppressWarnings(shift_write(
        morphed,
        export_dir = file.path(tmp, "out-morphed"),
        ui = shift_ui("none")
    ))
    dual_batch <- suppressWarnings(shift_epw_future(
        sites = fix$site,
        climate = fix$climate,
        periods = list(`2060s` = 2060L),
        transform = tr,
        reference = shift_reference(2019L),
        dir = out_dir,
        store = store_dir,
        control = shift_control(
            strict = FALSE,
            keep_internal_outputs = TRUE
        ),
        ui = shift_ui("none")
    ))

    # Stage transient shared-acquisitions, leftover tmp file, and orphan record.
    shared_acq <- file.path(
        store_dir,
        "batches",
        dual_batch@ids$batch_id,
        "shared-acquisitions",
        "acq-leftover"
    )
    dir.create(shared_acq, recursive = TRUE, showWarnings = FALSE)
    writeLines("window-piece", file.path(shared_acq, "chunk.rds"))
    tmp_file <- file.path(store_dir, "tmp", "downloads", "stale.part")
    dir.create(dirname(tmp_file), recursive = TRUE, showWarnings = FALSE)
    writeLines("partial", tmp_file)

    s <- EsgStore$new(store_dir)
    on.exit(try(s$close(), silent = TRUE), add = TRUE)
    orphan_nc <- file.path(store_dir, "downloads", "orphan.nc")
    dir.create(dirname(orphan_nc), recursive = TRUE, showWarnings = FALSE)
    writeBin(as.raw(1:16), orphan_nc)
    orphan_id <- s$register_artifact("netcdf", orphan_nc)
    store__replace_rows(
        s,
        "esg_file",
        data.frame(
            file_key = "orphan-fk",
            filename = "orphan.nc",
            local_path = store_rel_path(orphan_nc, root = store_dir),
            local_artifact_id = orphan_id,
            stringsAsFactors = FALSE
        ),
        "file_key"
    )

    morph_parquets <- list.files(
        file.path(store_dir, "outputs", "epw-morph"),
        pattern = "\\.parquet$",
        full.names = TRUE,
        recursive = TRUE
    )
    expect_identical(length(morph_parquets), 1L)
    proc_rds <- list.files(
        file.path(store_dir, "outputs", "epw-morph"),
        pattern = "^process-.*\\.rds$",
        full.names = TRUE,
        recursive = TRUE
    )
    expect_true(length(proc_rds) >= 1L)

    outs <- shift_outputs(dual_batch, refresh = FALSE)
    int_epw <- store_abs_path(outs$path[[1L]], root = store_dir)
    ext_epw <- outs$export_path[[1L]]
    expect_true(file.exists(int_epw))
    expect_true(file.exists(ext_epw))
    s$close()

    # 1. Tampered external export must block pruning of its internal EPW copy.
    orig_ext_lines <- readLines(ext_epw)
    writeLines("TAMPERED", ext_epw)
    tamper_preview <- shift_prune(dual_batch, scope = "exported_outputs")
    expect_identical(nrow(tamper_preview$items), 0L)
    expect_true(file.exists(int_epw))
    writeLines(orig_ext_lines, ext_epw)

    # 2. Default dry_run = TRUE previews all 5 default scopes without mutating disk/DB.
    preview <- shift_prune(store_dir)
    expect_s3_class(preview, "shift_prune_result")
    expect_true(preview$dry_run)
    expect_false(preview$compacted)
    expect_identical(preview$summary$scope, SHIFT_PRUNE_DEFAULT_SCOPES)
    expect_true(all(preview$summary$items >= 1L))
    expect_true(all(preview$summary$pruned_items == 0L))
    expect_true(file.exists(morph_parquets))
    expect_true(file.exists(int_epw))
    expect_true(file.exists(tmp_file))
    expect_true(file.exists(orphan_nc))
    expect_true(dir.exists(shared_acq))

    # 3. dry_run = FALSE prunes all safe defaults, checkpoints DuckDB, and
    # preserves process-*.rds, extracts, and external EPWs.
    applied <- shift_prune(store_dir, dry_run = FALSE, compact = TRUE)
    expect_false(applied$dry_run)
    expect_true(applied$compacted)
    expect_true(all(applied$summary$pruned_items >= 1L))
    expect_false(file.exists(morph_parquets))
    expect_false(file.exists(int_epw))
    expect_false(file.exists(tmp_file))
    expect_false(file.exists(orphan_nc))
    expect_false(dir.exists(shared_acq))
    expect_true(all(file.exists(proc_rds)))
    expect_true(file.exists(ext_epw))

    s2 <- EsgStore$new(store_dir)
    on.exit(try(s2$close(), silent = TRUE), add = TRUE)
    out_row <- store_catalog__read_in(
        store__conn(s2),
        "epw_output",
        "output_id",
        outs$output_id[[1L]]
    )
    expect_identical(out_row$storage_state, "pruned")
    expect_false(is.na(out_row$pruned_at))
    expect_identical(
        s2$validate(artifact_id = out_row$artifact_id)$status,
        "pruned"
    )
    s2$close()

    expect_identical(nrow(shift_check(dual_batch)[severity == "error"]), 0L)
})

test_that("shift_prune() skips active runs and active batches across all scopes", {
    skip_on_cran()

    tmp <- withr::local_tempdir()
    test_local_serial_source_apply()
    fix <- repro_test__future_fixture(
        tmp,
        future_years = 2060L,
        hist_year = 2019L,
        n_hist_years = 1L,
        frequency = "day"
    )
    shift_test__mock_collect(fix$docs)
    tr <- daily_transform("epwshiftr", variables = "temperature")
    store_dir <- file.path(tmp, "store")
    out_dir <- file.path(tmp, "out")

    batch <- suppressWarnings(shift_epw_future(
        sites = fix$site,
        climate = fix$climate,
        periods = list(`2060s` = 2060L),
        transform = tr,
        reference = shift_reference(2019L),
        dir = out_dir,
        store = store_dir,
        control = shift_control(
            strict = FALSE,
            keep_internal_outputs = TRUE
        ),
        ui = shift_ui("none")
    ))
    outs <- shift_outputs(batch, refresh = FALSE)
    int_epw <- store_abs_path(outs$path[[1L]], root = store_dir)

    bdir <- batch@store_path
    shared_acq <- file.path(bdir, "shared-acquisitions", "acq-live")
    dir.create(shared_acq, recursive = TRUE, showWarnings = FALSE)
    writeLines("live", file.path(shared_acq, "piece.rds"))
    shift_batch_execution__job_write(
        bdir,
        list(
            id = "live-job",
            status = "running",
            pid = Sys.getpid(),
            started = as.numeric(Sys.time())
        )
    )

    # Keep child shift_run rows completed while only the batch coordinator is
    # active so the batch-receipt guard itself is proven to protect children.
    guarded <- shift_prune(
        store_dir,
        scope = SHIFT_PRUNE_ALL_SCOPES,
        dry_run = FALSE
    )
    expect_gt(guarded$skipped_active, 0L)
    expect_identical(nrow(guarded$items), 0L)
    expect_true(file.exists(int_epw))
    expect_true(dir.exists(shared_acq))
    expect_true(
        length(list.files(
            file.path(store_dir, "extracts"),
            pattern = "\\.parquet$",
            recursive = TRUE
        )) >
            0L
    )
})

test_that("shift_prune() handles opt-in scopes, multi-year extract deduplication, and older_than cutoffs", {
    skip_on_cran()

    tmp <- withr::local_tempdir()
    test_local_serial_source_apply()
    fix <- repro_test__future_fixture(
        tmp,
        future_years = c(2050L, 2051L),
        hist_year = 2019L,
        n_hist_years = 2L,
        frequency = "day"
    )
    shift_test__mock_collect(fix$docs)
    tr <- daily_transform("epwshiftr", variables = "temperature")
    store_dir <- file.path(tmp, "store")
    out_dir <- file.path(tmp, "out")

    batch <- suppressWarnings(shift_epw_future(
        sites = fix$site,
        climate = fix$climate,
        periods = list(`2050s` = c(2050L, 2051L)),
        transform = tr,
        reference = shift_reference(2019:2020),
        dir = out_dir,
        store = store_dir,
        control = shift_control(strict = FALSE),
        ui = shift_ui("none")
    ))
    untracked <- file.path(store_dir, "downloads", "stray.nc")
    dir.create(dirname(untracked), recursive = TRUE, showWarnings = FALSE)
    writeBin(as.raw(1:8), untracked)

    # Fresh files are skipped when older_than cutoff is in the past.
    skipped_recent <- shift_prune(
        store_dir,
        scope = c("morph_process", "untracked_files", "extracts"),
        dry_run = FALSE,
        older_than = "1h"
    )
    expect_identical(nrow(skipped_recent$items), 0L)
    expect_true(file.exists(untracked))

    # Without restrictive older_than, opt-in scopes deduplicate multi-year
    # extract Parquets while marking every linked result & artifact row pruned.
    optin <- shift_prune(
        store_dir,
        scope = c("morph_process", "untracked_files", "extracts"),
        dry_run = FALSE
    )
    expect_false(file.exists(untracked))
    expect_identical(
        list.files(
            file.path(store_dir, "outputs", "epw-morph"),
            pattern = "^process-.*\\.rds$",
            recursive = TRUE
        ),
        character()
    )
    expect_identical(
        list.files(
            file.path(store_dir, "extracts"),
            pattern = "\\.parquet$",
            recursive = TRUE
        ),
        character()
    )
    s <- EsgStore$new(store_dir)
    on.exit(try(s$close(), silent = TRUE), add = TRUE)
    ext_rows <- store__read_table(s, "extraction_result")
    expect_gt(nrow(ext_rows), optin$summary[scope == "extracts"]$pruned_items)
    expect_true(all(ext_rows$storage_state == "pruned"))
    expect_true(all(!is.na(ext_rows$pruned_at)))
    s$close()
})

test_that("shift_prune() supports EsgStore, ShiftRun, ShiftBatch targets and CLI shift prune", {
    skip_on_cran()

    tmp <- withr::local_tempdir()
    test_local_serial_source_apply()
    fix <- repro_test__future_fixture(
        tmp,
        future_years = 2060L,
        hist_year = 2019L,
        n_hist_years = 1L,
        frequency = "day"
    )
    shift_test__mock_collect(fix$docs)
    tr <- daily_transform("epwshiftr", variables = "temperature")
    store_dir <- file.path(tmp, "store")

    b_a <- suppressWarnings(shift_epw_future(
        sites = fix$site,
        climate = fix$climate,
        periods = list(`2060s` = 2060L),
        transform = tr,
        reference = shift_reference(2019L),
        dir = file.path(tmp, "out-a"),
        store = store_dir,
        control = shift_control(strict = FALSE, keep_internal_outputs = TRUE),
        ui = shift_ui("none")
    ))
    b_b <- suppressWarnings(shift_epw_future(
        sites = fix$site,
        climate = fix$climate,
        periods = list(`2060s` = 2060L),
        transform = tr,
        reference = shift_reference(2019L),
        dir = file.path(tmp, "out-b"),
        store = store_dir,
        control = shift_control(
            strict = FALSE,
            keep_internal_outputs = TRUE,
            extraction_method = "bilinear"
        ),
        ui = shift_ui("none")
    ))

    out_a <- store_abs_path(
        shift_outputs(b_a, refresh = FALSE)$path[[1L]],
        root = store_dir
    )
    out_b <- store_abs_path(
        shift_outputs(b_b, refresh = FALSE)$path[[1L]],
        root = store_dir
    )

    # ShiftRun target prunes only its own internal output, leaving sibling intact.
    res_run <- shift_prune(
        b_a@meta$children[[1L]],
        scope = "exported_outputs",
        dry_run = FALSE
    )
    expect_identical(res_run$summary$pruned_items[[1L]], 1L)
    expect_false(file.exists(out_a))
    expect_true(file.exists(out_b))

    # Open EsgStore handle remains open after shift_prune().
    open_store <- EsgStore$new(store_dir)
    on.exit(try(open_store$close(), silent = TRUE), add = TRUE)
    res_store <- shift_prune(open_store, dry_run = TRUE)
    expect_true(ddb_is_valid(store__conn(open_store)))
    expect_true(res_store$dry_run)
    open_store$close()

    # Non-existent store fails without creating directories.
    missing_store <- file.path(tmp, "does-not-exist")
    expect_error(shift_prune(missing_store), "No existing store manifest")
    expect_false(dir.exists(missing_store))

    # CLI help, dry-run JSON, scoped --apply --no-compact, and usage error exit codes.
    help_res <- epwshiftr_cli(c("help", "shift", "prune"), exit = FALSE)
    expect_identical(help_res$status, 0L)

    cli_preview <- epwshiftr_cli(
        c("--store", store_dir, "--json", "shift", "prune"),
        exit = FALSE
    )
    expect_identical(cli_preview$status, 0L)
    expect_true(cli_preview$result$dry_run)

    cli_apply <- epwshiftr_cli(
        c(
            "--store",
            store_dir,
            "--json",
            "shift",
            "prune",
            "--batch",
            b_b@ids$batch_id,
            "--apply",
            "--scope",
            "exported_outputs",
            "--no-compact"
        ),
        exit = FALSE
    )
    expect_identical(cli_apply$status, 0L)
    expect_false(cli_apply$result$dry_run)
    expect_false(cli_apply$result$compacted)
    expect_false(file.exists(out_b))

    bad_scope <- epwshiftr_cli(
        c(
            "--store",
            store_dir,
            "--quiet",
            "shift",
            "prune",
            "--scope",
            "bogus"
        ),
        exit = FALSE
    )
    expect_identical(bad_scope$status, 2L)

    bad_age <- epwshiftr_cli(
        c(
            "--store",
            store_dir,
            "--quiet",
            "shift",
            "prune",
            "--older-than",
            "not-an-age"
        ),
        exit = FALSE
    )
    expect_identical(bad_age$status, 2L)

    both_targets <- epwshiftr_cli(
        c(
            "--store",
            store_dir,
            "--quiet",
            "shift",
            "prune",
            "--run",
            "r1",
            "--batch",
            "b1"
        ),
        exit = FALSE
    )
    expect_identical(both_targets$status, 2L)

    empty_scope <- epwshiftr_cli(
        c(
            "--store",
            store_dir,
            "--quiet",
            "shift",
            "prune",
            "--scope",
            ""
        ),
        exit = FALSE
    )
    expect_identical(empty_scope$status, 2L)

    # Duplicate CLI --scope values deduplicate cleanly without overwriting results.
    dup_tmp <- file.path(store_dir, "tmp", "dup.tmp")
    dir.create(dirname(dup_tmp), recursive = TRUE, showWarnings = FALSE)
    writeLines("dup", dup_tmp)
    dup_cli <- epwshiftr_cli(
        c(
            "--store",
            store_dir,
            "--json",
            "shift",
            "prune",
            "--scope",
            "tmp,tmp",
            "--apply"
        ),
        exit = FALSE
    )
    expect_identical(dup_cli$status, 0L)
    expect_identical(dup_cli$result$summary$pruned_items[[1L]], 1L)
    expect_false(file.exists(dup_tmp))

    # Public CLI invocation with --run selects and previews a single run cleanly.
    run_id_target <- b_b@meta$children[[1L]]@ids$run_id
    run_cli_res <- epwshiftr_cli(
        c(
            "--store",
            store_dir,
            "--json",
            "shift",
            "prune",
            "--run",
            run_id_target
        ),
        exit = FALSE
    )
    expect_identical(run_cli_res$status, 0L)
    expect_true(isTRUE(run_cli_res$result$dry_run))
    expect_identical(run_cli_res$result$target, paste0("run:", run_id_target))

    wrong_run <- epwshiftr_cli(
        c(
            "--store",
            store_dir,
            "--quiet",
            "shift",
            "prune",
            "--run",
            b_b@ids$batch_id
        ),
        exit = FALSE
    )
    expect_identical(wrong_run$status, 2L)

    wrong_batch <- epwshiftr_cli(
        c(
            "--store",
            store_dir,
            "--quiet",
            "shift",
            "prune",
            "--batch",
            b_b@meta$children[[1L]]@ids$run_id
        ),
        exit = FALSE
    )
    expect_identical(wrong_batch$status, 2L)

    empty_dir <- file.path(tmp, "empty-store-dir")
    dir.create(empty_dir, recursive = TRUE, showWarnings = FALSE)
    no_manifest <- epwshiftr_cli(
        c(
            "--store",
            empty_dir,
            "--quiet",
            "shift",
            "prune",
            "--run",
            "r-missing"
        ),
        exit = FALSE
    )
    expect_identical(no_manifest$status, 1L)
    expect_false(file.exists(file.path(empty_dir, "manifest.duckdb")))

    rendered <- capture.output(
        human_res <- epwshiftr_cli(
            c("--store", store_dir, "shift", "prune"),
            exit = FALSE
        ),
        type = "message"
    )
    expect_identical(human_res$status, 0L)
    expect_true(any(grepl("Shift store prune", rendered, fixed = TRUE)))
})

test_that("shift_prune() protects waiting standalone morphs, shared outputs, tmp deliveries, and downloader jobs", {
    skip_on_cran()

    tmp <- withr::local_tempdir()
    test_local_serial_source_apply()
    fix <- repro_test__future_fixture(
        tmp,
        future_years = 2060L,
        hist_year = 2019L,
        n_hist_years = 1L,
        frequency = "day"
    )
    shift_test__mock_collect(fix$docs)
    tr <- daily_transform("epwshiftr", variables = "temperature")
    store_dir <- file.path(tmp, "store")

    # 1. Standalone waiting shift_morph() preserves morph_parquet until shift_write().
    clim <- suppressWarnings(shift_extract(
        fix$climate,
        sites = fix$site,
        years = list(historical = 2019L, ssp585 = 2060L),
        variables = "tas",
        extraction_method = "nearest",
        acquisition = "http",
        store = store_dir,
        ui = shift_ui("none")
    ))
    morphed <- suppressWarnings(shift_morph(
        clim,
        baseline = fix$site,
        transform = tr,
        reference = shift_reference(2019L),
        ui = shift_ui("none")
    ))
    before_write <- shift_prune(store_dir, dry_run = FALSE)
    expect_identical(
        before_write$summary[scope == "morph_parquet"]$pruned_items,
        0L
    )
    tmp_delivery <- file.path(store_dir, "tmp", "delivery")
    written <- suppressWarnings(shift_write(
        morphed,
        export_dir = tmp_delivery,
        ui = shift_ui("none")
    ))
    written_epw <- shift_outputs(written)$export_path[[1L]]
    expect_true(file.exists(written_epw))

    # Deliveries placed inside store/tmp/ must never be deleted by tmp cleanup.
    after_write <- shift_prune(store_dir, dry_run = FALSE)
    expect_identical(
        after_write$summary[scope == "morph_parquet"]$pruned_items,
        1L
    )
    expect_true(file.exists(written_epw))

    # 2. Shared internal EPW requires ALL referencing dual-copy runs' exports,
    #    and run-scoped pruning of an external-only sibling leaves internal EPWs intact.
    store_shared <- file.path(tmp, "store-shared")
    b1 <- suppressWarnings(shift_epw_future(
        sites = fix$site,
        climate = fix$climate,
        periods = list(`2060s` = 2060L),
        transform = tr,
        reference = shift_reference(2019L),
        dir = file.path(tmp, "exp-1"),
        store = store_shared,
        control = shift_control(strict = FALSE, keep_internal_outputs = TRUE),
        ui = shift_ui("none")
    ))
    b2 <- suppressWarnings(shift_epw_future(
        sites = fix$site,
        climate = fix$climate,
        periods = list(`2060s` = 2060L),
        transform = tr,
        reference = shift_reference(2019L),
        dir = file.path(tmp, "exp-2"),
        store = store_shared,
        control = shift_control(strict = FALSE, keep_internal_outputs = TRUE),
        ui = shift_ui("none")
    ))
    ext_only <- suppressWarnings(shift_epw_future(
        sites = fix$site,
        climate = fix$climate,
        periods = list(`2060s` = 2060L),
        transform = tr,
        reference = shift_reference(2019L),
        dir = file.path(tmp, "exp-ext-only"),
        store = store_shared,
        control = shift_control(strict = FALSE, keep_internal_outputs = FALSE),
        ui = shift_ui("none")
    ))
    out1 <- shift_outputs(b1, refresh = FALSE)
    out2 <- shift_outputs(b2, refresh = FALSE)
    int_shared <- store_abs_path(out1$path[[1L]], root = store_shared)
    expect_true(file.exists(int_shared))
    expect_true(file.exists(out1$export_path[[1L]]))
    expect_true(file.exists(out2$export_path[[1L]]))

    # Pruning the external-only run must not touch shared internal EPW.
    ext_run_prune <- shift_prune(
        ext_only@meta$children[[1L]],
        scope = "exported_outputs",
        dry_run = FALSE
    )
    expect_identical(ext_run_prune$summary$pruned_items[[1L]], 0L)
    expect_true(file.exists(int_shared))

    # Missing export from b1 must block pruning even though b2's export is valid.
    unlink(out1$export_path[[1L]])
    blocked_shared <- shift_prune(
        store_shared,
        scope = "exported_outputs",
        dry_run = FALSE
    )
    expect_identical(blocked_shared$summary$pruned_items[[1L]], 0L)
    expect_true(file.exists(int_shared))

    # 3. Stale in-memory ShiftBatch handle recovers persisted child run_ids.
    stale_batch <- b2
    stale_batch@meta$children <- list(b2@meta$children[[1L]]@ids)
    # Restore valid exp-1 so both deliveries are intact.
    file.copy(out2$export_path[[1L]], out1$export_path[[1L]], overwrite = TRUE)
    stale_res <- shift_prune(
        stale_batch,
        scope = "exported_outputs",
        dry_run = FALSE
    )
    expect_identical(stale_res$summary$pruned_items[[1L]], 1L)
    expect_false(file.exists(int_shared))

    # Corrupting b1's delivery after shared internal EPW pruning must force
    # public shift_resume(b1) to detect and repair it rather than falsely
    # succeeding from b2's intact delivery, while b2 resumes as a no-op.
    orig_out1_lines <- readLines(out2$export_path[[1L]])
    writeLines("CORRUPTED", out1$export_path[[1L]])
    resumed_b1 <- suppressWarnings(shift_resume(
        b1@meta$children[[1L]],
        ui = shift_ui("none")
    ))
    resumed_b2 <- suppressWarnings(shift_resume(
        b2@meta$children[[1L]],
        ui = shift_ui("none")
    ))
    expect_identical(shift_status(resumed_b1), "completed")
    expect_identical(shift_status(resumed_b2), "completed")
    expect_identical(readLines(out1$export_path[[1L]]), orig_out1_lines)
    expect_identical(readLines(out2$export_path[[1L]]), orig_out1_lines)

    # 4. Active downloader job protects tmp/*.part, orphan_records, and untracked_files.
    part_file <- file.path(store_shared, "tmp", "downloads", "active.part")
    dir.create(dirname(part_file), recursive = TRUE, showWarnings = FALSE)
    writeLines("downloading", part_file)
    dl_db <- file.path(
        store_shared,
        "downloads",
        "_downloader",
        "manifest.duckdb"
    )
    dir.create(dirname(dl_db), recursive = TRUE, showWarnings = FALSE)
    dl_conn <- ddb_connect(dl_db)
    on.exit(
        if (ddb_is_valid(dl_conn)) {
            try(ddb_disconnect(dl_conn, shutdown = TRUE), silent = TRUE)
        },
        add = TRUE
    )
    ddb_exec(
        dl_conn,
        "CREATE TABLE download_job (job_id VARCHAR, status VARCHAR)"
    )
    ddb_exec(
        dl_conn,
        "INSERT INTO download_job VALUES ('dl-1', 'running')"
    )
    ddb_disconnect(dl_conn, shutdown = TRUE)
    dl_guarded <- shift_prune(
        store_shared,
        scope = c("tmp", "orphan_records", "untracked_files"),
        dry_run = FALSE
    )
    expect_gt(dl_guarded$skipped_active, 0L)
    expect_identical(nrow(dl_guarded$items), 0L)
    expect_true(file.exists(part_file))
})

test_that("shift_prune() honors orphan_records cutoff/bytes, zero-mutation dry_run, and cutoff parsing", {
    skip_on_cran()

    tmp <- withr::local_tempdir()
    store_dir <- file.path(tmp, "store")
    s <- EsgStore$new(store_dir)
    on.exit(try(s$close(), silent = TRUE), add = TRUE)

    old_nc <- file.path(store_dir, "downloads", "old.nc")
    fresh_nc <- file.path(store_dir, "downloads", "fresh.nc")
    dir.create(dirname(old_nc), recursive = TRUE, showWarnings = FALSE)
    writeBin(as.raw(1:20), old_nc)
    writeBin(as.raw(1:10), fresh_nc)
    Sys.setFileTime(old_nc, Sys.time() - 7200)
    old_id <- s$register_artifact("netcdf", old_nc)
    fresh_id <- s$register_artifact("netcdf", fresh_nc)
    store__replace_rows(
        s,
        "esg_file",
        data.frame(
            file_key = c("fk-old", "fk-fresh"),
            filename = c("old.nc", "fresh.nc"),
            local_path = c(
                store_rel_path(old_nc, root = store_dir),
                store_rel_path(fresh_nc, root = store_dir)
            ),
            local_artifact_id = c(old_id, fresh_id),
            stringsAsFactors = FALSE
        ),
        "file_key"
    )
    s$close()

    # Zero-mutation dry_run leaves an unused subdirectory absent and manifest intact.
    unlink(file.path(store_dir, "dicts"), recursive = TRUE, force = TRUE)
    db_path <- file.path(store_dir, "manifest.duckdb")
    db_size_before <- file.info(db_path)$size
    dry_orphan <- shift_prune(
        store_dir,
        scope = "orphan_records",
        dry_run = TRUE,
        older_than = "1h"
    )
    expect_false(dir.exists(file.path(store_dir, "dicts")))
    expect_identical(file.info(db_path)$size, db_size_before)
    expect_identical(dry_orphan$summary$items[[1L]], 1L)
    expect_identical(dry_orphan$summary$bytes[[1L]], 20)

    # Apply removes only the old orphan and reports exact non-zero pruned_bytes.
    app_orphan <- shift_prune(
        store_dir,
        scope = "orphan_records",
        dry_run = FALSE,
        older_than = "1h"
    )
    expect_identical(app_orphan$summary$pruned_items[[1L]], 1L)
    expect_identical(app_orphan$summary$pruned_bytes[[1L]], 20)
    expect_false(file.exists(old_nc))
    expect_true(file.exists(fresh_nc))

    # Cutoff parsing through public shift_prune(): difftime units, POSIXlt
    # timezone preservation, uppercase durations, ISO offsets, and strict errors.
    dt_cut <- shift_prune(
        store_dir,
        scope = "tmp",
        older_than = as.difftime(2, units = "days")
    )$older_than
    diff_secs <- as.numeric(difftime(Sys.time(), dt_cut, units = "secs"))
    expect_true(diff_secs > 170000 && diff_secs < 175000)

    lt_val <- as.POSIXlt("2026-01-01 08:00:00", tz = "Asia/Shanghai")
    lt_cut <- shift_prune(
        store_dir,
        scope = "tmp",
        older_than = lt_val
    )$older_than
    expect_identical(
        format(lt_cut, "%Y-%m-%d %H:%M:%S", tz = "UTC"),
        "2026-01-01 00:00:00"
    )

    h24_cut <- shift_prune(
        store_dir,
        scope = "tmp",
        older_than = "24H"
    )$older_than
    h24_secs <- as.numeric(difftime(Sys.time(), h24_cut, units = "secs"))
    expect_true(h24_secs > 85000 && h24_secs < 87500)

    off_cut <- shift_prune(
        store_dir,
        scope = "tmp",
        older_than = "2026-01-01T08:00:00+08:00"
    )$older_than
    expect_identical(
        format(off_cut, "%Y-%m-%d %H:%M:%S", tz = "UTC"),
        "2026-01-01 00:00:00"
    )

    expect_error(shift_prune(
        store_dir,
        scope = "tmp",
        older_than = "2026-01-01foo"
    ))
    expect_error(shift_prune(
        store_dir,
        scope = "tmp",
        older_than = "2026-01-01T34:00:00"
    ))
    expect_error(shift_prune(
        store_dir,
        scope = "tmp",
        older_than = "2026-02-30"
    ))
})

test_that("shift_prune() enforces symlink containment, literal unlink, standalone isolation/resume, and imported extract ownership", {
    skip_on_cran()

    tmp <- withr::local_tempdir()
    test_local_serial_source_apply()
    fix <- repro_test__future_fixture(
        tmp,
        future_years = 2060L,
        hist_year = 2019L,
        n_hist_years = 1L,
        frequency = "day"
    )
    shift_test__mock_collect(fix$docs)
    tr <- daily_transform("epwshiftr", variables = "temperature")

    # 1. Empty DuckDB database without store_meta must fail apply without
    # initializing store tables or deleting tmp/ files.
    empty_db_dir <- file.path(tmp, "empty-ddb-store")
    dir.create(
        file.path(empty_db_dir, "tmp"),
        recursive = TRUE,
        showWarnings = FALSE
    )
    empty_tmp_file <- file.path(empty_db_dir, "tmp", "keep.tmp")
    writeLines("keep", empty_tmp_file)
    empty_conn <- ddb_connect(file.path(empty_db_dir, "manifest.duckdb"))
    ddb_disconnect(empty_conn, shutdown = TRUE)
    expect_error(
        shift_prune(empty_db_dir, scope = "tmp", dry_run = FALSE),
        "missing"
    )
    expect_true(file.exists(empty_tmp_file))

    # 2. Symlinked directory outside tmp/ and literal bracket filenames.
    store_dir <- file.path(tmp, "store-misc")
    s <- EsgStore$new(store_dir)
    on.exit(try(s$close(), silent = TRUE), add = TRUE)
    ext_target_dir <- file.path(tmp, "outside-secret")
    dir.create(ext_target_dir, recursive = TRUE, showWarnings = FALSE)
    secret_file <- file.path(ext_target_dir, "secret.txt")
    writeLines("do-not-delete", secret_file)
    dir.create(
        file.path(store_dir, "tmp"),
        recursive = TRUE,
        showWarnings = FALSE
    )
    sym_link <- file.path(store_dir, "tmp", "escape-link")
    sym_ok <- suppressWarnings(file.symlink(ext_target_dir, sym_link))

    bracket_old <- file.path(store_dir, "tmp", "data[1].nc")
    literal_fresh <- file.path(store_dir, "tmp", "data1.nc")
    writeBin(as.raw(1:8), bracket_old)
    writeBin(as.raw(1:8), literal_fresh)
    Sys.setFileTime(bracket_old, Sys.time() - 7200)

    # Also test extraction_plan reference protects orphan file_catalog records.
    plan_nc <- file.path(store_dir, "downloads", "plan-ref.nc")
    dir.create(dirname(plan_nc), recursive = TRUE, showWarnings = FALSE)
    writeBin(as.raw(1:12), plan_nc)
    plan_art <- s$register_artifact("netcdf", plan_nc)
    store__replace_rows(
        s,
        "esg_file",
        data.frame(
            file_key = "fk-ext-ref",
            filename = "plan-ref.nc",
            local_path = store_rel_path(plan_nc, root = store_dir),
            local_artifact_id = plan_art,
            stringsAsFactors = FALSE
        ),
        "file_key"
    )
    store__replace_rows(
        s,
        "extraction_plan",
        data.frame(
            plan_id = "ep-keep",
            query_id = "q-gone",
            file_key = "fk-ext-ref",
            site_id = "s1",
            variable_id = "tas",
            status = "ready",
            stringsAsFactors = FALSE
        ),
        "plan_id"
    )
    s$close()

    misc_res <- shift_prune(
        store_dir,
        scope = c("tmp", "orphan_records"),
        dry_run = FALSE,
        older_than = "1h"
    )
    expect_false(file.exists(bracket_old))
    expect_true(file.exists(literal_fresh))
    expect_true(file.exists(plan_nc))
    if (isTRUE(sym_ok)) {
        expect_true(file.exists(secret_file))
    }

    # 3. Standalone staged workflow: reference extract pruning, failed write
    # preservation for shift_resume(), run isolation, downloads/ delivery safety,
    # and internal-only standalone run protection.
    store_st <- file.path(tmp, "store-staged")
    clim <- suppressWarnings(shift_extract(
        fix$climate,
        sites = fix$site,
        years = list(historical = 2019L, ssp585 = 2060L),
        variables = "tas",
        extraction_method = "nearest",
        acquisition = "http",
        store = store_st,
        ui = shift_ui("none")
    ))
    morphed <- suppressWarnings(shift_morph(
        clim,
        baseline = fix$site,
        transform = tr,
        reference = shift_reference(2019L),
        ui = shift_ui("none")
    ))

    # Standalone morph run with scope = "extracts" sees both future & reference Parquets.
    morph_run <- shift_get(morphed, store = store_st)
    ext_preview <- shift_prune(
        morph_run,
        scope = "extracts",
        dry_run = TRUE
    )
    expect_identical(ext_preview$summary$items[[1L]], 2L)

    # Fail a public shift_write() export -> morph_parquet kept; after resolving the
    # failure via public shift_resume(), superseded failed step must not pin it.
    block_export <- file.path(tmp, "blocking-export-file")
    writeLines("not-a-directory", block_export)
    expect_error(
        suppressWarnings(shift_write(
            morphed,
            export_dir = block_export,
            ui = shift_ui("none")
        ))
    )
    fail_prune <- shift_prune(
        store_st,
        scope = "morph_parquet",
        dry_run = FALSE
    )
    expect_identical(fail_prune$summary$pruned_items[[1L]], 0L)

    s_st <- EsgStore$new(store_st)
    on.exit(try(s_st$close(), silent = TRUE), add = TRUE)
    failed_runs <- store_catalog__read_where(
        store__conn(s_st),
        "shift_run",
        list(status = "failed")
    )
    expect_true(nrow(failed_runs) >= 1L)
    failed_rid <- failed_runs$run_id[[1L]]
    s_st$close()

    unlink(block_export)
    resumed_w <- suppressWarnings(shift_resume(
        failed_rid,
        store = store_st,
        ui = shift_ui("none")
    ))
    expect_identical(shift_status(resumed_w), "written")
    expect_identical(
        shift_status(shift_get(failed_rid, store = store_st)),
        "completed"
    )

    dl_export_dir <- file.path(store_st, "downloads", "custom-epw")
    w_dl <- suppressWarnings(shift_write(
        morphed,
        export_dir = dl_export_dir,
        ui = shift_ui("none")
    ))
    w_dl_epw <- shift_outputs(w_dl)$export_path[[1L]]
    expect_true(file.exists(w_dl_epw))

    # Separate standalone internal-only write (dir = "outputs/alt-epw") on same morph.
    w_int <- suppressWarnings(shift_write(
        morphed,
        dir = "outputs/alt-epw",
        ui = shift_ui("none")
    ))
    w_int_epw <- store_abs_path(
        shift_outputs(w_int)$path[[1L]],
        root = store_st
    )
    expect_true(file.exists(w_int_epw))

    # Run-scoped prune preview on w_dl selects only w_dl's output_id, never w_int's.
    w_dl_preview <- shift_prune(
        shift_get(w_dl, store = store_st),
        scope = "exported_outputs",
        dry_run = TRUE
    )
    expect_identical(
        w_dl_preview$items$id,
        shift_outputs(w_dl)$output_id[[1L]]
    )
    expect_false(
        shift_outputs(w_int)$output_id[[1L]] %in% w_dl_preview$items$id
    )

    # untracked_files must NOT delete standalone EPW deliveries placed in downloads/.
    dl_check <- shift_prune(
        store_st,
        scope = c("exported_outputs", "untracked_files"),
        dry_run = FALSE
    )
    expect_true(file.exists(w_dl_epw))
    expect_true(file.exists(w_int_epw))

    # Superseded failed step on completed resumed run no longer blocks morph_parquet.
    after_resume_prune <- shift_prune(
        store_st,
        scope = "morph_parquet",
        dry_run = FALSE
    )
    expect_identical(after_resume_prune$summary$pruned_items[[1L]], 1L)

    # 4. Partial waiting morph case check: an unwritten sibling result/case under
    # the same waiting morph_id must stay protected when another case has an EPW.
    store_mc <- file.path(tmp, "store-multicase")
    clim_mc <- suppressWarnings(shift_extract(
        fix$climate,
        sites = fix$site,
        years = list(historical = 2019L, ssp585 = 2060L),
        variables = "tas",
        extraction_method = "nearest",
        acquisition = "http",
        store = store_mc,
        ui = shift_ui("none")
    ))
    morph_mc <- suppressWarnings(shift_morph(
        clim_mc,
        baseline = fix$site,
        transform = tr,
        reference = shift_reference(2019L),
        ui = shift_ui("none")
    ))
    # Omit export_dir so shift_run stays in "waiting" status (auto_complete = FALSE).
    w_mc <- suppressWarnings(shift_write(
        morph_mc,
        ui = shift_ui("none")
    ))
    mc_mid <- morph_mc@ids$morph_id
    pq2 <- file.path(
        store_mc,
        "outputs",
        "epw-morph",
        mc_mid,
        "unwritten.parquet"
    )
    dir.create(dirname(pq2), recursive = TRUE, showWarnings = FALSE)
    writeBin(as.raw(1:16), pq2)
    s_mc <- EsgStore$new(store_mc)
    on.exit(try(s_mc$close(), silent = TRUE), add = TRUE)
    pq2_art <- s_mc$register_artifact("output", pq2)
    store__replace_rows(
        s_mc,
        "epw_morph_result",
        data.frame(
            result_id = "res-unwritten",
            morph_id = mc_mid,
            case_id = "case-unwritten",
            artifact_id = pq2_art,
            output_path = store_rel_path(pq2, root = store_mc),
            row_count = 8760L,
            storage_state = "internal",
            stringsAsFactors = FALSE
        ),
        "result_id"
    )
    s_mc$close()
    mc_prune <- shift_prune(
        store_mc,
        scope = "morph_parquet",
        dry_run = FALSE
    )
    expect_identical(mc_prune$summary$pruned_items[[1L]], 1L)
    expect_true(file.exists(pq2))
    expect_identical(
        length(list.files(
            file.path(store_mc, "outputs", "epw-morph"),
            pattern = "\\.parquet$",
            recursive = TRUE
        )),
        1L
    )

    # 5. Zero-copy imported extracts nested under the importing parent store's
    # extracts/ subtree must still be protected via import receipt metadata.
    parent_store <- file.path(tmp, "parent-ext-store")
    child_store <- file.path(parent_store, "extracts", "worker")
    nc_dir <- file.path(tmp, "exchange-nc")
    dir.create(nc_dir, recursive = TRUE, showWarnings = FALSE)
    nc_part <- file.path(nc_dir, "part-a.nc")
    writer <- cmip6_fixture__write
    environment(writer) <- new.env(parent = environment(writer))
    environment(writer)$cf_time__year_days <- function(...) 1L
    writer(nc_part, 2060L)
    nc <- RNetCDF::open.nc(nc_part, write = TRUE)
    RNetCDF::var.put.nc(nc, "time", 0.5)
    RNetCDF::var.put.nc(nc, "time_bnds", matrix(c(0, 1), nrow = 2L))
    RNetCDF::close.nc(nc)
    ex_files <- esgf_test__file_result(esgf_test__file_docs(nc_part))
    ex_sites <- data.frame(site_id = "s1", lon = 103.98, lat = 1.37)

    ps <- EsgStore$new(parent_store)
    on.exit(try(ps$close(), silent = TRUE), add = TRUE)
    q_ex <- ps$add_files(ex_files)
    ps$plan_regions(q_ex, ex_sites, c("2060-01-01", "2060-01-02T23:59:59Z"))
    plan_ids <- ps$query("SELECT plan_id FROM extraction_plan")$plan_id
    plan_rcpt <- ps$export_plans(plan_ids, file.path(tmp, "ext-plans.json"))

    cs <- EsgStore$new(child_store)
    on.exit(try(cs$close(), silent = TRUE), add = TRUE)
    cs$import_plans(plan_rcpt$path, plan_rcpt$checksum, plan_rcpt$query_paths)
    cs$extract(plan_ids)
    rcpt <- cs$export_extracts(plan_ids, file.path(tmp, "ext-receipt.json"))
    expect_true(length(rcpt$artifact_paths) >= 1L)
    child_pq <- rcpt$artifact_paths[[1L]]
    expect_true(startsWith(
        normalizePath(child_pq, winslash = "/", mustWork = FALSE),
        normalizePath(
            file.path(parent_store, "extracts"),
            winslash = "/",
            mustWork = FALSE
        )
    ))
    cs$close()
    ps$import_extracts(rcpt$path, rcpt$checksum, rcpt$artifact_paths)
    ps$close()
    parent_ext_prune <- shift_prune(
        parent_store,
        scope = "extracts",
        dry_run = FALSE
    )
    expect_identical(parent_ext_prune$summary$pruned_items[[1L]], 0L)
    expect_true(file.exists(child_pq))
})

test_that("shift_prune() blocks symlinked roots and external download/process symlinks", {
    skip_on_cran()
    skip_on_os("windows")

    tmp <- withr::local_tempdir()
    store_dir <- file.path(tmp, "store")
    s <- EsgStore$new(store_dir)
    on.exit(try(s$close(), silent = TRUE), add = TRUE)
    s$close()

    ext_tmp <- file.path(tmp, "ext-tmp")
    dir.create(ext_tmp, recursive = TRUE, showWarnings = FALSE)
    ext_tmp_file <- file.path(ext_tmp, "keep.part")
    writeLines("outside-tmp", ext_tmp_file)
    unlink(file.path(store_dir, "tmp"), recursive = TRUE, force = TRUE)
    expect_true(file.symlink(ext_tmp, file.path(store_dir, "tmp")))

    ext_proc <- file.path(tmp, "ext-proc")
    dir.create(ext_proc, recursive = TRUE, showWarnings = FALSE)
    ext_proc_rds <- file.path(ext_proc, "process-outside.rds")
    saveRDS(list(keep = TRUE), ext_proc_rds)
    dir.create(
        file.path(store_dir, "outputs", "epw-morph"),
        recursive = TRUE,
        showWarnings = FALSE
    )
    expect_true(file.symlink(
        ext_proc,
        file.path(store_dir, "outputs", "epw-morph", "sym-morph")
    ))

    ext_dl <- file.path(tmp, "outside.nc")
    writeBin(as.raw(1:8), ext_dl)
    dl_dir <- file.path(store_dir, "downloads")
    dir.create(dl_dir, recursive = TRUE, showWarnings = FALSE)
    expect_true(file.symlink(ext_dl, file.path(dl_dir, "linked-out.nc")))
    stray_dl <- file.path(dl_dir, "stray.tmp")
    writeLines("stray", stray_dl)

    res <- shift_prune(
        store_dir,
        scope = c("tmp", "morph_process", "untracked_files"),
        dry_run = FALSE
    )
    expect_identical(
        res$summary[res$summary$scope == "tmp"]$pruned_items[[1L]],
        0L
    )
    expect_identical(
        res$summary[res$summary$scope == "morph_process"]$pruned_items[[1L]],
        0L
    )
    expect_identical(
        res$summary[res$summary$scope == "untracked_files"]$pruned_items[[1L]],
        1L
    )
    expect_true(file.exists(ext_tmp_file))
    expect_true(file.exists(ext_proc_rds))
    expect_true(file.exists(ext_dl))
    expect_false(file.exists(stray_dl))
})

test_that("shift_prune() protects aliased deliveries, resumable steps, active observed plans, and shared NetCDFs", {
    skip_on_cran()

    tmp <- withr::local_tempdir()
    test_local_serial_source_apply()
    fix <- repro_test__future_fixture(
        tmp,
        future_years = 2060L,
        hist_year = 2019L,
        n_hist_years = 1L,
        frequency = "day"
    )
    shift_test__mock_collect(fix$docs)
    tr <- daily_transform("epwshiftr", variables = "temperature")
    store_dir <- file.path(tmp, "store")

    clim <- suppressWarnings(shift_extract(
        fix$climate,
        sites = fix$site,
        years = list(historical = 2019L, ssp585 = 2060L),
        variables = "tas",
        extraction_method = "nearest",
        acquisition = "http",
        store = store_dir,
        ui = shift_ui("none")
    ))
    morphed <- suppressWarnings(shift_morph(
        clim,
        baseline = fix$site,
        transform = tr,
        reference = shift_reference(2019L),
        ui = shift_ui("none")
    ))
    outs_int <- suppressWarnings(shift_write(
        morphed,
        ui = shift_ui("none")
    ))
    outs_dual <- suppressWarnings(shift_write(
        outs_int,
        export_dir = file.path(tmp, "exp-dual"),
        ui = shift_ui("none")
    ))
    oid1 <- outs_dual@meta$outputs$output_id[[1L]]
    int_epw <- store_abs_path(
        outs_dual@meta$outputs$path[[1L]],
        root = store_dir
    )
    expect_true(file.exists(int_epw))

    s <- EsgStore$new(store_dir)
    on.exit(try(s$close(), silent = TRUE), add = TRUE)

    # 1. Resumable failed write_epw run protects morph_parquet despite sibling EPW.
    store__replace_rows(
        s,
        "shift_run",
        data.frame(
            run_id = "run-fail-write",
            task = "write_epw",
            current_stage = "write_epw",
            status = "failed",
            morph_id = morphed@ids$morph_id,
            stringsAsFactors = FALSE
        ),
        "run_id"
    )
    s$close()
    res_fail_w <- shift_prune(
        store_dir,
        scope = "morph_parquet",
        dry_run = FALSE
    )
    expect_identical(res_fail_w$summary$pruned_items[[1L]], 0L)
    expect_true(
        length(list.files(
            file.path(store_dir, "outputs", "epw-morph"),
            pattern = "\\.parquet$",
            recursive = TRUE
        )) >=
            1L
    )

    # 2. Resumable failed export_epw run produced via public shift_write()
    # failure protects referenced internal EPW.
    conflict_dir <- file.path(tmp, "conflict-export-file")
    writeLines("not-a-directory", conflict_dir)
    expect_error(
        suppressWarnings(shift_write(
            outs_dual,
            export_dir = conflict_dir,
            ui = shift_ui("none")
        ))
    )
    res_fail_e <- shift_prune(
        store_dir,
        scope = "exported_outputs",
        dry_run = FALSE
    )
    expect_identical(res_fail_e$summary$pruned_items[[1L]], 0L)
    expect_true(file.exists(int_epw))

    # 3. Clear resumable export guard and register another run delivering to
    # int_epw; cross-output delivery aliasing must protect int_epw too.
    s <- EsgStore$new(store_dir)
    ddb_exec(
        store__conn(s),
        paste(
            "DELETE FROM shift_run_step WHERE run_id IN (",
            "SELECT run_id FROM shift_run",
            "WHERE task = 'export_epw' AND status = 'failed'",
            ")"
        )
    )
    ddb_exec(
        store__conn(s),
        "DELETE FROM shift_run WHERE task = 'export_epw' AND status = 'failed'"
    )
    store__replace_rows(
        s,
        "shift_run",
        data.frame(
            run_id = "run-alias-exp",
            task = "export_epw",
            current_stage = "export_epw",
            status = "completed",
            morph_id = morphed@ids$morph_id,
            stringsAsFactors = FALSE
        ),
        "run_id"
    )
    store__replace_rows(
        s,
        "epw_output",
        data.frame(
            output_id = "out-alias-exp",
            morph_id = morphed@ids$morph_id,
            case_id = "alias-case",
            path = store_rel_path(int_epw, root = store_dir),
            export_path = int_epw,
            storage_state = "external",
            stringsAsFactors = FALSE
        ),
        "output_id"
    )
    s$close()
    res_alias <- shift_prune(
        store_dir,
        scope = "exported_outputs",
        dry_run = FALSE
    )
    expect_identical(res_alias$summary$pruned_items[[1L]], 0L)
    expect_true(file.exists(int_epw))

    # 4. Active run observed calibration lineage protects its observed extract.
    s <- EsgStore$new(store_dir)
    obs_pq <- file.path(store_dir, "extracts", "obs-active.parquet")
    dir.create(dirname(obs_pq), recursive = TRUE, showWarnings = FALSE)
    writeBin(as.raw(1:16), obs_pq)
    obs_art <- s$register_artifact("extract", obs_pq)
    store__replace_rows(
        s,
        "shift_run",
        data.frame(
            run_id = "run-act-obs",
            task = "future_epw",
            status = "running",
            morph_id = "morph-act-obs",
            stringsAsFactors = FALSE
        ),
        "run_id"
    )
    store__replace_rows(
        s,
        "epw_morph_observed_reference",
        data.frame(
            morph_id = "morph-act-obs",
            observed_summary_id = "sum-obs-act",
            stringsAsFactors = FALSE
        ),
        "morph_id"
    )
    store__replace_rows(
        s,
        "epw_climate_summary_plan",
        data.frame(
            summary_plan_id = "sp-obs-act",
            summary_id = "sum-obs-act",
            plan_id = "ep-obs-act",
            stringsAsFactors = FALSE
        ),
        "summary_plan_id"
    )
    store__replace_rows(
        s,
        "extraction_result",
        data.frame(
            result_id = "er-obs-act",
            plan_id = "ep-obs-act",
            file_key = "fk-obs-act",
            query_id = "q-obs-act",
            artifact_id = obs_art,
            output_path = store_rel_path(obs_pq, root = store_dir),
            year = 2019L,
            row_count = 365L,
            storage_state = "internal",
            stringsAsFactors = FALSE
        ),
        "result_id"
    )
    s$close()
    res_obs <- shift_prune(
        store_dir,
        scope = "extracts",
        dry_run = FALSE
    )
    expect_true(file.exists(obs_pq))
    expect_true(res_obs$skipped_active >= 1L)

    # 5. Clear active run guard, then test orphaned file_key sharing a NetCDF
    # path with a query-linked file_key: drops orphan metadata only and preserves
    # the physical NetCDF file.
    s <- EsgStore$new(store_dir)
    ddb_exec(
        store__conn(s),
        "DELETE FROM shift_run WHERE run_id = 'run-act-obs'"
    )
    shared_nc <- file.path(store_dir, "downloads", "shared-fk.nc")
    dir.create(dirname(shared_nc), recursive = TRUE, showWarnings = FALSE)
    writeBin(as.raw(1:24), shared_nc)
    shared_art <- s$register_artifact("netcdf", shared_nc)
    shared_rel <- store_rel_path(shared_nc, root = store_dir)
    store__replace_rows(
        s,
        "esg_query",
        data.frame(
            query_id = "q-keep-nc",
            label = "keep",
            stringsAsFactors = FALSE
        ),
        "query_id"
    )
    store__replace_rows(
        s,
        "esg_file",
        data.frame(
            file_key = c("fk-keep-nc", "fk-orphan-shared"),
            filename = c("shared-fk.nc", "shared-fk.nc"),
            local_path = c(shared_rel, shared_rel),
            local_artifact_id = c(shared_art, shared_art),
            stringsAsFactors = FALSE
        ),
        "file_key"
    )
    store__replace_rows(
        s,
        "esg_query_file",
        data.frame(
            link_id = "lnk-keep-nc",
            query_id = "q-keep-nc",
            file_key = "fk-keep-nc",
            stringsAsFactors = FALSE
        ),
        "link_id"
    )
    s$close()
    res_orph <- shift_prune(
        store_dir,
        scope = "orphan_records",
        dry_run = FALSE
    )
    hit_sh <- res_orph$items[res_orph$items$id == "fk-orphan-shared"]
    expect_identical(nrow(hit_sh), 1L)
    expect_true(isTRUE(hit_sh$pruned[[1L]]))
    expect_identical(hit_sh$size[[1L]], 0)
    expect_true(file.exists(shared_nc))
})

test_that("shift_prune() enforces pruned process reuse, multi-year Parquet, and shared-artifact invariants", {
    skip_on_cran()

    tmp <- withr::local_tempdir()
    test_local_serial_source_apply()
    fix <- repro_test__future_fixture(
        tmp,
        future_years = 2060L,
        hist_year = 2019L,
        n_hist_years = 1L,
        frequency = "day"
    )
    shift_test__mock_collect(fix$docs)
    tr <- daily_transform("epwshiftr", variables = "temperature")
    store_dir <- file.path(tmp, "store")

    # 1. Pruning morph_process allows subsequent shift_morph() reuse while
    # process_data() reports that process data were pruned.
    clim <- suppressWarnings(shift_extract(
        fix$climate,
        sites = fix$site,
        years = list(historical = 2019L, ssp585 = 2060L),
        variables = "tas",
        extraction_method = "nearest",
        acquisition = "http",
        store = store_dir,
        ui = shift_ui("none")
    ))
    morphed1 <- suppressWarnings(shift_morph(
        clim,
        baseline = fix$site,
        transform = tr,
        reference = shift_reference(2019L),
        ui = shift_ui("none")
    ))
    pr_proc <- shift_prune(store_dir, scope = "morph_process", dry_run = FALSE)
    expect_true(pr_proc$summary$pruned_items[[1L]] >= 1L)
    morphed2 <- suppressWarnings(shift_morph(
        clim,
        baseline = fix$site,
        transform = tr,
        reference = shift_reference(2019L),
        ui = shift_ui("none")
    ))
    expect_identical(morphed2@ids$morph_id, morphed1@ids$morph_id)
    s_proc <- EsgStore$new(store_dir)
    on.exit(try(s_proc$close(), silent = TRUE), add = TRUE)
    expect_error(
        EpwMorpher$new(
            file.path(tmp, "inputs", "SGP_Singapore.epw"),
            store = s_proc
        )$process_data(
            morphed1@ids$morph_id
        ),
        "pruned"
    )
    s_proc$close()

    # 3. Multi-member waiting morph (distinct result_ids with member_count = 2L)
    # prunes both Parquets once both EPW outputs are verified on disk.
    store_my <- file.path(tmp, "store-multi-year")
    s_my <- EsgStore$new(store_my)
    on.exit(try(s_my$close(), silent = TRUE), add = TRUE)
    pq_dir <- file.path(store_my, "outputs", "epw-morph", "m-my")
    epw_dir <- file.path(store_my, "outputs", "future-epw")
    dir.create(pq_dir, recursive = TRUE, showWarnings = FALSE)
    dir.create(epw_dir, recursive = TRUE, showWarnings = FALSE)
    pq1 <- file.path(pq_dir, "c1-2060.parquet")
    pq2 <- file.path(pq_dir, "c1-2061.parquet")
    epw1 <- file.path(epw_dir, "c1-2060.epw")
    epw2 <- file.path(epw_dir, "c1-2061.epw")
    writeBin(as.raw(1:16), pq1)
    writeBin(as.raw(1:16), pq2)
    writeLines("EPW-2060", epw1)
    writeLines("EPW-2061", epw2)
    epw1_art <- s_my$register_artifact("output", epw1)
    epw2_art <- s_my$register_artifact("output", epw2)
    store__replace_rows(
        s_my,
        "shift_run",
        data.frame(
            run_id = "run-my-wait",
            task = "write_epw",
            current_stage = "write_epw",
            status = "waiting",
            morph_id = "m-my",
            stringsAsFactors = FALSE
        ),
        "run_id"
    )
    store__replace_rows(
        s_my,
        "epw_morph_result",
        data.frame(
            result_id = c("res-my-1", "res-my-2"),
            morph_id = c("m-my", "m-my"),
            case_id = c("c1", "c1"),
            output_path = c(
                store_rel_path(pq1, root = store_my),
                store_rel_path(pq2, root = store_my)
            ),
            weather_year = c(2060L, 2061L),
            member_count = c(2L, 2L),
            storage_state = c("internal", "internal"),
            stringsAsFactors = FALSE
        ),
        "result_id"
    )
    store__replace_rows(
        s_my,
        "epw_output",
        data.frame(
            output_id = c("out-my-1", "out-my-2"),
            morph_id = c("m-my", "m-my"),
            case_id = c("c1", "c1"),
            result_id = c("res-my-1", "res-my-2"),
            artifact_id = c(epw1_art, epw2_art),
            path = c(
                store_rel_path(epw1, root = store_my),
                store_rel_path(epw2, root = store_my)
            ),
            weather_year = c(2060L, 2061L),
            member_count = c(2L, 2L),
            storage_state = c("internal", "internal"),
            stringsAsFactors = FALSE
        ),
        "output_id"
    )
    s_my$close()
    res_my <- shift_prune(store_my, scope = "morph_parquet", dry_run = FALSE)
    expect_identical(res_my$summary$pruned_items[[1L]], 2L)
    expect_false(file.exists(pq1))
    expect_false(file.exists(pq2))

    # 4. Shared internal EPW path across distinct output_ids protects an
    # unexported co-owner; deleting completed run's external delivery preserves
    # its morph Parquet.
    store_sh <- file.path(tmp, "store-shared-int")
    s_sh <- EsgStore$new(store_sh)
    on.exit(try(s_sh$close(), silent = TRUE), add = TRUE)
    shared_epw <- file.path(store_sh, "outputs", "future-epw", "shared.epw")
    exp_dir_sh <- file.path(tmp, "exp-sh")
    exp_file_sh <- file.path(exp_dir_sh, "shared.epw")
    pq_comp <- file.path(
        store_sh,
        "outputs",
        "epw-morph",
        "m-comp",
        "c1.parquet"
    )
    dir.create(dirname(shared_epw), recursive = TRUE, showWarnings = FALSE)
    dir.create(exp_dir_sh, recursive = TRUE, showWarnings = FALSE)
    dir.create(dirname(pq_comp), recursive = TRUE, showWarnings = FALSE)
    writeLines("EPW-SHARED", shared_epw)
    file.copy(shared_epw, exp_file_sh, overwrite = TRUE)
    writeBin(as.raw(1:16), pq_comp)
    shared_art <- s_sh$register_artifact("output", shared_epw)
    exp_sha <- store_hash_file(exp_file_sh, "sha256")
    exp_sz <- as.numeric(file.info(exp_file_sh, extra_cols = FALSE)$size)
    store__replace_rows(
        s_sh,
        "shift_run",
        data.frame(
            run_id = c("r-comp-exp", "r-co-owner"),
            task = c("future_epw", "write_epw"),
            status = c("completed", "waiting"),
            morph_id = c("m-comp", "m-co-owner"),
            output_dir = c(exp_dir_sh, NA_character_),
            stringsAsFactors = FALSE
        ),
        "run_id"
    )
    store__replace_rows(
        s_sh,
        "epw_morph_result",
        data.frame(
            result_id = "res-comp",
            morph_id = "m-comp",
            case_id = "c1",
            output_path = store_rel_path(pq_comp, root = store_sh),
            storage_state = "internal",
            stringsAsFactors = FALSE
        ),
        "result_id"
    )
    store__replace_rows(
        s_sh,
        "epw_output",
        data.frame(
            output_id = c("out-comp", "out-co-owner"),
            morph_id = c("m-comp", "m-co-owner"),
            case_id = c("c1", "c1"),
            result_id = c("res-comp", "res-co"),
            artifact_id = c(shared_art, shared_art),
            path = c(
                store_rel_path(shared_epw, root = store_sh),
                store_rel_path(shared_epw, root = store_sh)
            ),
            export_path = c(exp_file_sh, NA_character_),
            export_sha256 = c(exp_sha, NA_character_),
            export_size = c(exp_sz, NA_real_),
            storage_state = c("internal", "internal"),
            stringsAsFactors = FALSE
        ),
        "output_id"
    )
    s_sh$close()
    res_co <- shift_prune(
        store_sh,
        scope = "exported_outputs",
        dry_run = FALSE
    )
    expect_identical(res_co$summary$pruned_items[[1L]], 0L)
    expect_true(file.exists(shared_epw))

    # Remove exported delivery + co-owner while keeping out-comp pointing to the
    # missing export copy so missing-delivery verification protects morph_parquet.
    unlink(exp_file_sh)
    s_sh <- EsgStore$new(store_sh)
    ddb_exec(
        store__conn(s_sh),
        "DELETE FROM epw_output WHERE output_id = 'out-co-owner'"
    )
    s_sh$close()
    res_comp_pq <- shift_prune(
        store_sh,
        scope = "morph_parquet",
        dry_run = FALSE
    )
    expect_identical(res_comp_pq$summary$pruned_items[[1L]], 0L)
    expect_true(file.exists(pq_comp))

    # 5. Active standalone step with run.morph_id = NA protects input_stage_json
    # morph/outputs; sibling failed export_epw without case rows falls back per run.
    s_sh <- EsgStore$new(store_sh)
    store__replace_rows(
        s_sh,
        "shift_run",
        data.frame(
            run_id = c("r-act-step", "r-fail-case", "r-fail-nocase"),
            task = c("export_epw", "export_epw", "export_epw"),
            current_stage = c("export_epw", "export_epw", "export_epw"),
            status = c("running", "failed", "failed"),
            morph_id = c(NA_character_, "m-case", "m-nocase"),
            stringsAsFactors = FALSE
        ),
        "run_id"
    )
    store__replace_rows(
        s_sh,
        "shift_run_step",
        data.frame(
            step_id = "st-act-standalone",
            run_id = "r-act-step",
            ordinal = 1L,
            task = "write_epw",
            input_stage_json = jsonlite::toJSON(
                list(
                    stage = "morphed",
                    ids = list(morph_id = "m-comp"),
                    meta = list(output_ids = "out-act-json")
                ),
                auto_unbox = TRUE
            ),
            status = "running",
            resumable = TRUE,
            stringsAsFactors = FALSE
        ),
        "step_id"
    )
    store__replace_rows(
        s_sh,
        "shift_run_case",
        data.frame(
            run_case_id = "rc-case-1",
            run_id = "r-fail-case",
            case_id = "c-case",
            output_id = "out-case-1",
            stringsAsFactors = FALSE
        ),
        "run_case_id"
    )
    int_nocase <- file.path(store_sh, "outputs", "future-epw", "nocase.epw")
    exp_nocase <- file.path(tmp, "exp-nocase", "nocase.epw")
    dir.create(dirname(exp_nocase), recursive = TRUE, showWarnings = FALSE)
    writeLines("EPW-NOCASE", int_nocase)
    file.copy(int_nocase, exp_nocase, overwrite = TRUE)
    art_nc <- s_sh$register_artifact("output", int_nocase)
    store__replace_rows(
        s_sh,
        "epw_output",
        data.frame(
            output_id = "out-nocase",
            morph_id = "m-nocase",
            case_id = "c-nc",
            artifact_id = art_nc,
            path = store_rel_path(int_nocase, root = store_sh),
            export_path = exp_nocase,
            export_sha256 = store_hash_file(exp_nocase, "sha256"),
            export_size = as.numeric(
                file.info(exp_nocase, extra_cols = FALSE)$size
            ),
            storage_state = "internal",
            stringsAsFactors = FALSE
        ),
        "output_id"
    )
    # Give m-comp a valid output so ONLY the active step guard prevents pruning.
    out_act <- file.path(store_sh, "outputs", "future-epw", "mcomp.epw")
    writeLines("EPW-MCOMP", out_act)
    art_mc <- s_sh$register_artifact("output", out_act)
    store__replace_rows(
        s_sh,
        "epw_output",
        data.frame(
            output_id = "out-act-json",
            morph_id = "m-comp",
            case_id = "c1",
            result_id = "res-comp",
            artifact_id = art_mc,
            path = store_rel_path(out_act, root = store_sh),
            storage_state = "internal",
            stringsAsFactors = FALSE
        ),
        "output_id"
    )
    # Shared-acquisitions registered delivery protection + orphan artifact states.
    sh_deliv <- file.path(
        store_sh,
        "batches",
        "b-done",
        "shared-acquisitions",
        "epw-out",
        "delivered.epw"
    )
    dir.create(dirname(sh_deliv), recursive = TRUE, showWarnings = FALSE)
    writeLines("DELIVERED-IN-SH", sh_deliv)
    s_sh$register_artifact("output", sh_deliv)
    ddb_exec(
        store__conn(s_sh),
        "UPDATE shift_run SET status = 'completed' WHERE run_id = 'r-co-owner'"
    )
    s_sh$close()

    pr_act <- shift_prune(
        store_sh,
        scope = c("morph_parquet", "exported_outputs", "shared_acquisitions"),
        dry_run = FALSE
    )
    expect_identical(sum(pr_act$summary$pruned_items), 0L)
    expect_true(file.exists(pq_comp))
    expect_true(file.exists(int_nocase))
    expect_true(file.exists(sh_deliv))

    # 6. Orphan artifact handling: shared artifact re-homes without deletion while
    # unshared orphan registered artifact is marked "pruned" so validate() agrees.
    store_oa <- file.path(tmp, "store-orphan-art")
    s_oa <- EsgStore$new(store_oa)
    on.exit(try(s_oa$close(), silent = TRUE), add = TRUE)
    sh_nc <- file.path(store_oa, "downloads", "shared-art.nc")
    un_nc <- file.path(store_oa, "downloads", "unshared-art.nc")
    dir.create(dirname(sh_nc), recursive = TRUE, showWarnings = FALSE)
    writeBin(as.raw(1:16), sh_nc)
    writeBin(as.raw(1:16), un_nc)
    sh_aid <- s_oa$register_artifact(
        "netcdf",
        sh_nc,
        file_key = "fk-oa-orphan"
    )
    un_aid <- s_oa$register_artifact("netcdf", un_nc)
    store__replace_rows(
        s_oa,
        "esg_query",
        data.frame(query_id = "q-oa", label = "oa", stringsAsFactors = FALSE),
        "query_id"
    )
    store__replace_rows(
        s_oa,
        "esg_file",
        data.frame(
            file_key = c("fk-oa-live", "fk-oa-orphan", "fk-oa-unshared"),
            filename = c("shared-art.nc", "shared-art.nc", "unshared-art.nc"),
            local_path = c(
                store_rel_path(sh_nc, root = store_oa),
                store_rel_path(sh_nc, root = store_oa),
                store_rel_path(un_nc, root = store_oa)
            ),
            local_artifact_id = c(sh_aid, sh_aid, un_aid),
            stringsAsFactors = FALSE
        ),
        "file_key"
    )
    store__replace_rows(
        s_oa,
        "esg_query_file",
        data.frame(
            link_id = "lnk-oa",
            query_id = "q-oa",
            file_key = "fk-oa-live",
            stringsAsFactors = FALSE
        ),
        "link_id"
    )
    s_oa$close()
    shift_prune(store_oa, scope = "orphan_records", dry_run = FALSE)
    s_oa <- EsgStore$new(store_oa)
    val_oa <- s_oa$validate()
    expect_true(sh_aid %in% val_oa$artifact_id)
    expect_identical(
        val_oa[val_oa$artifact_id == sh_aid]$status[[1L]],
        "available"
    )
    expect_identical(
        val_oa[val_oa$artifact_id == un_aid]$status[[1L]],
        "pruned"
    )
    s_oa$close()
})

test_that("shift_prune() protects unwritten waiting morphs, pending downloads, shared older_than orphans, and ERA5 provenance", {
    skip_on_cran()

    tmp <- withr::local_tempdir()
    test_local_serial_source_apply()

    # 1. Waiting unwritten standalone morph sharing morph_id with a completed
    # run preserves the shared morph Parquet until shift_write() runs.
    fix <- repro_test__future_fixture(
        tmp,
        future_years = 2060L,
        hist_year = 2019L,
        n_hist_years = 1L,
        frequency = "day"
    )
    shift_test__mock_collect(fix$docs)
    tr <- daily_transform("epwshiftr", variables = "temperature")
    store_wait <- file.path(tmp, "store-wait-morph")
    clim_w <- suppressWarnings(shift_extract(
        fix$climate,
        sites = fix$site,
        years = list(historical = 2019L, ssp585 = 2060L),
        variables = "tas",
        extraction_method = "nearest",
        acquisition = "http",
        store = store_wait,
        ui = shift_ui("none")
    ))
    morphed_done <- suppressWarnings(shift_morph(
        clim_w,
        baseline = fix$site,
        transform = tr,
        reference = shift_reference(2019L),
        ui = shift_ui("none")
    ))
    out_done_int <- suppressWarnings(shift_write(
        morphed_done,
        ui = shift_ui("none")
    ))
    suppressWarnings(shift_write(
        out_done_int,
        export_dir = file.path(tmp, "exp-wait-done"),
        ui = shift_ui("none")
    ))
    morphed_waiting <- suppressWarnings(shift_morph(
        clim_w,
        baseline = fix$site,
        transform = tr,
        reference = shift_reference(2019L),
        ui = shift_ui("none")
    ))
    expect_identical(
        shift_status(shift_get(morphed_waiting@ids$run_id, store = store_wait)),
        "waiting"
    )
    pr_wait <- shift_prune(
        store_wait,
        scope = "morph_parquet",
        dry_run = FALSE
    )
    expect_identical(pr_wait$summary$pruned_items[[1L]], 0L)
    expect_true(pr_wait$skipped_active >= 1L)
    expect_true(
        length(list.files(
            file.path(store_wait, "outputs", "epw-morph"),
            pattern = "\\.parquet$",
            recursive = TRUE
        )) >=
            1L
    )
    out_after_wait <- suppressWarnings(shift_write(
        morphed_waiting,
        export_dir = file.path(tmp, "exp-wait-after"),
        ui = shift_ui("none")
    ))
    expect_identical(shift_status(out_after_wait), "written")

    # 2. Morph Parquet protection rejects readback_verified = FALSE and checks
    # all multi-run deliveries (even when epw_output.export_path was updated),
    # while exported_outputs increments skipped_active on active co-owners.
    store_chk <- file.path(tmp, "store-readback-check")
    s_chk <- EsgStore$new(store_chk)
    on.exit(try(s_chk$close(), silent = TRUE), add = TRUE)
    pq_chk <- file.path(store_chk, "outputs", "epw-morph", "m-rb", "r.parquet")
    epw_int_chk <- file.path(store_chk, "outputs", "epw", "rb-int.epw")
    epw_exp1 <- file.path(tmp, "exp-rb-1.epw")
    epw_exp2 <- file.path(tmp, "exp-rb-2.epw")
    dir.create(dirname(pq_chk), recursive = TRUE, showWarnings = FALSE)
    dir.create(dirname(epw_int_chk), recursive = TRUE, showWarnings = FALSE)
    writeBin(as.raw(1:16), pq_chk)
    writeLines("EPW-RB-CONTENT", epw_int_chk)
    file.copy(epw_int_chk, epw_exp1)
    file.copy(epw_int_chk, epw_exp2)
    exp_sha <- store_hash_file(epw_int_chk, "sha256")
    exp_sz <- as.numeric(file.info(epw_int_chk, extra_cols = FALSE)$size)
    art_int_rb <- s_chk$register_artifact("output", epw_int_chk)
    store__replace_rows(
        s_chk,
        "epw_morph_result",
        data.frame(
            result_id = "res-rb",
            morph_id = "m-rb",
            case_id = "case-rb",
            output_path = store_rel_path(pq_chk, root = store_chk),
            storage_state = "internal",
            stringsAsFactors = FALSE
        ),
        "result_id"
    )
    store__replace_rows(
        s_chk,
        "shift_run",
        data.frame(
            run_id = c("run-rb-1", "run-rb-2"),
            task = c("future_epw", "export_epw"),
            status = c("completed", "completed"),
            morph_id = c("m-rb", "m-rb"),
            output_dir = c(tmp, tmp),
            stringsAsFactors = FALSE
        ),
        "run_id"
    )
    store__replace_rows(
        s_chk,
        "shift_run_case",
        data.frame(
            run_case_id = c("rc-rb-1", "rc-rb-2"),
            run_id = c("run-rb-1", "run-rb-2"),
            case_id = c("case-rb", "case-rb"),
            output_id = c("out-rb", "out-rb"),
            export_path = c(epw_exp1, epw_exp2),
            stringsAsFactors = FALSE
        ),
        "run_case_id"
    )
    store__replace_rows(
        s_chk,
        "epw_output",
        data.frame(
            output_id = "out-rb",
            morph_id = "m-rb",
            case_id = "case-rb",
            result_id = "res-rb",
            artifact_id = art_int_rb,
            path = store_rel_path(epw_int_chk, root = store_chk),
            export_path = epw_exp2,
            export_sha256 = exp_sha,
            export_size = exp_sz,
            readback_verified = FALSE,
            storage_state = "internal",
            stringsAsFactors = FALSE
        ),
        "output_id"
    )
    s_chk$close()
    pr_rb <- shift_prune(store_chk, scope = "morph_parquet", dry_run = FALSE)
    expect_identical(pr_rb$summary$pruned_items[[1L]], 0L)
    expect_true(file.exists(pq_chk))

    s_chk <- EsgStore$new(store_chk)
    ddb_exec(
        store__conn(s_chk),
        "UPDATE epw_output SET readback_verified = TRUE WHERE output_id = 'out-rb'"
    )
    s_chk$close()
    unlink(epw_exp1)
    pr_miss1 <- shift_prune(
        store_chk,
        scope = "morph_parquet",
        dry_run = FALSE
    )
    expect_identical(pr_miss1$summary$pruned_items[[1L]], 0L)
    expect_true(file.exists(pq_chk))

    # Restore epw_exp1 and add an active co-owner on epw_int_chk -> exported_outputs
    # must protect epw_int_chk and increment skipped_active.
    file.copy(epw_int_chk, epw_exp1)
    s_chk <- EsgStore$new(store_chk)
    store__replace_rows(
        s_chk,
        "shift_run",
        data.frame(
            run_id = "run-rb-active",
            task = "export_epw",
            status = "running",
            morph_id = "m-rb-act",
            stringsAsFactors = FALSE
        ),
        "run_id"
    )
    store__replace_rows(
        s_chk,
        "epw_output",
        data.frame(
            output_id = "out-rb-act",
            morph_id = "m-rb-act",
            case_id = "case-rb",
            artifact_id = art_int_rb,
            path = store_rel_path(epw_int_chk, root = store_chk),
            storage_state = "internal",
            stringsAsFactors = FALSE
        ),
        "output_id"
    )
    s_chk$close()
    pr_co_sk <- shift_prune(
        store_chk,
        scope = "exported_outputs",
        dry_run = FALSE
    )
    expect_identical(pr_co_sk$summary$pruned_items[[1L]], 0L)
    expect_true(pr_co_sk$skipped_active >= 1L)
    expect_true(file.exists(epw_int_chk))

    # 3. Completed/skipped downloader tasks awaiting store$sync_downloads() must
    # not be deleted by untracked_files pruning.
    store_dl <- file.path(tmp, "store-unsynced-dl")
    s_dl <- EsgStore$new(store_dl)
    on.exit(try(s_dl$close(), silent = TRUE), add = TRUE)
    pending_dl <- file.path(store_dl, "downloads", "unsynced.nc")
    extra_dl <- file.path(store_dl, "downloads", "true-stray.nc")
    dir.create(dirname(pending_dl), recursive = TRUE, showWarnings = FALSE)
    writeBin(as.raw(1:16), pending_dl)
    writeBin(as.raw(1:16), extra_dl)
    dl_dir <- file.path(store_dl, "downloads", "_downloader")
    dir.create(dl_dir, recursive = TRUE, showWarnings = FALSE)
    dl_conn <- ddb_connect(
        file.path(dl_dir, "manifest.duckdb"),
        read_only = FALSE
    )
    on.exit(
        if (ddb_is_valid(dl_conn)) {
            suppressWarnings(try(
                ddb_disconnect(dl_conn, shutdown = TRUE),
                silent = TRUE
            ))
        },
        add = TRUE
    )
    ddb_exec(
        dl_conn,
        "CREATE TABLE download_task (task_id VARCHAR PRIMARY KEY, status VARCHAR, target_path VARCHAR)"
    )
    ddb_exec(
        dl_conn,
        sprintf(
            "INSERT INTO download_task (task_id, status, target_path) VALUES ('t-1', 'done', %s)",
            ddb_literal(dl_conn, pending_dl)
        )
    )
    ddb_disconnect(dl_conn, shutdown = TRUE)
    s_dl$close()
    pr_dl <- shift_prune(
        store_dl,
        scope = "untracked_files",
        dry_run = FALSE
    )
    expect_identical(pr_dl$summary$pruned_items[[1L]], 1L)
    expect_true(file.exists(pending_dl))
    expect_false(file.exists(extra_dl))

    # 4. orphan_records with older_than keeps shared NetCDF + surviving artifact
    # protected (including when surviving orphan lacks local_path) and re-homes
    # shared artifact to younger orphans skipped by the age cutoff.
    store_age_orph <- file.path(tmp, "store-orphan-older-than")
    s_ao <- EsgStore$new(store_age_orph)
    on.exit(try(s_ao$close(), silent = TRUE), add = TRUE)
    ao_nc <- file.path(store_age_orph, "downloads", "shared-age.nc")
    ao_old_nc <- file.path(store_age_orph, "downloads", "old-orphan.nc")
    dir.create(dirname(ao_nc), recursive = TRUE, showWarnings = FALSE)
    writeBin(as.raw(1:16), ao_nc)
    writeBin(as.raw(1:16), ao_old_nc)
    old_ts <- as.POSIXct(Sys.time() - 7200, tz = "UTC")
    new_ts <- as.POSIXct(Sys.time(), tz = "UTC")
    Sys.setFileTime(ao_old_nc, old_ts)
    ao_aid <- s_ao$register_artifact(
        "netcdf",
        ao_nc,
        file_key = "fk-ao-old"
    )
    store__replace_rows(
        s_ao,
        "esg_file",
        data.frame(
            file_key = c("fk-ao-old", "fk-ao-new"),
            filename = c("old-orphan.nc", "shared-age.nc"),
            local_path = c(
                store_rel_path(ao_old_nc, root = store_age_orph),
                store_rel_path(ao_nc, root = store_age_orph)
            ),
            local_artifact_id = c(ao_aid, ao_aid),
            updated_at = c(old_ts, new_ts),
            created_at = c(old_ts, new_ts),
            stringsAsFactors = FALSE
        ),
        "file_key"
    )
    ddb_exec(
        store__conn(s_ao),
        "UPDATE esg_file SET local_path = NULL WHERE file_key = 'fk-ao-new'"
    )
    s_ao$close()
    pr_ao <- shift_prune(
        store_age_orph,
        scope = "orphan_records",
        older_than = "30m",
        dry_run = FALSE
    )
    expect_identical(pr_ao$summary$pruned_items[[1L]], 1L)
    expect_identical(pr_ao$items$id[[1L]], "fk-ao-old")
    expect_false(file.exists(ao_old_nc))
    expect_true(file.exists(ao_nc))
    s_ao <- EsgStore$new(store_age_orph)
    rem_ef <- data.table::as.data.table(ddb_read_table(
        store__conn(s_ao),
        "esg_file"
    ))
    rem_art <- store_catalog__read_in(
        store__conn(s_ao),
        "artifact",
        "artifact_id",
        ao_aid
    )
    s_ao$close()
    expect_identical(rem_ef$file_key, "fk-ao-new")
    expect_identical(rem_art$file_key[[1L]], "fk-ao-new")
    expect_identical(rem_art$status[[1L]], "available")

    # 5. Consolidated ERA5 partial-prune & provenance checks:
    # - resume = FALSE refuses silent reuse
    # - secondary source changes (hurs via tdps) and preflight ordering reject
    #   conflicts BEFORE publishing partial recovery files
    # - truncated retained Parquet blocks reuse
    # - cache-backed NetCDF -> hourly Parquet switch reuses unchanged variables
    store_era_p <- file.path(tmp, "store-era-prov")
    s_ep <- EsgStore$new(store_era_p)
    s_ep$close()
    raw_ep_dir <- file.path(store_era_p, "reanalysis")
    dir.create(raw_ep_dir, recursive = TRUE, showWarnings = FALSE)
    tas_ep_nc <- file.path(raw_ep_dir, "tas.nc")
    tdps_ep_nc <- file.path(raw_ep_dir, "tdps.nc")
    ps_ep_nc <- file.path(raw_ep_dir, "ps.nc")
    writeBin(as.raw(1:8), tas_ep_nc)
    writeBin(as.raw(21:28), tdps_ep_nc)
    writeBin(as.raw(31:38), ps_ep_nc)
    site_ep <- shift_site(epw = get_cache_epw(), id = "SIN")
    source_ep <- shift_era5(
        2000L,
        variables = c("ps", "tas", "hurs"),
        access = "cds"
    )
    tdps_val_mode <- "v1"
    local({
        testthat::local_mocked_bindings(
            reanalysis_store__acquire = function(...) {
                list(
                    access = "cds",
                    dataset_id = "reanalysis-era5-single-levels",
                    failures = data.table::data.table()
                )
            },
            reanalysis_store__read_cf_raw = function(
                store,
                site,
                source_variable,
                years,
                product = "single_levels",
                extraction_method = "nearest"
            ) {
                tm <- seq(
                    as.POSIXct("1999-12-31 00:00:00", tz = "UTC"),
                    as.POSIXct("2001-01-01 23:00:00", tz = "UTC"),
                    by = "hour"
                )
                val <- if (identical(source_variable, "ps")) {
                    101325
                } else if (identical(source_variable, "tas")) {
                    298
                } else if (identical(tdps_val_mode, "v1")) {
                    288
                } else {
                    295
                }
                raw_p <- switch(
                    source_variable,
                    ps = ps_ep_nc,
                    tas = tas_ep_nc,
                    tdps = tdps_ep_nc
                )
                pvar <- switch(
                    source_variable,
                    ps = "surface_pressure",
                    tas = "2m_temperature",
                    tdps = "2m_dewpoint_temperature"
                )
                list(
                    data = data.table::data.table(
                        utc_time = tm,
                        value = rep(val, length(tm)),
                        grid_lat = site@lat,
                        grid_lon = site@lon,
                        grid_dist_km = 0
                    ),
                    units = if (identical(source_variable, "ps")) {
                        "Pa"
                    } else {
                        "K"
                    },
                    variable = source_variable,
                    path = raw_p,
                    request_id = paste0(
                        "req-",
                        source_variable,
                        "-",
                        tdps_val_mode
                    ),
                    provider_variable = pvar,
                    requested_years = sort(unique(as.integer(years)))
                )
            }
        )
        clim_ep1 <- suppressWarnings(shift_extract(
            source_ep,
            sites = site_ep,
            store = store_era_p,
            ui = shift_ui("none")
        ))
        orig_tas_sha <- store_hash_file(tas_ep_nc, "sha256")
        cov_ep <- shift_inspect(clim_ep1, "coverage")
        expect_identical(nrow(cov_ep), 3L)
        ps_ep_pid <- cov_ep[cov_ep$variable_id == "ps"]$plan_id[[1L]]
        tas_ep_pid <- cov_ep[cov_ep$variable_id == "tas"]$plan_id[[1L]]
        s_ep <- EsgStore$new(store_era_p)
        fc_ep0 <- store_catalog__read_in(
            store__conn(s_ep),
            "file_catalog",
            "variable_id",
            "tas"
        )
        orig_tas_created <- fc_ep0$created_at[[1L]]
        ext_ps_rows <- store_catalog__read_in(
            store__conn(s_ep),
            "extraction_result",
            "plan_id",
            ps_ep_pid
        )
        ext_tas_rows <- store_catalog__read_in(
            store__conn(s_ep),
            "extraction_result",
            "plan_id",
            tas_ep_pid
        )
        s_ep$close()
        ps_ep_pq <- store_abs_path(
            ext_ps_rows$output_path[[1L]],
            root = store_era_p
        )
        tas_ep_pq <- store_abs_path(
            ext_tas_rows$output_path[[1L]],
            root = store_era_p
        )

        expect_error(
            suppressWarnings(shift_extract(
                source_ep,
                sites = site_ep,
                store = store_era_p,
                resume = FALSE,
                overwrite = FALSE,
                ui = shift_ui("none")
            ))
        )

        # Prune `ps`, mutate secondary `tdps.nc` only -> preflight must abort on
        # `hurs` conflict BEFORE recreating `ps` on disk.
        Sys.setFileTime(ps_ep_pq, Sys.time() - 3600)
        pr_ps <- shift_prune(
            store_era_p,
            scope = "extracts",
            older_than = "10m",
            dry_run = FALSE
        )
        expect_identical(pr_ps$summary$pruned_items[[1L]], 1L)
        expect_false(file.exists(ps_ep_pq))
        writeBin(as.raw(41:48), tdps_ep_nc)
        tdps_val_mode <- "v2"
        expect_error(
            suppressWarnings(shift_extract(
                source_ep,
                sites = site_ep,
                store = store_era_p,
                resume = TRUE,
                overwrite = FALSE,
                ui = shift_ui("none")
            ))
        )
        expect_false(file.exists(ps_ep_pq))

        # Restore v1 `tdps.nc`, then verify truncating retained `tas` Parquet also
        # fails preflight instead of reusing a corrupt extract.
        writeBin(as.raw(21:28), tdps_ep_nc)
        tdps_val_mode <- "v1"
        tas_bytes <- readBin(tas_ep_pq, "raw", n = file.info(tas_ep_pq)$size)
        writeBin(as.raw(1:8), tas_ep_pq)
        expect_error(
            suppressWarnings(shift_extract(
                source_ep,
                sites = site_ep,
                store = store_era_p,
                resume = TRUE,
                overwrite = FALSE,
                ui = shift_ui("none")
            ))
        )
        expect_false(file.exists(ps_ep_pq))

        # Restore valid `tas` Parquet bytes -> default recovery rebuilds `ps` while
        # preserving original `tas` file_catalog provenance.
        writeBin(tas_bytes, tas_ep_pq)
        clim_ep2 <- suppressWarnings(shift_extract(
            source_ep,
            sites = site_ep,
            store = store_era_p,
            resume = TRUE,
            overwrite = FALSE,
            ui = shift_ui("none")
        ))
        expect_true(all(shift_inspect(clim_ep2, "coverage")$complete))
        expect_true(file.exists(ps_ep_pq))
        s_ep <- EsgStore$new(store_era_p)
        fc_ep2 <- store_catalog__read_in(
            store__conn(s_ep),
            "file_catalog",
            "variable_id",
            "tas"
        )
        s_ep$close()
        expect_identical(fc_ep2$checksum[[1L]], orig_tas_sha)
        expect_equal(fc_ep2$created_at[[1L]], orig_tas_created)
    })

    # Real cache-backed NetCDF -> hourly Parquet switch for `tas` + `tasmin`.
    store_cache_era <- file.path(tmp, "store-era-cache-switch")
    s_ce <- EsgStore$new(store_cache_era)
    s_ce$close()
    ce_raw_nc <- file.path(store_cache_era, "reanalysis", "tas.nc")
    dir.create(dirname(ce_raw_nc), recursive = TRUE, showWarnings = FALSE)
    writeBin(as.raw(51:58), ce_raw_nc)
    ce_raw_sha <- checksum_file(ce_raw_nc)
    ce_tm <- seq(
        as.POSIXct("1999-12-31 00:00:00", tz = "UTC"),
        as.POSIXct("2001-01-01 23:00:00", tz = "UTC"),
        by = "hour"
    )
    ce_df <- data.table::data.table(
        utc_time = ce_tm,
        value = rep(298, length(ce_tm)),
        grid_lat = site_ep@lat,
        grid_lon = site_ep@lon,
        grid_dist_km = 0
    )
    reanalysis_store__ingest_series(
        store = store_cache_era,
        site = site_ep,
        variable_id = "tas",
        years = 2000L,
        field_data = ce_df,
        units = "K",
        product = "single_levels",
        access = "cds",
        extraction_method = "nearest",
        asset_sha256 = ce_raw_sha,
        overwrite = TRUE
    )
    source_ce <- shift_era5(
        2000L,
        variables = c("tas", "tasmin"),
        access = "cds"
    )
    use_cached_read <- FALSE
    orig_read_cf_raw <- reanalysis_store__read_cf_raw
    testthat::local_mocked_bindings(
        reanalysis_store__acquire = function(...) {
            list(
                access = "cds",
                dataset_id = "reanalysis-era5-single-levels",
                failures = data.table::data.table()
            )
        },
        reanalysis_store__read_cf_raw = function(
            store,
            site,
            source_variable,
            years,
            product = "single_levels",
            extraction_method = "nearest"
        ) {
            if (!isTRUE(use_cached_read)) {
                return(list(
                    data = data.table::copy(ce_df),
                    units = "K",
                    variable = source_variable,
                    path = ce_raw_nc,
                    request_id = "req-cold",
                    provider_variable = "2m_temperature",
                    requested_years = sort(unique(as.integer(years)))
                ))
            }
            orig_read_cf_raw(
                store = store,
                site = site,
                source_variable = source_variable,
                years = years,
                product = product,
                extraction_method = extraction_method
            )
        }
    )
    clim_ce1 <- suppressWarnings(shift_extract(
        source_ce,
        sites = site_ep,
        store = store_cache_era,
        ui = shift_ui("none")
    ))
    cov_ce <- shift_inspect(clim_ce1, "coverage")
    tasmin_pid <- cov_ce[cov_ce$variable_id == "tasmin"]$plan_id[[1L]]
    s_ce <- EsgStore$new(store_cache_era)
    ext_tm <- store_catalog__read_in(
        store__conn(s_ce),
        "extraction_result",
        "plan_id",
        tasmin_pid
    )
    s_ce$close()
    tm_pq <- store_abs_path(ext_tm$output_path[[1L]], root = store_cache_era)
    Sys.setFileTime(tm_pq, Sys.time() - 3600)
    expect_identical(
        shift_prune(
            store_cache_era,
            scope = "extracts",
            older_than = "10m",
            dry_run = FALSE
        )$summary$pruned_items[[1L]],
        1L
    )
    use_cached_read <- TRUE
    clim_ce2 <- suppressWarnings(shift_extract(
        source_ce,
        sites = site_ep,
        store = store_cache_era,
        resume = TRUE,
        overwrite = FALSE,
        ui = shift_ui("none")
    ))
    expect_true(all(shift_inspect(clim_ce2, "coverage")$complete))
    expect_true(file.exists(tm_pq))

    # 6. Isolated prune safety guards across separate sub-stores.
    # 6a. Live batch-execution lock alone protects batch shared acquisitions.
    store_lock <- file.path(tmp, "store-guard-exec-lock")
    s_lock <- EsgStore$new(store_lock)
    s_lock$close()
    bdir_lock <- file.path(store_lock, "batches", "b-locked")
    sh_lock <- file.path(bdir_lock, "shared-acquisitions", "a1", "piece.rds")
    dir.create(dirname(sh_lock), recursive = TRUE, showWarnings = FALSE)
    saveRDS(list(x = 1L), sh_lock)
    exec_lock_dir <- state__lock_path(file.path(bdir_lock, "batch-execution"))
    dir.create(exec_lock_dir, recursive = TRUE, showWarnings = FALSE)
    jsonlite::write_json(
        list(
            pid = Sys.getpid(),
            hostname = unname(Sys.info()[["nodename"]]),
            token = "test-lock"
        ),
        file.path(exec_lock_dir, "owner.json"),
        auto_unbox = TRUE
    )
    pr_lock <- shift_prune(
        store_lock,
        scope = "shared_acquisitions",
        dry_run = FALSE
    )
    expect_identical(sum(pr_lock$summary$pruned_items), 0L)
    expect_identical(pr_lock$skipped_active, 1L)
    expect_true(file.exists(sh_lock))

    # 6b. Malformed batch-job.json alone fails closed and protects the batch.
    store_bad_job <- file.path(tmp, "store-guard-bad-job")
    s_bj <- EsgStore$new(store_bad_job)
    s_bj$close()
    bdir_bj <- file.path(store_bad_job, "batches", "b-corrupt-job")
    sh_bj <- file.path(bdir_bj, "shared-acquisitions", "a1", "piece.rds")
    dir.create(dirname(sh_bj), recursive = TRUE, showWarnings = FALSE)
    saveRDS(list(x = 1L), sh_bj)
    writeLines("{not-valid-json", file.path(bdir_bj, "batch-job.json"))
    pr_bj <- shift_prune(
        store_bad_job,
        scope = "shared_acquisitions",
        dry_run = FALSE
    )
    expect_identical(sum(pr_bj$summary$pruned_items), 0L)
    expect_identical(pr_bj$skipped_active, 1L)
    expect_true(file.exists(sh_bj))

    # 6c. Strict morph_parquet integrity rejects missing metadata, directory
    #     export_path, and dangling internal artifact_id independently.
    store_mp <- file.path(tmp, "store-guard-morph-parquet")
    s_mp <- EsgStore$new(store_mp)
    on.exit(try(s_mp$close(), silent = TRUE), add = TRUE)
    pq_nometa <- file.path(
        store_mp,
        "outputs",
        "epw-morph",
        "m-nm",
        "p.parquet"
    )
    pq_dir <- file.path(store_mp, "outputs", "epw-morph", "m-dir", "p.parquet")
    pq_dang <- file.path(
        store_mp,
        "outputs",
        "epw-morph",
        "m-dang",
        "p.parquet"
    )
    epw_nometa <- file.path(tmp, "truncated-nometa.epw")
    epw_dir_path <- file.path(tmp, "dir-as-epw")
    epw_dang_int <- file.path(store_mp, "outputs", "epw", "dang.epw")
    for (p in c(pq_nometa, pq_dir, pq_dang, epw_dang_int)) {
        dir.create(dirname(p), recursive = TRUE, showWarnings = FALSE)
    }
    writeBin(as.raw(1:16), pq_nometa)
    writeBin(as.raw(1:16), pq_dir)
    writeBin(as.raw(1:16), pq_dang)
    writeBin(as.raw(1:4), epw_nometa)
    dir.create(epw_dir_path, recursive = TRUE, showWarnings = FALSE)
    writeLines("EPW-DANG", epw_dang_int)
    store__replace_rows(
        s_mp,
        "epw_morph_result",
        data.frame(
            result_id = c("r-nm", "r-dir", "r-dang"),
            morph_id = c("m-nm", "m-dir", "m-dang"),
            case_id = c("c1", "c1", "c1"),
            output_path = c(
                store_rel_path(pq_nometa, root = store_mp),
                store_rel_path(pq_dir, root = store_mp),
                store_rel_path(pq_dang, root = store_mp)
            ),
            storage_state = c("internal", "internal", "internal"),
            stringsAsFactors = FALSE
        ),
        "result_id"
    )
    store__replace_rows(
        s_mp,
        "epw_output",
        data.frame(
            output_id = c("o-nm", "o-dir", "o-dang"),
            morph_id = c("m-nm", "m-dir", "m-dang"),
            case_id = c("c1", "c1", "c1"),
            result_id = c("r-nm", "r-dir", "r-dang"),
            artifact_id = c(NA_character_, NA_character_, "missing-art-id"),
            path = c(
                NA_character_,
                NA_character_,
                store_rel_path(epw_dang_int, root = store_mp)
            ),
            export_path = c(epw_nometa, epw_dir_path, NA_character_),
            storage_state = c("external", "external", "internal"),
            stringsAsFactors = FALSE
        ),
        "output_id"
    )
    s_mp$close()
    pr_mp <- shift_prune(
        store_mp,
        scope = "morph_parquet",
        dry_run = FALSE
    )
    expect_identical(sum(pr_mp$summary$pruned_items), 0L)
    expect_true(file.exists(pq_nometa))
    expect_true(file.exists(pq_dir))
    expect_true(file.exists(pq_dang))

    # 6d. Target-scoped extracts collision guard protects shared partitions.
    store_ext_col <- file.path(tmp, "store-guard-extract-collision")
    s_ec <- EsgStore$new(store_ext_col)
    on.exit(try(s_ec$close(), silent = TRUE), add = TRUE)
    shared_ext <- file.path(store_ext_col, "extracts", "shared-part.parquet")
    dir.create(dirname(shared_ext), recursive = TRUE, showWarnings = FALSE)
    writeBin(as.raw(1:16), shared_ext)
    sh_ext_art <- s_ec$register_artifact("extract", shared_ext)
    store__replace_rows(
        s_ec,
        "extraction_result",
        data.frame(
            result_id = c("er-target", "er-other"),
            plan_id = c("ep-target", "ep-other"),
            file_key = c("fk-1", "fk-2"),
            query_id = c("q-1", "q-1"),
            artifact_id = c(sh_ext_art, sh_ext_art),
            output_path = c(
                store_rel_path(shared_ext, root = store_ext_col),
                store_rel_path(shared_ext, root = store_ext_col)
            ),
            year = c(2060L, 2060L),
            row_count = c(10L, 10L),
            storage_state = c("internal", "internal"),
            stringsAsFactors = FALSE
        ),
        "result_id"
    )
    store__replace_rows(
        s_ec,
        "shift_run",
        data.frame(
            run_id = "run-target-ext",
            task = "future_epw",
            status = "completed",
            plan_ids_json = jsonlite::toJSON("ep-target", auto_unbox = FALSE),
            stringsAsFactors = FALSE
        ),
        "run_id"
    )
    s_ec$close()
    run_target_obj <- shift_get("run-target-ext", store = store_ext_col)
    pr_run_ext <- shift_prune(
        run_target_obj,
        scope = "extracts",
        dry_run = FALSE
    )
    expect_identical(pr_run_ext$summary$pruned_items[[1L]], 0L)
    expect_true(file.exists(shared_ext))

    # 6e. Corrupt/locked downloader manifest alone fails closed in untracked_files.
    store_dl_bad <- file.path(tmp, "store-guard-downloader-corrupt")
    s_dl <- EsgStore$new(store_dl_bad)
    s_dl$close()
    dl_bad_dir <- file.path(store_dl_bad, "downloads", "_downloader")
    dir.create(dl_bad_dir, recursive = TRUE, showWarnings = FALSE)
    writeLines("corrupt-duckdb", file.path(dl_bad_dir, "manifest.duckdb"))
    stray_g <- file.path(store_dl_bad, "downloads", "keep-when-locked.nc")
    writeBin(as.raw(1:8), stray_g)
    pr_dl_bad <- shift_prune(
        store_dl_bad,
        scope = "untracked_files",
        dry_run = FALSE
    )
    expect_identical(sum(pr_dl_bad$summary$pruned_items), 0L)
    expect_identical(pr_dl_bad$skipped_active, 1L)
    expect_true(file.exists(stray_g))
})

test_that("shift_prune() protects active batches with unreadable receipts, rejects redirected roots, and verifies ERA5 payloads", {
    skip_on_cran()

    tmp <- withr::local_tempdir()
    test_local_serial_source_apply()

    # 1. Active batch with unreadable batch-receipt.json must still protect all
    #    scoped artifacts when targeted by ShiftBatch or store.
    fix <- repro_test__future_fixture(
        tmp,
        future_years = 2050L,
        hist_year = 2019L,
        n_hist_years = 1L,
        frequency = "day"
    )
    shift_test__mock_collect(fix$docs)
    tr <- daily_transform("epwshiftr", variables = "temperature")
    store_unr <- file.path(tmp, "store-unreadable-receipt")
    out_unr <- file.path(tmp, "out-unr")
    batch_unr <- suppressWarnings(shift_epw_future(
        sites = fix$site,
        climate = fix$climate,
        periods = list(`2050s` = 2050L),
        transform = tr,
        reference = shift_reference(2019L),
        dir = out_unr,
        store = store_unr,
        control = shift_control(strict = FALSE, keep_internal_outputs = TRUE),
        ui = shift_ui("none")
    ))
    bid_unr <- batch_unr@ids$batch_id
    bdir_unr <- file.path(store_unr, "batches", bid_unr)
    dir.create(bdir_unr, recursive = TRUE, showWarnings = FALSE)
    jsonlite::write_json(
        list(
            id = "job-live",
            status = "running",
            pid = Sys.getpid(),
            started = as.numeric(Sys.time())
        ),
        file.path(bdir_unr, "batch-job.json"),
        auto_unbox = TRUE
    )
    writeLines("{truncated-receipt", file.path(bdir_unr, "batch-receipt.json"))
    child_runs_unr <- vapply(
        batch_unr@meta$children,
        function(ch) ch@ids$run_id,
        character(1L)
    )
    expect_true(length(child_runs_unr) >= 1L)
    expect_true(
        length(list.files(
            file.path(store_unr, "extracts"),
            pattern = "\\.parquet$",
            recursive = TRUE
        )) >=
            1L
    )
    pr_batch_unr <- shift_prune(
        batch_unr,
        scope = c(
            "morph_parquet",
            "exported_outputs",
            "morph_process",
            "extracts"
        ),
        dry_run = FALSE
    )
    expect_identical(sum(pr_batch_unr$summary$pruned_items), 0L)
    expect_true(pr_batch_unr$skipped_active >= 4L)
    expect_true(
        length(list.files(
            file.path(store_unr, "extracts"),
            pattern = "\\.parquet$",
            recursive = TRUE
        )) >=
            1L
    )

    # 2. Read-only completed batch directory succeeds quickly during dry_run and
    #    never creates .lock sidecars.
    store_ro <- file.path(tmp, "store-ro-batch")
    s_ro <- EsgStore$new(store_ro)
    s_ro$close()
    bdir_ro <- file.path(store_ro, "batches", "b-completed-ro")
    sh_ro <- file.path(bdir_ro, "shared-acquisitions", "a1", "item.rds")
    dir.create(dirname(sh_ro), recursive = TRUE, showWarnings = FALSE)
    saveRDS(list(ok = TRUE), sh_ro)
    jsonlite::write_json(
        list(
            id = "job-done",
            status = "completed",
            pid = 999999L,
            started = 1
        ),
        file.path(bdir_ro, "batch-job.json"),
        auto_unbox = TRUE
    )
    state__json_write_typed(
        shift_batch__receipt_to_json(list(
            version = STATE_BATCH_RECEIPT_VERSION,
            batch_id = "b-completed-ro",
            status = "completed",
            children = list()
        )),
        file.path(bdir_ro, "batch-receipt.json")
    )
    Sys.chmod(bdir_ro, "0555")
    withr::defer(try(Sys.chmod(bdir_ro, "0755"), silent = TRUE))
    pr_ro <- shift_prune(
        store_ro,
        scope = "shared_acquisitions",
        dry_run = TRUE
    )
    expect_identical(pr_ro$skipped_active, 0L)
    expect_identical(pr_ro$summary$items[[1L]], 1L)
    expect_identical(pr_ro$summary$pruned_items[[1L]], 0L)
    expect_false(dir.exists(state__lock_path(file.path(
        bdir_ro,
        "batch-job.json"
    ))))
    expect_false(dir.exists(state__lock_path(file.path(
        bdir_ro,
        "batch-receipt.json"
    ))))
    Sys.chmod(bdir_ro, "0755")

    # 3. Symlink-redirected managed roots (<store>/tmp -> <store>/downloads)
    #    must be rejected so _downloader/manifest.duckdb and downloads are safe.
    if (.Platform$OS.type != "windows") {
        store_sym <- file.path(tmp, "store-symlink-root")
        s_sym <- EsgStore$new(store_sym)
        s_sym$close()
        dl_keep <- file.path(store_sym, "downloads", "keep.nc")
        dl_db <- file.path(
            store_sym,
            "downloads",
            "_downloader",
            "manifest.duckdb"
        )
        dir.create(dirname(dl_db), recursive = TRUE, showWarnings = FALSE)
        writeBin(as.raw(1:8), dl_keep)
        writeBin(as.raw(1:8), dl_db)
        tmp_dir_sym <- file.path(store_sym, "tmp")
        if (dir.exists(tmp_dir_sym)) {
            unlink(tmp_dir_sym, recursive = TRUE, force = TRUE)
        }
        linked_root <- isTRUE(file.symlink(
            file.path(store_sym, "downloads"),
            tmp_dir_sym
        ))
        if (linked_root) {
            pr_sym_root <- shift_prune(
                store_sym,
                scope = "tmp",
                dry_run = FALSE
            )
            expect_identical(pr_sym_root$summary$pruned_items[[1L]], 0L)
            expect_true(file.exists(dl_keep))
            expect_true(file.exists(dl_db))
        }

        # Symlink alias inside tmp/ and downloads/ must unlink both entries and
        # count only the real file's bytes once, matching items$path.
        store_alias <- file.path(tmp, "store-symlink-alias")
        s_al <- EsgStore$new(store_alias)
        s_al$close()
        real_tmp <- file.path(store_alias, "tmp", "partial.nc")
        alias_tmp <- file.path(store_alias, "tmp", "alias.nc")
        dir.create(dirname(real_tmp), recursive = TRUE, showWarnings = FALSE)
        writeBin(as.raw(1:32), real_tmp)
        real_dl <- file.path(store_alias, "downloads", "stray.nc")
        alias_dl <- file.path(store_alias, "downloads", "alias-stray.nc")
        dir.create(dirname(real_dl), recursive = TRUE, showWarnings = FALSE)
        writeBin(as.raw(1:48), real_dl)
        ok_al1 <- isTRUE(file.symlink(real_tmp, alias_tmp))
        ok_al2 <- isTRUE(file.symlink(real_dl, alias_dl))
        if (ok_al1 && ok_al2) {
            pr_al <- shift_prune(
                store_alias,
                scope = c("tmp", "untracked_files"),
                dry_run = FALSE
            )
            expect_identical(pr_al$summary$pruned_items, c(2L, 2L))
            expect_equal(pr_al$summary$pruned_bytes, c(32, 48))
            expect_false(file.exists(real_tmp))
            expect_false(file.exists(alias_tmp))
            expect_false(file.exists(real_dl))
            expect_false(file.exists(alias_dl))
            expect_setequal(
                basename(pr_al$items$path),
                c("partial.nc", "alias.nc", "stray.nc", "alias-stray.nc")
            )
        }
    }

    # 4. Cross-target canonical path comparison in extracts/ (./ vs bare relpath)
    #    must skip and report skipped_active when shared with an active plan.
    store_canon <- file.path(tmp, "store-extract-canon")
    s_cn <- EsgStore$new(store_canon)
    on.exit(try(s_cn$close(), silent = TRUE), add = TRUE)
    canon_ext <- file.path(store_canon, "extracts", "shared-canon.parquet")
    dir.create(dirname(canon_ext), recursive = TRUE, showWarnings = FALSE)
    writeBin(as.raw(1:24), canon_ext)
    cn_art <- s_cn$register_artifact("extract", canon_ext)
    store__replace_rows(
        s_cn,
        "extraction_result",
        data.frame(
            result_id = c("er-cn-target", "er-cn-active"),
            plan_id = c("ep-cn-target", "ep-cn-active"),
            file_key = c("fk-c1", "fk-c2"),
            query_id = c("q-c", "q-c"),
            artifact_id = c(cn_art, cn_art),
            output_path = c(
                file.path(".", "extracts", "shared-canon.parquet"),
                file.path("extracts", "shared-canon.parquet")
            ),
            year = c(2060L, 2060L),
            row_count = c(10L, 10L),
            storage_state = c("internal", "internal"),
            stringsAsFactors = FALSE
        ),
        "result_id"
    )
    store__replace_rows(
        s_cn,
        "shift_run",
        data.frame(
            run_id = c("run-cn-target", "run-cn-active"),
            task = c("future_epw", "future_epw"),
            status = c("completed", "running"),
            plan_ids_json = c(
                jsonlite::toJSON("ep-cn-target", auto_unbox = FALSE),
                jsonlite::toJSON("ep-cn-active", auto_unbox = FALSE)
            ),
            stringsAsFactors = FALSE
        ),
        "run_id"
    )
    s_cn$close()
    pr_cn <- shift_prune(
        shift_get("run-cn-target", store = store_canon),
        scope = "extracts",
        dry_run = FALSE
    )
    expect_identical(pr_cn$summary$pruned_items[[1L]], 0L)
    expect_identical(pr_cn$skipped_active, 1L)
    expect_true(file.exists(canon_ext))

    # 5. ERA5 extract reuse compares validated Parquet payloads directly:
    #    catches tampered cache with identical asset_sha256, dropped hours, and
    #    supports legacy extracts without source_lineage fingerprints.
    site_era <- shift_site(
        lat = 1.35,
        lon = 103.82,
        id = "era_payload"
    )
    store_era_v <- file.path(tmp, "store-era-payload")
    s_ev <- EsgStore$new(store_era_v)
    s_ev$close()
    raw_ev <- file.path(store_era_v, "reanalysis", "tas.nc")
    dir.create(dirname(raw_ev), recursive = TRUE, showWarnings = FALSE)
    writeBin(as.raw(61:68), raw_ev)
    raw_sha_ev <- checksum_file(raw_ev)
    tm_ev <- seq(
        as.POSIXct("1999-12-31 00:00:00", tz = "UTC"),
        as.POSIXct("2001-01-01 23:00:00", tz = "UTC"),
        by = "hour"
    )
    df_ev <- data.table::data.table(
        utc_time = tm_ev,
        value = rep(298, length(tm_ev)),
        grid_lat = site_era@lat,
        grid_lon = site_era@lon,
        grid_dist_km = 0
    )
    reanalysis_store__ingest_series(
        store = store_era_v,
        site = site_era,
        variable_id = "tas",
        years = 2000L,
        field_data = df_ev,
        units = "K",
        product = "single_levels",
        access = "cds",
        extraction_method = "nearest",
        asset_sha256 = raw_sha_ev,
        overwrite = TRUE
    )
    orig_read_ev <- reanalysis_store__read_cf_raw
    source_ev <- shift_era5(
        2000L,
        variables = c("tas", "tasmin"),
        access = "cds"
    )
    testthat::local_mocked_bindings(
        reanalysis_store__acquire = function(...) {
            list(
                access = "cds",
                dataset_id = "reanalysis-era5-single-levels",
                failures = data.table::data.table()
            )
        },
        reanalysis_store__read_cf_raw = function(
            store,
            site,
            source_variable,
            years,
            product = "single_levels",
            extraction_method = "nearest"
        ) {
            orig_read_ev(
                store = store,
                site = site,
                source_variable = source_variable,
                years = years,
                product = product,
                extraction_method = extraction_method
            )
        }
    )
    clim_ev1 <- suppressWarnings(shift_extract(
        source_ev,
        sites = site_era,
        store = store_era_v,
        ui = shift_ui("none")
    ))
    cov_ev <- shift_inspect(clim_ev1, "coverage")
    tas_ev_pid <- cov_ev[cov_ev$variable_id == "tas"]$plan_id[[1L]]
    tasmin_ev_pid <- cov_ev[cov_ev$variable_id == "tasmin"]$plan_id[[1L]]

    # Legacy extract without source_lineage$fingerprint still reuses when
    # regenerating another missing variable triggers reanalysis__persist().
    s_ev <- EsgStore$new(store_era_v)
    ext_ev <- store_catalog__read_in(
        store__conn(s_ev),
        "extraction_result",
        "plan_id",
        tas_ev_pid
    )
    ext_ev_tm <- store_catalog__read_in(
        store__conn(s_ev),
        "extraction_result",
        "plan_id",
        tasmin_ev_pid
    )
    ddb_exec(
        store__conn(s_ev),
        sprintf(
            "UPDATE artifact SET metadata_json = '{}' WHERE artifact_id = %s",
            ddb_literal(store__conn(s_ev), ext_ev$artifact_id[[1L]])
        )
    )
    s_ev$close()
    ev_tm_pq <- store_abs_path(ext_ev_tm$output_path[[1L]], root = store_era_v)
    Sys.setFileTime(ev_tm_pq, Sys.time() - 3600)
    expect_identical(
        shift_prune(
            store_era_v,
            scope = "extracts",
            older_than = "10m",
            dry_run = FALSE
        )$summary$pruned_items[[1L]],
        1L
    )
    clim_ev_leg <- suppressWarnings(shift_extract(
        source_ev,
        sites = site_era,
        store = store_era_v,
        resume = TRUE,
        overwrite = FALSE,
        ui = shift_ui("none")
    ))
    expect_true(all(shift_inspect(clim_ev_leg, "coverage")$complete))

    # Tampering cached hourly values with identical asset_sha256 must abort on
    # overwrite = FALSE before recreating pruned tasmin.
    Sys.setFileTime(ev_tm_pq, Sys.time() - 3600)
    expect_identical(
        shift_prune(
            store_era_v,
            scope = "extracts",
            older_than = "10m",
            dry_run = FALSE
        )$summary$pruned_items[[1L]],
        1L
    )
    df_tampered <- data.table::copy(df_ev)
    df_tampered[, value := 303]
    reanalysis_store__ingest_series(
        store = store_era_v,
        site = site_era,
        variable_id = "tas",
        years = 2000L,
        field_data = df_tampered,
        units = "K",
        product = "single_levels",
        access = "cds",
        extraction_method = "nearest",
        asset_sha256 = raw_sha_ev,
        overwrite = TRUE
    )
    expect_error(
        suppressWarnings(shift_extract(
            source_ev,
            sites = site_era,
            store = store_era_v,
            resume = TRUE,
            overwrite = FALSE,
            ui = shift_ui("none")
        )),
        "overwrite = FALSE"
    )
    expect_false(file.exists(ev_tm_pq))

    # Dropping one hour from the hourly series must also abort rather than falsely reuse.
    df_dropped <- data.table::copy(df_ev)[-100L]
    reanalysis_store__ingest_series(
        store = store_era_v,
        site = site_era,
        variable_id = "tas",
        years = 2000L,
        field_data = df_dropped,
        units = "K",
        product = "single_levels",
        access = "cds",
        extraction_method = "nearest",
        asset_sha256 = raw_sha_ev,
        overwrite = TRUE
    )
    expect_error(
        suppressWarnings(shift_extract(
            source_ev,
            sites = site_era,
            store = store_era_v,
            resume = TRUE,
            overwrite = FALSE,
            ui = shift_ui("none")
        )),
        "overwrite = FALSE"
    )
    expect_false(file.exists(ev_tm_pq))

    # Complete-cache fast path (reanalysis__existing_climate) must also validate
    # artifacts on disk when a Parquet is truncated.
    reanalysis_store__ingest_series(
        store = store_era_v,
        site = site_era,
        variable_id = "tas",
        years = 2000L,
        field_data = df_ev,
        units = "K",
        product = "single_levels",
        access = "cds",
        extraction_method = "nearest",
        asset_sha256 = raw_sha_ev,
        overwrite = TRUE
    )
    clim_ev_full <- suppressWarnings(shift_extract(
        source_ev,
        sites = site_era,
        store = store_era_v,
        resume = TRUE,
        overwrite = TRUE,
        ui = shift_ui("none")
    ))
    tas_ev_pq <- store_abs_path(ext_ev$output_path[[1L]], root = store_era_v)
    writeBin(as.raw(1:4), tas_ev_pq)
    expect_error(
        suppressWarnings(shift_extract(
            source_ev,
            sites = site_era,
            store = store_era_v,
            resume = TRUE,
            overwrite = FALSE,
            ui = shift_ui("none")
        )),
        "overwrite = FALSE"
    )
    clim_ev_rep <- suppressWarnings(shift_extract(
        source_ev,
        sites = site_era,
        store = store_era_v,
        resume = TRUE,
        overwrite = TRUE,
        ui = shift_ui("none")
    ))
    expect_gt(nrow(shift_data(clim_ev_rep)), 0L)

    # Foreign batch_id or unsupported receipt version in batch-receipt.json
    # fails closed and never exposes foreign runs for pruning.
    store_foreign <- file.path(tmp, "store-foreign-receipt")
    s_fg <- EsgStore$new(store_foreign)
    on.exit(try(s_fg$close(), silent = TRUE), add = TRUE)
    fg_ext <- file.path(store_foreign, "extracts", "foreign.parquet")
    dir.create(dirname(fg_ext), recursive = TRUE, showWarnings = FALSE)
    writeBin(as.raw(1:16), fg_ext)
    fg_art <- s_fg$register_artifact("extract", fg_ext)
    store__replace_rows(
        s_fg,
        "extraction_result",
        data.frame(
            result_id = "er-fg",
            plan_id = "ep-fg",
            file_key = "fk-fg",
            query_id = "q-fg",
            artifact_id = fg_art,
            output_path = store_rel_path(fg_ext, root = store_foreign),
            year = 2060L,
            row_count = 10L,
            storage_state = "internal",
            stringsAsFactors = FALSE
        ),
        "result_id"
    )
    store__replace_rows(
        s_fg,
        "shift_run",
        data.frame(
            run_id = "run-foreign",
            task = "future_epw",
            status = "completed",
            plan_ids_json = jsonlite::toJSON("ep-fg", auto_unbox = FALSE),
            stringsAsFactors = FALSE
        ),
        "run_id"
    )
    s_fg$close()

    bdir_mism <- file.path(store_foreign, "batches", "b-local")
    dir.create(bdir_mism, recursive = TRUE, showWarnings = FALSE)
    state__json_write_typed(
        shift_batch__receipt_to_json(list(
            version = STATE_BATCH_RECEIPT_VERSION,
            batch_id = "b-other",
            status = "completed",
            children = list(list(run_id = "run-foreign", status = "completed"))
        )),
        file.path(bdir_mism, "batch-receipt.json")
    )
    pr_fg1 <- shift_prune(
        store_foreign,
        scope = "extracts",
        dry_run = FALSE
    )
    expect_identical(pr_fg1$summary$pruned_items[[1L]], 0L)
    expect_identical(pr_fg1$skipped_active, 1L)
    expect_true(file.exists(fg_ext))

    state__json_write_typed(
        shift_batch__receipt_to_json(list(
            version = 999L,
            batch_id = "b-local",
            status = "completed",
            children = list(list(run_id = "run-foreign", status = "completed"))
        )),
        file.path(bdir_mism, "batch-receipt.json")
    )
    pr_fg2 <- shift_prune(
        store_foreign,
        scope = "extracts",
        dry_run = FALSE
    )
    expect_identical(pr_fg2$summary$pruned_items[[1L]], 0L)
    expect_identical(pr_fg2$skipped_active, 1L)
    expect_true(file.exists(fg_ext))
})

# vim: fdm=marker :
