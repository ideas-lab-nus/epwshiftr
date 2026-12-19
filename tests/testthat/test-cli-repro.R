# End-to-end CLI tests for Draft 2020-12 Spec alignment and reproducibility
# subcommands (`shift config`, `shift run --write-lock`, `shift spec`,
# `shift lock`, `shift verify`, and `shift replay`).

test_local_dependencies(list(
    availability = test_cmip6_availability,
    shift_resolve__cmip6_period_coverage = test_cmip6_period_coverage
))

test_that("shift config example emits portable Draft 2020-12 Spec JSON", {
    tmp <- withr::local_tempdir(pattern = "cli-repro-example-")
    out_path <- file.path(tmp, "spec.json")

    res <- cli_run(NULL, "shift", "config", "example", "--output", out_path)
    expect_equal(res$status, 0L, info = res$error)
    expect_true(file.exists(out_path))

    parsed <- jsonlite::fromJSON(out_path, simplifyVector = FALSE)
    expect_identical(parsed$schema_version, "1.0.0")
    expect_identical(parsed$pipeline, "future_epw")
    expect_null(parsed$dir)
    expect_null(parsed$version)
    expect_silent(schema__validate_spec(parsed, mode = "assert", name = "spec"))
    repro_test__assert_no_abs_paths(parsed, label = "example_spec")

    # Refuses overwrite without --overwrite (usage error exit 2).
    dup <- cli_run(NULL, "shift", "config", "example", "--output", out_path)
    expect_equal(dup$status, 2L)
    expect_match(dup$error, "already exists")

    # Succeeds with --overwrite and multi-method / typed model options.
    res_mat <- cli_run(
        NULL,
        "shift",
        "config",
        "example",
        "--output",
        out_path,
        "--overwrite",
        "--methods",
        "original_morphing,qdm",
        "--model",
        "2"
    )
    expect_equal(res_mat$status, 0L, info = res_mat$error)
    parsed_mat <- jsonlite::fromJSON(out_path, simplifyVector = FALSE)
    expect_silent(schema__validate_spec(
        parsed_mat,
        mode = "assert",
        name = "spec"
    ))
    expect_length(parsed_mat$transforms, 2L)
    expect_identical(parsed_mat$sources$cmip6$model, 2L)
    expect_identical(parsed_mat$calibration$mode, "reanalysis")
    expect_identical(parsed_mat$calibration$dataset, "era5")
    repro_test__assert_no_abs_paths(parsed_mat, label = "matrix_spec")
})

test_that("shift config validate checks Draft 2020-12 Specs, baselines, and paths", {
    tmp <- withr::local_tempdir(pattern = "cli-repro-validate-")
    base_dir <- file.path(tmp, "baselines")
    dir.create(base_dir, recursive = TRUE)
    epw_copy <- file.path(base_dir, "SGP_Singapore.486980_IWEC.epw")
    file.copy(get_cache_epw(), epw_copy, overwrite = TRUE)

    spec_path <- file.path(tmp, "spec.json")
    ex <- cli_run(NULL, "shift", "config", "example", "--output", spec_path)
    expect_equal(ex$status, 0L, info = ex$error)

    # Local validation succeeds without creating any default store.
    missing_store <- file.path(tmp, "never-created-store")
    v_unbound <- cli_run(
        missing_store,
        "shift",
        "config",
        "validate",
        "--config",
        spec_path
    )
    expect_equal(v_unbound$status, 0L, info = v_unbound$error)
    expect_identical(v_unbound$result$status, "valid")
    expect_false(dir.exists(missing_store))

    # Binding via --baseline-dir resolves and validates local EPW.
    v_dir <- cli_run(
        missing_store,
        "shift",
        "config",
        "validate",
        "--config",
        spec_path,
        "--baseline-dir",
        base_dir,
        "--dir",
        file.path(tmp, "outputs")
    )
    expect_equal(v_dir$status, 0L, info = v_dir$error)
    expect_identical(
        v_dir$result$sites$epw[[1L]],
        store_normalize_path(epw_copy)
    )

    # Binding via --baseline SITE=PATH resolves explicitly.
    v_kv <- cli_run(
        missing_store,
        "shift",
        "config",
        "validate",
        "--config",
        spec_path,
        "--baseline",
        paste0("Singapore=", epw_copy)
    )
    expect_equal(v_kv$status, 0L, info = v_kv$error)
    expect_identical(
        v_kv$result$sites$epw[[1L]],
        store_normalize_path(epw_copy)
    )

    # Mutually exclusive --baseline-dir and --baseline return exit 2.
    v_conflict <- cli_run(
        missing_store,
        "shift",
        "config",
        "validate",
        "--config",
        spec_path,
        "--baseline-dir",
        base_dir,
        "--baseline",
        paste0("Singapore=", epw_copy)
    )
    expect_equal(v_conflict$status, 2L)
    expect_match(v_conflict$error, "either --baseline-dir or --baseline")

    # Non-future_epw Draft 2020-12 Specs also validate cleanly.
    agg_spec <- repro_test__spec("aggregate_epw")
    agg_spec$aggregate["weights"] <- list(NULL)
    agg_path <- cli_shift_test_write_config(
        agg_spec,
        file.path(tmp, "agg.json")
    )
    v_agg <- cli_run(
        missing_store,
        "shift",
        "config",
        "validate",
        "--config",
        agg_path
    )
    expect_equal(v_agg$status, 0L, info = v_agg$error)
    expect_identical(v_agg$result$pipeline, "aggregate_epw")

    # Invalid Draft 2020-12 Spec (absolute epw_hint) fails with exit 2.
    bad_spec <- jsonlite::fromJSON(spec_path, simplifyVector = FALSE)
    bad_spec$sites[[1L]]$epw_hint <- "/absolute/singapore.epw"
    bad_path <- cli_shift_test_write_config(
        bad_spec,
        file.path(tmp, "bad.json")
    )
    v_bad <- cli_run(
        missing_store,
        "shift",
        "config",
        "validate",
        "--config",
        bad_path
    )
    expect_equal(v_bad$status, 2L)

    # Human-readable CLI output masks local temp paths while preserving
    # relative epw_hint strings and structured return values.
    temp_prefix <- store_normalize_path(tempdir())
    ex_human_path <- file.path(tmp, "spec-human.json")
    ex_human <- withr::with_options(
        list(width = 100L, cli.width = 100L),
        capture.output(
            ex_h <- epwshiftr_cli(c(
                "shift",
                "config",
                "example",
                "--output",
                ex_human_path
            )),
            type = "message"
        )
    )
    expect_equal(ex_h$status, 0L, info = ex_h$error)
    expect_identical(
        ex_h$result$output,
        normalizePath(ex_human_path, winslash = "/", mustWork = FALSE)
    )
    expect_true(any(grepl("Output: <tempdir>/", ex_human, fixed = TRUE)))
    expect_false(any(grepl(temp_prefix, ex_human, fixed = TRUE)))

    val_human <- withr::with_options(
        list(width = 100L, cli.width = 100L),
        capture.output(
            val_h <- epwshiftr_cli(c(
                "shift",
                "config",
                "validate",
                "--config",
                ex_human_path,
                "--baseline",
                paste0("Singapore=", epw_copy),
                "--dir",
                file.path(tmp, "outputs")
            )),
            type = "message"
        )
    )
    expect_equal(val_h$status, 0L, info = val_h$error)
    expect_identical(
        val_h$result$config,
        normalizePath(ex_human_path, winslash = "/", mustWork = TRUE)
    )
    val_text <- paste(val_human, collapse = " ")
    expect_true(grepl("Baseline: Singapore:\\s+<tempdir>/", val_text))
    expect_true(grepl("Output:\\s+<tempdir>/", val_text))
    expect_true(grepl("Config:\\s+<tempdir>/", val_text))
    expect_false(any(grepl(temp_prefix, val_human, fixed = TRUE)))

    val_rel <- withr::with_options(
        list(width = 100L, cli.width = 100L),
        capture.output(
            epwshiftr_cli(c(
                "shift",
                "config",
                "validate",
                "--config",
                ex_human_path
            )),
            type = "message"
        )
    )
    expect_true(any(grepl(
        "Baseline: Singapore: SGP_Singapore.486980_IWEC.epw",
        val_rel,
        fixed = TRUE
    )))
    expect_true(any(grepl("Output: <unbound>", val_rel, fixed = TRUE)))
    expect_false(any(grepl(temp_prefix, val_rel, fixed = TRUE)))
})

test_that("shift verify works offline without EsgStore across valid, tampered, missing, and relocated artifacts", {
    tmp <- withr::local_tempdir(pattern = "cli-repro-verify-")
    epw_path <- file.path(tmp, "outputs", "sgp.epw")
    dir.create(dirname(epw_path), recursive = TRUE)
    file.copy(get_cache_epw(), epw_path, overwrite = TRUE)

    pid <- "future_epw--singapore--EC-Earth3--ssp585--2060s--epwshiftr--0123456789ab"
    lock_obj <- repro_test__lock(
        "future_epw",
        outputs = list(repro_test__output_for_file(
            path = epw_path,
            path_hint = "outputs/sgp.epw",
            product_id = pid,
            pipeline = "future_epw",
            site_id = "singapore"
        ))
    )
    lock_path <- repro_test__write_lock(lock_obj, file.path(tmp, "lock.json"))

    # Proves shift verify never touches EsgStore or initializes a default store.
    testthat::local_mocked_bindings(
        EsgStore = list(new = function(...) stop("Unexpected EsgStore access")),
        esg_store_dir = function(...) stop("Unexpected esg_store_dir call"),
        .package = "epwshiftr"
    )

    ok_json_txt <- capture.output(
        ok_res <- epwshiftr_cli(c(
            "--json",
            "shift",
            "verify",
            "--lock",
            lock_path
        ))
    )
    expect_equal(ok_res$status, 0L, info = ok_res$error)
    expect_s3_class(ok_res$result, "shift_verify_result")
    expect_true(isTRUE(attr(ok_res$result, "all_valid")))
    ok_parsed <- jsonlite::fromJSON(paste(ok_json_txt, collapse = "\n"))
    expect_true(isTRUE(ok_parsed$all_valid))
    expect_identical(ok_parsed$pipeline, "future_epw")
    expect_identical(ok_parsed$outputs$status[[1L]], "ok")

    # Human rendering prints verification summary and table cleanly at 100 cols.
    human_out <- withr::with_options(
        list(width = 100L),
        capture.output(
            human_res <- epwshiftr_cli(c(
                "shift",
                "verify",
                "--lock",
                lock_path,
                "--no-readback"
            )),
            type = "message"
        )
    )
    expect_equal(human_res$status, 0L, info = human_res$error)
    expect_true(any(grepl("Workflow lock verification", human_out)))
    expect_true(any(grepl(
        "singapore--EC-Earth3--ssp585--2060s",
        human_out,
        fixed = TRUE
    )))
    expect_false(any(grepl("future_epw--singapore", human_out, fixed = TRUE)))
    expect_false(any(grepl("Hidden columns", human_out, fixed = TRUE)))
    expect_true(is.na(human_res$result$readback_ok[[1L]]))

    # Relocated artifact verified via --file PID=PATH.
    reloc_path <- file.path(tmp, "relocated", "moved.epw")
    dir.create(dirname(reloc_path), recursive = TRUE)
    file.rename(epw_path, reloc_path)

    miss_res <- epwshiftr_cli(c(
        "--quiet",
        "shift",
        "verify",
        "--lock",
        lock_path
    ))
    expect_equal(miss_res$status, 1L)
    expect_false(isTRUE(attr(miss_res$result, "all_valid")))
    expect_identical(miss_res$result$status[[1L]], "missing")

    reloc_res <- epwshiftr_cli(c(
        "--quiet",
        "shift",
        "verify",
        "--lock",
        lock_path,
        "--file",
        paste0(pid, "=", reloc_path)
    ))
    expect_equal(reloc_res$status, 0L, info = reloc_res$error)
    expect_true(isTRUE(attr(reloc_res$result, "all_valid")))

    # Tampered artifact returns exit 1 (both default and --strict).
    lines <- readLines(reloc_path, warn = FALSE)
    lines[[2L]] <- paste0(lines[[2L]], " ")
    writeLines(lines, reloc_path)

    tamper_res <- epwshiftr_cli(c(
        "--quiet",
        "shift",
        "verify",
        "--lock",
        lock_path,
        "--file",
        paste0(pid, "=", reloc_path)
    ))
    expect_equal(tamper_res$status, 1L)
    expect_identical(tamper_res$result$status[[1L]], "size_mismatch")

    strict_res <- epwshiftr_cli(c(
        "--quiet",
        "shift",
        "verify",
        "--lock",
        lock_path,
        "--file",
        paste0(pid, "=", reloc_path),
        "--strict"
    ))
    expect_equal(strict_res$status, 1L)
    expect_match(strict_res$error, "Lock verification failed")

    # Usage errors return exit 2.
    bad_args <- epwshiftr_cli(c("--quiet", "shift", "verify"))
    expect_equal(bad_args$status, 2L)
    expect_match(bad_args$error, "--lock")

    bad_file <- epwshiftr_cli(c(
        "--quiet",
        "shift",
        "verify",
        "--lock",
        lock_path,
        "--file",
        "missing-equals"
    ))
    expect_equal(bad_file$status, 2L)

    # replay --mode verify also bypasses EsgStore and delegates to shift_verify().
    replay_verify_ok <- epwshiftr_cli(c(
        "--quiet",
        "shift",
        "replay",
        "--lock",
        lock_path,
        "--mode",
        "verify",
        "--file",
        paste0(pid, "=", reloc_path)
    ))
    expect_equal(replay_verify_ok$status, 1L)
    expect_s3_class(replay_verify_ok$result, "shift_verify_result")

    # --store forwards store root for external extract_era5 locks without opening
    # EsgStore, surfaces store-relative Details when omitted, and leaves
    # delivered future_epw locks anchored to dirname(lock).
    ext_store <- file.path(tmp, "ext-store")
    ext_pq <- repro_test__write_parquet(file.path(
        ext_store,
        "extracts",
        "part-0.parquet"
    ))
    ext_lock_path <- repro_test__write_lock(
        repro_test__lock(
            "extract_era5",
            outputs = list(repro_test__output_for_file(
                path = ext_pq,
                path_hint = "extracts/part-0.parquet",
                product_id = "extract_era5--singapore--tas--0123456789ab",
                pipeline = "extract_era5",
                artifact_type = "parquet",
                site_id = "singapore",
                usability_status = "not_evaluated",
                qa = NULL
            ))
        ),
        file.path(tmp, "outside-locks", "extract-era5-lock.json")
    )
    expect_equal(
        epwshiftr_cli(c(
            "--quiet",
            "--store",
            ext_store,
            "shift",
            "verify",
            "--lock",
            ext_lock_path
        ))$status,
        0L
    )
    ext_miss_out <- withr::with_options(
        list(width = 80L),
        capture.output(
            epwshiftr_cli(c("shift", "verify", "--lock", ext_lock_path)),
            type = "message"
        )
    )
    expect_true(any(grepl("store-relative", ext_miss_out, fixed = TRUE)))
    file.copy(get_cache_epw(), epw_path, overwrite = TRUE)
    expect_equal(
        epwshiftr_cli(c(
            "--quiet",
            "--store",
            ext_store,
            "shift",
            "verify",
            "--lock",
            lock_path
        ))$status,
        0L
    )
})

test_that("shift run --write-lock, shift spec/lock, and shift replay strict/upgrade/verify work end-to-end", {
    skip_on_cran()

    tmp <- withr::local_tempdir(pattern = "cli-repro-e2e-")
    cli_shift_test_mock_monthly_fixtures()

    base_dir <- file.path(tmp, "my-baselines")
    dir.create(base_dir, recursive = TRUE)
    base_epw <- file.path(base_dir, "SGP_Singapore.epw")
    file.copy(get_cache_epw(), base_epw, overwrite = TRUE)

    spec_in_path <- cli_shift_test_config(
        file.path(tmp, "study-spec.json"),
        epw_hint = "SGP_Singapore.epw"
    )

    store_dir <- file.path(tmp, "store")
    out_dir <- file.path(tmp, "deliverables")

    # 0. shift run --config --dry-run masks tempdir paths in Requested workflow
    #    while keeping structured intent untouched.
    dry_human <- withr::with_options(
        list(width = 100L, cli.width = 100L),
        capture.output(
            dry_res <- cli_run(
                store_dir,
                "shift",
                "run",
                "--config",
                spec_in_path,
                "--dir",
                out_dir,
                "--baseline-dir",
                base_dir,
                "--dry-run",
                quiet = FALSE
            ),
            type = "message"
        )
    )
    expect_equal(dry_res$status, 0L, info = dry_res$error)
    dry_text <- paste(dry_human, collapse = " ")
    expect_true(grepl("Requested workflow", dry_text, fixed = TRUE))
    expect_true(grepl("Baseline: Singapore:\\s+<tempdir>/", dry_text))
    expect_true(grepl("Output:\\s+<tempdir>/", dry_text))
    expect_false(any(grepl(
        store_normalize_path(tempdir()),
        dry_human,
        fixed = TRUE
    )))
    expect_identical(
        dry_res$result$intent$Output,
        normalizePath(out_dir, winslash = "/", mustWork = FALSE)
    )

    # 1. shift run --config ... --dir ... --baseline-dir ... --write-lock
    run_res <- cli_run(
        store_dir,
        "shift",
        "run",
        "--config",
        spec_in_path,
        "--dir",
        out_dir,
        "--baseline-dir",
        base_dir,
        "--write-lock",
        "--overwrite"
    )
    expect_equal(run_res$status, 0L, info = run_res$error)
    expect_identical(run_res$result$status, "completed")
    expect_true(file.exists(file.path(out_dir, "spec.json")))
    expect_true(file.exists(file.path(out_dir, "lock.json")))

    batch_id <- run_res$result$batch_id
    run_id <- run_res$result$children$run_id[[1L]]
    child_store <- run_res$result$children$store[[1L]]

    # 2. shift spec & shift lock export from --batch and --run
    exported_spec <- file.path(tmp, "exported-spec.json")
    exported_lock <- file.path(tmp, "exported-lock.json")

    spec_json_txt <- capture.output(
        spec_cmd <- cli_run(
            store_dir,
            "--json",
            "shift",
            "spec",
            "--batch",
            batch_id,
            "--output",
            exported_spec,
            quiet = FALSE
        )
    )
    expect_equal(spec_cmd$status, 0L, info = spec_cmd$error)
    expect_s3_class(spec_cmd$result, "shift_spec")
    expect_true(file.exists(exported_spec))
    spec_stdout <- jsonlite::fromJSON(
        paste(spec_json_txt, collapse = "\n"),
        simplifyVector = FALSE
    )
    expect_silent(schema__validate_spec(spec_stdout, mode = "assert"))
    repro_test__assert_no_abs_paths(spec_stdout)

    lock_cmd <- cli_run(
        store_dir,
        "shift",
        "lock",
        "--batch",
        batch_id,
        "--output",
        exported_lock,
        "--output-dir",
        out_dir
    )
    expect_equal(lock_cmd$status, 0L, info = lock_cmd$error)
    expect_s3_class(lock_cmd$result, "shift_lock")
    expect_true(file.exists(exported_lock))

    # Human rendering of spec and lock masks tempdir paths cleanly.
    human_spec_out <- file.path(tmp, "human-spec.json")
    human_lock_out <- file.path(tmp, "human-lock.json")
    human_lock_spec_out <- file.path(tmp, "human-lock-spec.json")
    raw_tmp_root <- store_normalize_path(tempdir())

    spec_human <- capture.output(
        spec_h_res <- cli_run(
            child_store,
            "shift",
            "spec",
            "--run",
            run_id,
            "--output",
            human_spec_out,
            quiet = FALSE
        ),
        type = "message"
    )
    expect_equal(spec_h_res$status, 0L, info = spec_h_res$error)
    expect_true(any(grepl("Workflow specification", spec_human)))
    expect_true(any(grepl("<tempdir>/", spec_human, fixed = TRUE)))
    expect_false(any(grepl(raw_tmp_root, spec_human, fixed = TRUE)))

    lock_human <- capture.output(
        lock_h_res <- cli_run(
            child_store,
            "shift",
            "lock",
            "--run",
            run_id,
            "--output-dir",
            out_dir,
            "--output",
            human_lock_out,
            "--spec-output",
            human_lock_spec_out,
            quiet = FALSE
        ),
        type = "message"
    )
    expect_equal(lock_h_res$status, 0L, info = lock_h_res$error)
    expect_true(any(grepl("Workflow provenance lock", lock_human)))
    expect_true(any(grepl("Output: <tempdir>/", lock_human, fixed = TRUE)))
    expect_true(any(grepl("Spec Output: <tempdir>/", lock_human, fixed = TRUE)))
    expect_false(any(grepl(raw_tmp_root, lock_human, fixed = TRUE)))

    # Missing or conflicting target flags for spec/lock exit 2.
    expect_equal(cli_run(store_dir, "shift", "spec")$status, 2L)
    expect_equal(
        cli_run(
            store_dir,
            "shift",
            "lock",
            "--run",
            run_id,
            "--batch",
            batch_id
        )$status,
        2L
    )

    # 3. shift verify on auto-written lock.json -> exit 0
    auto_spec <- file.path(out_dir, "spec.json")
    auto_lock <- file.path(out_dir, "lock.json")
    ver_ok <- epwshiftr_cli(c(
        "--quiet",
        "shift",
        "verify",
        "--lock",
        auto_lock
    ))
    expect_equal(ver_ok$status, 0L, info = ver_ok$error)
    expect_true(isTRUE(attr(ver_ok$result, "all_valid")))

    # 4. shift replay --mode verify -> exit 0
    rep_ver <- epwshiftr_cli(c(
        "--quiet",
        "shift",
        "replay",
        "--lock",
        auto_lock,
        "--spec",
        auto_spec,
        "--mode",
        "verify"
    ))
    expect_equal(rep_ver$status, 0L, info = rep_ver$error)
    expect_s3_class(rep_ver$result, "shift_verify_result")
    expect_true(isTRUE(attr(rep_ver$result, "all_valid")))

    # 5. shift replay --mode strict (rebound via --baseline-dir) -> exit 0 bit_exact
    strict_dir <- file.path(tmp, "replay-strict")
    strict_json_txt <- capture.output(
        strict_res <- epwshiftr_cli(c(
            "--json",
            "shift",
            "replay",
            "--lock",
            auto_lock,
            "--spec",
            auto_spec,
            "--mode",
            "strict",
            "--dir",
            strict_dir,
            "--baseline-dir",
            base_dir
        ))
    )
    expect_equal(strict_res$status, 0L, info = strict_res$error)
    expect_s3_class(strict_res$result, "shift_replay_result")
    expect_true(isTRUE(attr(strict_res$result, "all_bit_exact")))
    expect_true(isTRUE(attr(strict_res$result, "all_equivalent")))
    strict_parsed <- jsonlite::fromJSON(paste(strict_json_txt, collapse = "\n"))
    expect_identical(strict_parsed$mode, "strict")
    expect_true(isTRUE(strict_parsed$all_bit_exact))
    expect_true(isTRUE(strict_parsed$all_equivalent))

    # Strict replay fails with exit 1 when Spec does not match lock$spec_sha256.
    tampered_spec <- jsonlite::fromJSON(auto_spec, simplifyVector = FALSE)
    tampered_spec$control$output_layout <- "nested"
    tampered_spec_path <- cli_shift_test_write_config(
        tampered_spec,
        file.path(tmp, "tampered-spec.json")
    )
    strict_mismatch <- epwshiftr_cli(c(
        "--quiet",
        "shift",
        "replay",
        "--lock",
        auto_lock,
        "--spec",
        tampered_spec_path,
        "--mode",
        "strict",
        "--dir",
        file.path(tmp, "replay-strict-bad"),
        "--baseline-dir",
        base_dir
    ))
    expect_equal(strict_mismatch$status, 1L)
    expect_match(strict_mismatch$error, "spec_sha256")

    # Missing --spec in strict mode returns exit 2.
    missing_spec <- epwshiftr_cli(c(
        "--quiet",
        "shift",
        "replay",
        "--lock",
        auto_lock,
        "--mode",
        "strict",
        "--dir",
        file.path(tmp, "replay-strict-nospec")
    ))
    expect_equal(missing_spec$status, 2L)
    expect_match(missing_spec$error, "--spec")

    # 6. shift replay --mode upgrade with shifted baseline EPW:
    #    - Default tolerance -> materially_drifted -> exit 1 + chained lock written
    #    - Widened --tolerance -> numerically_equivalent -> exit 0 + human rendering
    shifted_epw <- file.path(tmp, "shifted-baselines", "SGP_Singapore.epw")
    dir.create(dirname(shifted_epw), recursive = TRUE)
    epw_obj <- suppressWarnings(EpwFile$new(base_epw))
    epw_dt <- data.table::copy(epw_obj$data())
    # Perturb inherited `wind_direction` by exactly 5 degrees (no psychrometric
    # or radiative coupling) so default tolerance (0.5 deg) flags material drift
    # and `--tolerance wind_direction=10` classifies it numerically equivalent.
    wd <- epw_dt$wind_direction
    wd_shifted <- data.table::fifelse(
        wd < 999 & wd >= 355,
        wd - 5,
        data.table::fifelse(wd < 999, wd + 5, wd)
    )
    data.table::set(epw_dt, j = "wind_direction", value = wd_shifted)
    epw_obj$set(epw_dt)
    epw_obj$save(shifted_epw, overwrite = TRUE)

    upg_drift_dir <- file.path(tmp, "replay-upgrade-drift")
    upg_lock_out <- file.path(tmp, "upgrade-chain.lock.json")
    upg_json_txt <- capture.output(
        upg_drift <- epwshiftr_cli(c(
            "--json",
            "shift",
            "replay",
            "--lock",
            auto_lock,
            "--spec",
            auto_spec,
            "--mode",
            "upgrade",
            "--dir",
            upg_drift_dir,
            "--baseline",
            paste0("Singapore=", shifted_epw),
            "--reference-dir",
            out_dir,
            "--lock-output",
            upg_lock_out
        ))
    )
    expect_equal(upg_drift$status, 1L)
    expect_null(upg_drift$error)
    expect_s3_class(upg_drift$result, "shift_replay_result")
    expect_false(isTRUE(attr(upg_drift$result, "all_equivalent")))
    expect_identical(
        upg_drift$result$classification[[1L]],
        "materially_drifted"
    )
    expect_true("baseline_epw" %in% upg_drift$result$drift_causes[[1L]])
    expect_true(file.exists(upg_lock_out))
    chained_lock <- jsonlite::fromJSON(upg_lock_out, simplifyVector = FALSE)
    expect_identical(
        chained_lock$parent_lock_sha256,
        repro__sha256_file(auto_lock)
    )
    upg_parsed <- jsonlite::fromJSON(paste(upg_json_txt, collapse = "\n"))
    expect_false(isTRUE(upg_parsed$all_equivalent))

    # Widening --tolerance makes the same upgrade numerically_equivalent (exit 0).
    upg_tol_dir <- file.path(tmp, "replay-upgrade-tol")
    upg_human <- withr::with_options(
        list(width = 100L),
        capture.output(
            upg_tol <- epwshiftr_cli(c(
                "shift",
                "replay",
                "--lock",
                auto_lock,
                "--spec",
                auto_spec,
                "--mode",
                "upgrade",
                "--dir",
                upg_tol_dir,
                "--baseline",
                paste0("Singapore=", shifted_epw),
                "--reference-dir",
                out_dir,
                "--tolerance",
                "wind_direction=10",
                "--no-write-lock"
            )),
            type = "message"
        )
    )
    expect_equal(upg_tol$status, 0L, info = upg_tol$error)
    expect_true(isTRUE(attr(upg_tol$result, "all_equivalent")))
    expect_identical(
        upg_tol$result$classification[[1L]],
        "numerically_equivalent"
    )
    expect_true(any(grepl("Workflow replay", upg_human)))
    expect_false(any(grepl("future_epw--", upg_human, fixed = TRUE)))
    expect_false(any(grepl("Hidden columns", upg_human, fixed = TRUE)))
    expect_true(any(grepl("wind_direction", upg_human, fixed = TRUE)))
    expect_true(any(grepl("baseline_epw", upg_human, fixed = TRUE)))
})

test_that("shift spec/lock --dir and shift replay --input work for aggregate_epw without EsgStore", {
    skip_on_cran()

    tmp <- withr::local_tempdir(pattern = "cli-repro-agg-")
    in_dir <- file.path(tmp, "annual")
    dir.create(in_dir, recursive = TRUE)

    epw_2020 <- file.path(in_dir, "sgp_2020.epw")
    epw_2021 <- file.path(in_dir, "sgp_2021.epw")
    file.copy(get_cache_epw(), epw_2020, overwrite = TRUE)
    file.copy(get_cache_epw(), epw_2021, overwrite = TRUE)

    agg_out <- file.path(tmp, "agg-out")
    agg_tbl <- data.table::data.table(
        site_id = c("sgp", "sgp"),
        year = c(2020L, 2021L),
        epw = c(epw_2020, epw_2021)
    )
    agg_res <- suppressWarnings(shift_epw_aggregate(
        x = agg_tbl,
        method = epw_aggregate("tmy3"),
        dir = agg_out,
        overwrite = TRUE,
        ui = shift_ui("none")
    ))
    expect_true(nrow(agg_res) == 1L)

    # Export spec & lock directly from --dir without creating any EsgStore.
    testthat::local_mocked_bindings(
        EsgStore = list(new = function(...) stop("Unexpected EsgStore access")),
        .package = "epwshiftr"
    )

    spec_p <- file.path(agg_out, "spec.json")
    lock_p <- file.path(agg_out, "lock.json")
    sp_res <- epwshiftr_cli(c(
        "--quiet",
        "shift",
        "spec",
        "--dir",
        agg_out,
        "--output",
        spec_p
    ))
    expect_equal(sp_res$status, 0L, info = sp_res$error)
    expect_identical(sp_res$result$pipeline, "aggregate_epw")

    lk_res <- epwshiftr_cli(c(
        "--quiet",
        "shift",
        "lock",
        "--dir",
        agg_out,
        "--output",
        lock_p
    ))
    expect_equal(lk_res$status, 0L, info = lk_res$error)
    expect_identical(lk_res$result$pipeline, "aggregate_epw")

    # Strict replay using keyed --input SITE:YEAR=PATH rebinding + masked lock_file.
    replay_dir <- file.path(tmp, "agg-replay")
    replay_lock_out <- file.path(tmp, "agg-replay.lock.json")
    rep_human <- withr::with_options(
        list(width = 100L),
        capture.output(
            rep_res <- suppressWarnings(epwshiftr_cli(c(
                "shift",
                "replay",
                "--lock",
                lock_p,
                "--spec",
                spec_p,
                "--mode",
                "strict",
                "--dir",
                replay_dir,
                "--lock-output",
                replay_lock_out,
                "--input",
                paste0("sgp:2020=", epw_2020),
                "--input",
                paste0("sgp:2021=", epw_2021)
            ))),
            type = "message"
        )
    )
    expect_equal(rep_res$status, 0L, info = rep_res$error)
    expect_true(isTRUE(attr(rep_res$result, "all_bit_exact")))
    expect_true(any(grepl("Lock File: <tempdir>/", rep_human, fixed = TRUE)))
    expect_false(any(grepl(
        store_normalize_path(tempdir()),
        rep_human,
        fixed = TRUE
    )))
    expect_false(any(grepl("aggregate_epw--", rep_human, fixed = TRUE)))
    expect_false(any(grepl("Hidden columns", rep_human, fixed = TRUE)))
})

test_that("shift replay CLI surfaces drift details beyond the 20-row table cap", {
    testthat::local_reproducible_output(crayon = FALSE, unicode = TRUE)

    n_rows <- 31L
    pids <- sprintf(
        "future_epw--Singapore--model%02d--ssp585--2060s--%012d",
        seq_len(n_rows),
        seq_len(n_rows)
    )
    is_drift <- seq_len(n_rows) > 20L
    stub <- data.table::data.table(
        product_id = pids,
        original_product_id = pids,
        pipeline = rep("future_epw", n_rows),
        site_id = rep("Singapore", n_rows),
        classification = data.table::fifelse(
            is_drift,
            "materially_drifted",
            "bit_exact"
        ),
        expected_sha256 = rep(strrep("a", 64L), n_rows),
        actual_sha256 = data.table::fifelse(
            is_drift,
            strrep("b", 64L),
            strrep("a", 64L)
        ),
        max_abs_diff = data.table::fifelse(is_drift, 2.5, 0),
        max_abs_diff_field = data.table::fifelse(
            is_drift,
            "dry_bulb_temperature",
            NA_character_
        ),
        drift_causes = lapply(is_drift, function(d) {
            if (d) "spec_modified" else character()
        }),
        qa_status = rep("pass", n_rows),
        path = sprintf("out_%02d.epw", seq_len(n_rows)),
        message = data.table::fifelse(
            is_drift,
            "exceeded tolerance",
            NA_character_
        )
    )
    data.table::setattr(
        stub,
        "class",
        c("shift_replay_result", "data.table", "data.frame")
    )
    data.table::setattr(stub, "mode", "upgrade")
    data.table::setattr(stub, "pipeline", "future_epw")
    data.table::setattr(stub, "all_bit_exact", FALSE)
    data.table::setattr(stub, "all_equivalent", FALSE)
    data.table::setattr(stub, "original_lock_sha256", strrep("c", 64L))
    data.table::setattr(stub, "new_lock_sha256", strrep("d", 64L))
    data.table::setattr(stub, "spec_sha256", strrep("e", 64L))
    data.table::setattr(stub, "new_lock_path", NA_character_)

    testthat::local_mocked_bindings(
        shift_replay = function(...) stub,
        .package = "epwshiftr"
    )

    out <- withr::with_options(
        list(width = 100L, cli.width = 100L),
        capture.output(
            res <- epwshiftr_cli(c(
                "shift",
                "replay",
                "--lock",
                "lock.json",
                "--spec",
                "spec.json",
                "--mode",
                "upgrade"
            )),
            type = "message"
        )
    )
    expect_equal(res$status, 1L)
    out_txt <- paste(out, collapse = "\n")
    expect_true(grepl("Outputs: 20/31 equivalent", out_txt, fixed = TRUE))
    expect_true(grepl("11 more rows", out_txt, fixed = TRUE))
    expect_true(grepl("Details", out_txt, fixed = TRUE))
    expect_true(grepl("model21", out_txt, fixed = TRUE))
    expect_true(grepl("dry_bulb_temperature", out_txt, fixed = TRUE))
    expect_true(grepl("spec_modified", out_txt, fixed = TRUE))
    expect_true(grepl(
        "... and 1 more output detail(s).",
        out_txt,
        fixed = TRUE
    ))
})

test_that("CLI help covers all reproducibility subcommands and Draft 2020-12 Spec", {
    missing_dir <- tempfile("help-no-store-")
    topics <- list(
        list(
            args = c("help", "shift", "spec"),
            pat = "Usage: epwshiftr shift spec"
        ),
        list(
            args = c("help", "shift", "lock"),
            pat = "Usage: epwshiftr shift lock"
        ),
        list(
            args = c("help", "shift", "verify"),
            pat = "Usage: epwshiftr shift verify"
        ),
        list(
            args = c("help", "shift", "replay"),
            pat = "Usage: epwshiftr shift replay"
        ),
        list(args = c("help", "shift", "run"), pat = "spec\\.schema\\.json"),
        list(
            args = c("help", "shift", "config", "example"),
            pat = "Draft 2020-12"
        )
    )
    for (tp in topics) {
        res <- cli_run(missing_dir, tp$args)
        expect_equal(res$status, 0L, info = paste(tp$args, collapse = " "))
        expect_match(paste(res$result, collapse = "\n"), tp$pat)
        expect_false(any(grepl(
            "shift-workflow-config\\.json",
            res$result
        )))
        expect_false(dir.exists(missing_dir))
    }
})

# vim: fdm=marker :
