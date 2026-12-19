repro_verify_test__expected_cols <- c(
    "product_id",
    "pipeline",
    "artifact_type",
    "site_id",
    "path",
    "status",
    "exists",
    "size_ok",
    "sha256_ok",
    "readback_ok",
    "expected_size",
    "actual_size",
    "expected_sha256",
    "actual_sha256",
    "recorded_qa_status",
    "recorded_acquisition_status",
    "recorded_usability_status",
    "message"
)

repro_verify_test__replay_stub <- function(
    product_id,
    original_product_id = product_id,
    pipeline = "future_epw",
    mode = "strict",
    classification = "bit_exact",
    max_abs_diff = 0,
    max_abs_diff_field = NA_character_,
    drift_causes = list(character()),
    path = NA_character_,
    message = NA_character_,
    all_bit_exact = identical(classification, "bit_exact"),
    all_equivalent = all(
        classification %in% c("bit_exact", "numerically_equivalent")
    ),
    new_lock_path = NA_character_
) {
    stub <- data.table::data.table(
        product_id = product_id,
        original_product_id = original_product_id,
        pipeline = pipeline,
        site_id = "Singapore",
        classification = classification,
        expected_sha256 = strrep("a", 64L),
        actual_sha256 = data.table::fifelse(
            classification == "bit_exact",
            strrep("a", 64L),
            strrep("b", 64L)
        ),
        max_abs_diff = max_abs_diff,
        max_abs_diff_field = max_abs_diff_field,
        drift_causes = drift_causes,
        qa_status = "pass",
        path = path,
        message = message
    )
    data.table::setattr(
        stub,
        "class",
        c("shift_replay_result", "data.table", "data.frame")
    )
    data.table::setattr(stub, "mode", mode)
    data.table::setattr(stub, "pipeline", pipeline)
    data.table::setattr(stub, "all_bit_exact", all_bit_exact)
    data.table::setattr(stub, "all_equivalent", all_equivalent)
    data.table::setattr(stub, "original_lock_sha256", strrep("c", 64L))
    data.table::setattr(stub, "new_lock_sha256", strrep("d", 64L))
    data.table::setattr(stub, "spec_sha256", strrep("e", 64L))
    data.table::setattr(stub, "new_lock_path", new_lock_path)
    stub
}

test_that("shift_verify verifies valid EPW and Parquet outputs across all 5 native pipelines", {
    tmp <- withr::local_tempdir()
    epw_src <- get_cache_epw()
    copy_epw <- function(rel) {
        p <- file.path(tmp, rel)
        dir.create(dirname(p), recursive = TRUE, showWarnings = FALSE)
        file.copy(epw_src, p)
        p
    }

    # 1. future_epw (on-disk lock.json + in-memory shift_lock S3 list)
    fut_epw <- copy_epw("future/outputs/sgp_2050s.epw")
    fut_lock <- repro_test__lock(
        "future_epw",
        outputs = list(repro_test__output_for_file(
            fut_epw,
            "outputs/sgp_2050s.epw",
            "future_epw--singapore--BCC-CSM2-MR--ssp585--2050s--morph--0123456789ab"
        )),
        external_references = NULL
    )
    fut_lock_path <- repro_test__write_lock(
        fut_lock,
        file.path(tmp, "future", "lock.json")
    )
    res_fut <- shift_verify(fut_lock_path)
    expect_s3_class(
        res_fut,
        c("shift_verify_result", "data.table", "data.frame")
    )
    expect_identical(names(res_fut), repro_verify_test__expected_cols)
    expect_identical(nrow(res_fut), 1L)
    expect_identical(res_fut$status, "ok")
    expect_true(
        res_fut$exists &&
            res_fut$size_ok &&
            res_fut$sha256_ok &&
            res_fut$readback_ok
    )
    expect_identical(res_fut$recorded_qa_status, "pass")
    expect_identical(res_fut$recorded_acquisition_status, "complete")
    expect_identical(res_fut$recorded_usability_status, "usable")
    expect_true(is.na(res_fut$message) && isTRUE(attr(res_fut, "all_valid")))
    expect_identical(attr(res_fut, "pipeline"), "future_epw")
    expect_identical(attr(res_fut, "spec_sha256"), repro_test__sha("a"))
    expect_identical(
        attr(res_fut, "lock_sha256"),
        repro__sha256_file(fut_lock_path)
    )

    fut_s3 <- structure(fut_lock, class = c("shift_lock", "list"))
    res_mem <- shift_verify(fut_s3, dir = file.path(tmp, "future"))
    expect_true(
        isTRUE(attr(res_mem, "all_valid")) && identical(res_mem$status, "ok")
    )
    expect_identical(
        attr(res_mem, "lock_sha256"),
        repro__canonical_sha256(fut_s3)
    )
    # Passing `store` for a delivered future_epw lock must preserve dirname(lock).
    expect_true(isTRUE(attr(
        shift_verify(fut_lock_path, store = tmp, strict = TRUE),
        "all_valid"
    )))

    # 2 & 3. extract_cmip6 & extract_era5 (real DuckDB Parquet)
    for (p in c("extract_cmip6", "extract_era5")) {
        pq <- repro_test__write_parquet(file.path(
            tmp,
            p,
            "blocks",
            "data.parquet"
        ))
        pid_p <- paste0(p, "--singapore--item--abcdef012345")
        lk <- repro_test__lock(
            p,
            outputs = list(repro_test__output_for_file(
                pq,
                "blocks/data.parquet",
                pid_p,
                pipeline = p,
                artifact_type = "parquet",
                usability_status = "not_evaluated",
                qa = NULL
            )),
            external_references = NULL
        )
        res <- shift_verify(lk, dir = file.path(tmp, p))
        expect_identical(res$status, "ok", info = p)
        expect_true(
            res$readback_ok &&
                is.na(res$recorded_qa_status) &&
                isTRUE(attr(res, "all_valid")),
            info = p
        )
        expect_identical(
            res$recorded_usability_status,
            "not_evaluated",
            info = p
        )
        if (identical(p, "extract_era5")) {
            ext_lock <- repro_test__write_lock(
                lk,
                file.path(tmp, "outside", "extract-era5-lock.json")
            )
            expect_match(shift_verify(ext_lock)$message, "store-relative")
            shift_verify(ext_lock, store = file.path(tmp, p), strict = TRUE)
            shift_replay(
                lock = ext_lock,
                mode = "verify",
                store = file.path(tmp, p),
                strict = TRUE
            )
            expect_false(grepl(
                "store-relative",
                shift_verify(
                    ext_lock,
                    files = stats::setNames(
                        file.path(tmp, "nope.parquet"),
                        pid_p
                    )
                )$message,
                fixed = TRUE
            ))
        }
    }

    # 4. reanalysis_epw (valid EPW with QA warn -> lenient status = "ok")
    era_epw <- copy_epw("era5_epw/epw/sgp_2020.epw")
    era_lock <- repro_test__lock(
        "reanalysis_epw",
        outputs = list(repro_test__output_for_file(
            era_epw,
            "epw/sgp_2020.epw",
            "reanalysis_epw--singapore--era5--2020--abcdef012345",
            pipeline = "reanalysis_epw",
            usability_status = "usable_with_warnings",
            qa = list(
                status = "warn",
                readback_verified = TRUE,
                warning_count = 2L,
                abnormal_replaced = 0L,
                physical_issues = 2L,
                summary = NULL
            )
        )),
        external_references = NULL
    )
    res_era <- shift_verify(era_lock, dir = file.path(tmp, "era5_epw"))
    expect_identical(res_era$status, "ok")
    expect_true(res_era$readback_ok && isTRUE(attr(res_era, "all_valid")))
    expect_identical(res_era$recorded_qa_status, "warn")
    expect_identical(res_era$recorded_usability_status, "usable_with_warnings")
    expect_match(res_era$message, "warn")

    # 5. aggregate_epw (valid EPW)
    agg_epw <- copy_epw("agg/epw/sgp_tmy3.epw")
    agg_lock <- repro_test__lock(
        "aggregate_epw",
        outputs = list(repro_test__output_for_file(
            agg_epw,
            "epw/sgp_tmy3.epw",
            "aggregate_epw--singapore--tmy3--abcdef012345",
            pipeline = "aggregate_epw"
        )),
        external_references = NULL
    )
    res_agg <- shift_verify(agg_lock, dir = file.path(tmp, "agg"))
    expect_true(
        identical(res_agg$status, "ok") &&
            res_agg$readback_ok &&
            isTRUE(attr(res_agg, "all_valid"))
    )
})

test_that("shift_verify detects tampered, truncated, corrupted-timeline, and missing EPWs", {
    tmp <- withr::local_tempdir()
    epw_src <- get_cache_epw()
    orig_lines <- readLines(epw_src, warn = FALSE)

    same_len_epw <- file.path(tmp, "same_len.epw")
    file.copy(epw_src, same_len_epw)
    out_same <- repro_test__output_for_file(
        same_len_epw,
        "same_len.epw",
        "future_epw--singapore--tampered--000000000001"
    )
    raw_bytes <- readBin(
        same_len_epw,
        what = "raw",
        n = file.info(same_len_epw)$size
    )
    raw_bytes[[which(raw_bytes == charToRaw("S"))[[1L]]]] <- charToRaw("T")
    writeBin(raw_bytes, same_len_epw)

    trunc_epw <- file.path(tmp, "truncated.epw")
    file.copy(epw_src, trunc_epw)
    out_trunc <- repro_test__output_for_file(
        trunc_epw,
        "truncated.epw",
        "future_epw--singapore--truncated--000000000002"
    )
    writeLines(orig_lines[seq_len(120L)], trunc_epw)

    broken_epw <- file.path(tmp, "broken_timeline.epw")
    broken_lines <- orig_lines
    broken_lines[[10L]] <- broken_lines[[9L]]
    writeLines(broken_lines, broken_epw)
    out_broken <- repro_test__output_for_file(
        broken_epw,
        "broken_timeline.epw",
        "future_epw--singapore--broken--000000000003"
    )

    dir.create(file.path(tmp, "actually_a_dir.epw"))
    lock <- repro_test__lock(
        "future_epw",
        outputs = list(
            out_same,
            out_trunc,
            out_broken,
            repro_test__output_for_file(
                epw_src,
                "does_not_exist.epw",
                "future_epw--singapore--missing--000000000004"
            ),
            repro_test__output_for_file(
                epw_src,
                "actually_a_dir.epw",
                "future_epw--singapore--isdir--000000000005"
            ),
            repro_test__output_for_file(
                epw_src,
                NULL,
                "future_epw--singapore--no-hint--000000000006"
            )
        ),
        external_references = NULL
    )
    res <- shift_verify(lock, dir = tmp)
    expect_false(isTRUE(attr(res, "all_valid")))
    expect_identical(
        res$status,
        c(
            "sha256_mismatch",
            "size_mismatch",
            "readback_failed",
            "missing",
            "missing",
            "missing"
        )
    )
    expect_true(
        res$size_ok[[1L]] && !res$sha256_ok[[1L]] && res$readback_ok[[1L]]
    )
    expect_false(
        res$size_ok[[2L]] || res$sha256_ok[[2L]] || res$readback_ok[[2L]]
    )
    expect_match(res$message[[2L]], "size mismatch", ignore.case = TRUE)
    expect_true(
        res$size_ok[[3L]] && res$sha256_ok[[3L]] && !res$readback_ok[[3L]]
    )
    expect_match(res$message[[3L]], "EPW readback failed")
    expect_true(
        all(!res$exists[4:6]) &&
            is.na(res$size_ok[[4L]]) &&
            is.na(res$sha256_ok[[4L]]) &&
            is.na(res$readback_ok[[4L]])
    )
    expect_match(res$message[[5L]], "directory")
    expect_true(is.na(res$path[[6L]]))
})

test_that("shift_verify resolves relocated files via `files` mapping", {
    tmp <- withr::local_tempdir()
    relocated_epw <- file.path(withr::local_tempdir(), "moved_weather.epw")
    file.copy(get_cache_epw(), relocated_epw)

    pid1 <- "future_epw--singapore--relocated--000000000010"
    pid2 <- "future_epw--singapore--no-hint-relocated--000000000011"
    lock <- repro_test__lock(
        "future_epw",
        outputs = list(
            repro_test__output_for_file(
                relocated_epw,
                "old_subdir/gone.epw",
                pid1
            ),
            repro_test__output_for_file(relocated_epw, NULL, pid2)
        ),
        external_references = NULL
    )
    expect_identical(
        shift_verify(lock, dir = tmp)$status,
        c("missing", "missing")
    )
    res_ok <- shift_verify(
        lock,
        dir = tmp,
        files = stats::setNames(c(relocated_epw, relocated_epw), c(pid1, pid2))
    )
    expect_identical(res_ok$status, c("ok", "ok"))
    expect_true(all(res_ok$readback_ok) && isTRUE(attr(res_ok, "all_valid")))
})

test_that("shift_verify handles recorded QA fail and readback_verified = FALSE", {
    tmp <- withr::local_tempdir()
    epw_path <- file.path(tmp, "sgp.epw")
    file.copy(get_cache_epw(), epw_path)

    lock <- repro_test__lock(
        "future_epw",
        outputs = list(
            repro_test__output_for_file(
                epw_path,
                "sgp.epw",
                "future_epw--singapore--qa-fail--000000000020",
                usability_status = "unusable",
                qa = list(
                    status = "fail",
                    readback_verified = TRUE,
                    warning_count = 0L,
                    abnormal_replaced = 5L,
                    physical_issues = 10L,
                    summary = NULL
                )
            ),
            repro_test__output_for_file(
                epw_path,
                "sgp.epw",
                "future_epw--singapore--qa-unreadback--000000000021",
                usability_status = "unusable",
                qa = list(
                    status = "pass",
                    readback_verified = FALSE,
                    warning_count = 0L,
                    abnormal_replaced = 0L,
                    physical_issues = 0L,
                    summary = NULL
                )
            )
        ),
        external_references = NULL
    )
    res <- shift_verify(lock, dir = tmp)
    expect_identical(res$status, c("qa_failed", "qa_failed"))
    expect_true(all(res$exists & res$size_ok & res$sha256_ok & res$readback_ok))
    expect_identical(res$recorded_qa_status, c("fail", "pass"))
    expect_match(res$message[[1L]], "qa\\$status == 'fail'")
    expect_match(res$message[[2L]], "qa\\$readback_verified == FALSE")
    expect_false(isTRUE(attr(res, "all_valid")))
})

test_that("shift_verify detects corrupted Parquet files even when hashes match", {
    tmp <- withr::local_tempdir()
    bad_pq <- file.path(tmp, "corrupt_{braces}.parquet")
    writeLines("definitely not a parquet binary file", bad_pq)
    good_pq <- repro_test__write_parquet(file.path(tmp, "valid.parquet"))

    lock <- repro_test__lock(
        "extract_cmip6",
        outputs = list(
            repro_test__output_for_file(
                bad_pq,
                "corrupt_{braces}.parquet",
                "extract_cmip6--singapore--bad-pq--000000000030",
                pipeline = "extract_cmip6",
                artifact_type = "parquet",
                usability_status = "not_evaluated",
                qa = NULL
            ),
            repro_test__output_for_file(
                good_pq,
                "valid.parquet",
                "extract_cmip6--singapore--good-pq--000000000031",
                pipeline = "extract_cmip6",
                artifact_type = "parquet",
                usability_status = "not_evaluated",
                qa = NULL
            )
        ),
        external_references = NULL
    )
    res <- shift_verify(lock, dir = tmp, readback = TRUE)
    expect_identical(res$status, c("readback_failed", "ok"))
    expect_true(all(res$size_ok & res$sha256_ok))
    expect_identical(res$readback_ok, c(FALSE, TRUE))
    expect_match(res$message[[1L]], "Parquet readback failed")
    expect_false(isTRUE(attr(res, "all_valid")))
    expect_error(
        shift_verify(lock, dir = tmp, readback = TRUE, strict = TRUE),
        "Lock verification failed: 1 of 2 output"
    )

    res_no_rb <- shift_verify(lock, dir = tmp, readback = FALSE)
    expect_identical(res_no_rb$status, c("ok", "ok"))
    expect_true(
        all(is.na(res_no_rb$readback_ok)) &&
            isTRUE(attr(res_no_rb, "all_valid"))
    )

    json_path <- file.path(tmp, "artifact.json")
    jsonlite::write_json(list(ok = TRUE), json_path, auto_unbox = TRUE)
    json_lock <- repro_test__lock(
        "extract_cmip6",
        outputs = list(repro_test__output_for_file(
            json_path,
            "artifact.json",
            "extract_cmip6--singapore--json--000000000032",
            pipeline = "extract_cmip6",
            artifact_type = "json",
            usability_status = "not_evaluated",
            qa = NULL
        )),
        external_references = NULL
    )
    expect_error(shift_verify(json_lock, dir = tmp))
    rb_json <- repro_verify__readback(
        json_path,
        "json",
        get_ddb_conn = function() stop("should not be called")
    )
    expect_false(rb_json$ok)
    expect_match(rb_json$message, "Unsupported artifact_type")
})

test_that("shift_verify handles 0-output locks, strict mode, invalid locks, and print method", {
    tmp <- withr::local_tempdir()
    res_empty <- shift_verify(
        repro_test__lock(
            "extract_cmip6",
            outputs = list(),
            external_references = NULL
        ),
        dir = tmp,
        strict = TRUE
    )
    expect_s3_class(
        res_empty,
        c("shift_verify_result", "data.table", "data.frame")
    )
    expect_identical(nrow(res_empty), 0L)
    expect_identical(names(res_empty), repro_verify_test__expected_cols)
    expect_type(res_empty$product_id, "character")
    expect_type(res_empty$exists, "logical")
    expect_type(res_empty$expected_size, "double")
    expect_true(isTRUE(attr(res_empty, "all_valid")))
    out_empty_txt <- capture.output(ret_empty <- print(res_empty))
    expect_identical(ret_empty, res_empty)
    expect_true(any(grepl("0/0 output", out_empty_txt, fixed = TRUE)))

    epw_path <- file.path(tmp, "ok.epw")
    file.copy(get_cache_epw(), epw_path)
    ok_lock <- repro_test__lock(
        "future_epw",
        outputs = list(repro_test__output_for_file(
            epw_path,
            "ok.epw",
            "future_epw--singapore--strict-ok--000000000040"
        )),
        external_references = NULL
    )
    expect_true(isTRUE(attr(
        shift_verify(ok_lock, dir = tmp, strict = TRUE),
        "all_valid"
    )))

    fail_lock <- repro_test__lock(
        "future_epw",
        outputs = list(repro_test__output_for_file(
            epw_path,
            "missing_for_strict.epw",
            "future_epw--singapore--strict-fail--000000000041"
        )),
        external_references = NULL
    )
    expect_error(
        shift_verify(fail_lock, dir = tmp, strict = TRUE),
        "strict-fail.*missing|missing.*strict-fail|Lock verification failed"
    )
    res_fail <- shift_verify(fail_lock, dir = tmp)
    fail_txt <- capture.output(ret_fail <- print(res_fail))
    expect_identical(ret_fail, res_fail)
    expect_true(
        any(grepl("0/1 output", fail_txt, fixed = TRUE)) &&
            any(grepl("missing: 1", fail_txt, fixed = TRUE))
    )

    bad_lock <- ok_lock
    bad_lock$schema_version <- "9.9.9"
    expect_error(shift_verify(bad_lock, dir = tmp))
    expect_error(shift_verify(repro_test__write_lock(
        bad_lock,
        file.path(tmp, "bad_lock.json")
    )))

    malformed_path <- file.path(tmp, "malformed.json")
    writeLines("{bad json", malformed_path)
    expect_error(shift_verify(malformed_path), "Failed to parse lock JSON")
    expect_error(
        shift_verify(file.path(tmp, "no_such_lock.json")),
        "does not exist"
    )
    expect_error(
        shift_verify(data.frame(a = 1)),
        "path to a lock JSON file or a parsed lock list"
    )
    expect_error(shift_verify(ok_lock, dir = tmp, files = c(epw_path)))

    # Compact default print hides absolute local paths and respects n / verbose
    ok_res <- shift_verify(ok_lock, dir = tmp)
    ok_compact <- capture.output(print(ok_res, width = 80L))
    expect_true(any(grepl("Lock Verification \\[future_epw\\]", ok_compact)))
    expect_false(any(grepl(tmp, ok_compact, fixed = TRUE)))
    ok_verbose <- capture.output(print(ok_res, verbose = TRUE))
    expect_true(any(grepl("expected_sha256", ok_verbose, fixed = TRUE)))

    # Replay print compact vs verbose mode
    replay_stub <- repro_verify_test__replay_stub(
        product_id = "aggregate_epw--Singapore--tmy--111111111111",
        original_product_id = "aggregate_epw--Singapore--tmy--000000000000",
        pipeline = "aggregate_epw",
        mode = "upgrade",
        classification = "materially_drifted",
        max_abs_diff = 1.25,
        max_abs_diff_field = "dry_bulb_temperature",
        drift_causes = list("spec_modified"),
        path = file.path(tmp, "out.epw"),
        message = "exceeded tolerance",
        new_lock_path = file.path(tmp, "lock.json")
    )

    rep_compact <- capture.output(print(replay_stub, width = 80L))
    expect_true(any(grepl(
        "Workflow Replay \\[aggregate_epw",
        rep_compact
    )))
    expect_true(any(grepl("dry_bulb_temperature", rep_compact, fixed = TRUE)))
    expect_true(any(grepl("spec_modified", rep_compact, fixed = TRUE)))
    expect_false(any(grepl("exceeded tolerance", rep_compact, fixed = TRUE)))
    expect_false(any(grepl(tmp, rep_compact, fixed = TRUE)))

    rep_verbose <- capture.output(print(replay_stub, verbose = TRUE))
    expect_true(any(grepl("expected_sha256", rep_verbose, fixed = TRUE)))
    expect_true(any(grepl(tmp, rep_verbose, fixed = TRUE)))

    # Inf and NA max_abs_diff surface concise structural message in Details
    inf_stub <- data.table::copy(replay_stub)
    data.table::set(inf_stub, j = "max_abs_diff", value = Inf)
    data.table::set(
        inf_stub,
        j = "max_abs_diff_field",
        value = "ceiling_height"
    )
    data.table::set(inf_stub, j = "drift_causes", value = list("baseline_epw"))
    data.table::set(
        inf_stub,
        j = "message",
        value = "EPW missing-sentinel mask mismatch in field 'ceiling_height' (8760 hour(s) differ)."
    )
    inf_out <- paste(
        capture.output(print(inf_stub, width = 100L)),
        collapse = "\n"
    )
    expect_true(grepl("max_diff = Inf (ceiling_height)", inf_out, fixed = TRUE))
    expect_true(grepl("causes: baseline_epw", inf_out, fixed = TRUE))
    expect_true(grepl(
        "missing-sentinel mask mismatch in field 'ceiling_height'",
        inf_out,
        fixed = TRUE
    ))

    na_stub <- data.table::copy(replay_stub)
    data.table::set(na_stub, j = "max_abs_diff", value = NA_real_)
    data.table::set(na_stub, j = "max_abs_diff_field", value = NA_character_)
    data.table::set(na_stub, j = "drift_causes", value = list(character()))
    data.table::set(
        na_stub,
        j = "message",
        value = "SHA-256 differs and original artifact is unavailable on disk for numeric comparison."
    )
    na_out <- paste(
        capture.output(print(na_stub, width = 100L)),
        collapse = "\n"
    )
    expect_true(grepl("Details", na_out, fixed = TRUE))
    expect_true(grepl(
        "original artifact is unavailable on disk",
        na_out,
        fixed = TRUE
    ))
})

test_that("repro printers adapt product_id width to console width without dropping columns", {
    testthat::local_reproducible_output(crayon = FALSE, unicode = TRUE)
    tmp <- withr::local_tempdir("repro-print-width-")
    epw_path <- file.path(tmp, "ok.epw")
    file.copy(get_cache_epw(), epw_path)

    long_pid <- "future_epw--Singapore--MIROC6--ssp585--2060s--0123456789ab"
    short_expected <- "Singapore--MIROC6--ssp585--2060s--0123456789ab"
    lock_path <- repro_test__write_lock(
        repro_test__lock(
            "future_epw",
            outputs = list(repro_test__output_for_file(
                epw_path,
                "ok.epw",
                long_pid
            )),
            external_references = NULL
        ),
        file.path(tmp, "lock.json")
    )
    lock_obj <- shift_lock(lock_path)
    ver_res <- shift_verify(lock_path, dir = tmp)

    lock_100 <- capture.output(print(lock_obj, width = 100L))
    expect_true(any(grepl(short_expected, lock_100, fixed = TRUE)))
    expect_false(any(grepl("Hidden columns", lock_100, fixed = TRUE)))

    ver_100 <- capture.output(print(ver_res, width = 100L))
    expect_true(any(grepl(short_expected, ver_100, fixed = TRUE)))
    expect_false(any(grepl("Hidden columns", ver_100, fixed = TRUE)))

    ver_opt_100 <- withr::with_options(
        list(width = 100L),
        capture.output(print(ver_res))
    )
    expect_true(any(grepl(short_expected, ver_opt_100, fixed = TRUE)))

    ver_80 <- capture.output(print(ver_res, width = 80L))
    expect_false(any(grepl(short_expected, ver_80, fixed = TRUE)))
    expect_false(any(grepl("Hidden columns", ver_80, fixed = TRUE)))

    rep_res <- repro_verify_test__replay_stub(
        product_id = long_pid,
        pipeline = "future_epw",
        path = epw_path
    )

    rep_100 <- capture.output(print(rep_res, width = 100L))
    expect_true(any(grepl(short_expected, rep_100, fixed = TRUE)))
    expect_false(any(grepl("Hidden columns", rep_100, fixed = TRUE)))

    rep_80 <- capture.output(print(rep_res, width = 80L))
    expect_false(any(grepl("Hidden columns", rep_80, fixed = TRUE)))
})

# vim: fdm=marker :
