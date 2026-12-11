repro_replay_test__expected_cols <- c(
    "product_id",
    "original_product_id",
    "pipeline",
    "site_id",
    "classification",
    "expected_sha256",
    "actual_sha256",
    "max_abs_diff",
    "max_abs_diff_field",
    "drift_causes",
    "qa_status",
    "path",
    "message"
)

repro_replay_test__expected_attrs <- c(
    "mode",
    "pipeline",
    "original_lock_sha256",
    "new_lock_sha256",
    "spec_sha256",
    "new_lock",
    "new_lock_path",
    "all_bit_exact",
    "all_equivalent"
)

repro_replay_test__write_dt_parquet <- function(dt, path) {
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    conn <- ddb_connect(":memory:")
    on.exit(ddb_disconnect(conn, shutdown = TRUE), add = TRUE)
    duckdb::duckdb_register(conn, "replay_cmp_tbl", dt, overwrite = TRUE)
    ddb_exec(
        conn,
        sprintf(
            "COPY replay_cmp_tbl TO %s (FORMAT PARQUET)",
            ddb_literal(conn, store_normalize_path(path))
        )
    )
    path
}

repro_replay_test__edit_epw_col <- function(src_path, dest_path, col, fn) {
    dir.create(dirname(dest_path), recursive = TRUE, showWarnings = FALSE)
    lines <- readLines(src_path, warn = FALSE)
    header <- lines[seq_len(8L)]
    dt <- data.table::fread(
        src_path,
        skip = 8L,
        header = FALSE,
        colClasses = list(character = c(6L, 28L)),
        showProgress = FALSE
    )
    data.table::setnames(dt, EPW_FILE_COLUMNS)
    data.table::set(dt, j = col, value = fn(dt[[col]]))
    body_path <- tempfile(fileext = ".csv")
    on.exit(unlink(body_path), add = TRUE)
    data.table::fwrite(dt, body_path, col.names = FALSE, quote = FALSE)
    body <- readLines(body_path, warn = FALSE)
    writeLines(c(header, body), dest_path, useBytes = TRUE)
    dest_path
}

test_that("repro_replay__default_tolerances returns physical defaults and validates overrides", {
    epw_tols <- repro_replay__default_tolerances("epw")
    expect_true(is.numeric(epw_tols))
    expect_true(all(names(EPW_FILE_FIELD_SPECS) %in% names(epw_tols)))
    expect_true(".default" %in% names(epw_tols))
    expect_equal(unname(epw_tols[["dry_bulb_temperature"]]), 0.01)
    expect_equal(unname(epw_tols[["dew_point_temperature"]]), 0.01)
    expect_equal(unname(epw_tols[["relative_humidity"]]), 0.1)
    expect_equal(unname(epw_tols[["atmospheric_pressure"]]), 1.0)
    expect_equal(unname(epw_tols[["global_horizontal_radiation"]]), 0.5)
    expect_equal(unname(epw_tols[["global_horizontal_illuminance"]]), 10)
    expect_equal(unname(epw_tols[["wind_speed"]]), 0.05)
    expect_equal(unname(epw_tols[["total_sky_cover"]]), 0)
    expect_equal(unname(epw_tols[["present_weather_observation"]]), 0)
    expect_equal(unname(epw_tols[["aerosol_optical_depth"]]), 0.001)
    expect_equal(unname(epw_tols[[".default"]]), 1e-4)

    pq_tols <- repro_replay__default_tolerances("parquet")
    expect_identical(pq_tols, c(.default = 1e-6))

    # Scalar unnamed override applies to all fields + .default
    scalar_epw <- repro_replay__default_tolerances("epw", overrides = 0.25)
    expect_true(all(scalar_epw == 0.25))
    scalar_zero <- repro_replay__default_tolerances("parquet", overrides = 0)
    expect_identical(scalar_zero, c(.default = 0))

    # Named single-field override mutates only that field (does not overwrite all)
    named_one <- repro_replay__default_tolerances(
        "epw",
        overrides = c(dry_bulb_temperature = 0.2)
    )
    expect_equal(unname(named_one[["dry_bulb_temperature"]]), 0.2)
    expect_equal(unname(named_one[["relative_humidity"]]), 0.1)
    expect_equal(unname(named_one[[".default"]]), 1e-4)

    # Named parquet override appends column tolerance alongside .default
    named_pq <- repro_replay__default_tolerances(
        "parquet",
        overrides = c(value = 1e-3, .default = 1e-5)
    )
    expect_equal(unname(named_pq[["value"]]), 1e-3)
    expect_equal(unname(named_pq[[".default"]]), 1e-5)

    # Idempotent and empty numeric vector safe
    expect_identical(
        repro_replay__default_tolerances("epw", overrides = epw_tols),
        epw_tols
    )
    expect_identical(
        repro_replay__default_tolerances("epw", overrides = numeric()),
        epw_tols
    )

    # Validation errors
    expect_error(
        repro_replay__default_tolerances("epw", overrides = "0.1"),
        "numeric"
    )
    expect_error(
        repro_replay__default_tolerances("epw", overrides = -0.01),
        ">= 0"
    )
    expect_error(
        repro_replay__default_tolerances("epw", overrides = NA_real_),
        "finite"
    )
    expect_error(
        repro_replay__default_tolerances("epw", overrides = Inf),
        "finite"
    )
    expect_error(
        repro_replay__default_tolerances("epw", overrides = c(0.1, 0.2)),
        "non-empty names"
    )
    expect_error(
        repro_replay__default_tolerances(
            "epw",
            overrides = c(
                dry_bulb_temperature = 0.1,
                dry_bulb_temperature = 0.2
            )
        ),
        "duplicate"
    )
})

test_that("repro_replay__compare_epw handles header/EOL edits, sub-tolerance deltas, drift, sentinels, and timeline mismatches", {
    tmp <- withr::local_tempdir()
    orig_epw <- file.path(tmp, "orig.epw")
    file.copy(get_cache_epw(), orig_epw)

    # 1. Identical EPW
    res_same <- repro_replay__compare_epw(orig_epw, orig_epw)
    expect_true(isTRUE(res_same$equivalent))
    expect_equal(res_same$max_abs_diff, 0)
    expect_true(is.na(res_same$max_abs_diff_field))

    # 2. Header comment + timestamp + CRLF EOL changes only -> numerically identical
    hdr_epw <- file.path(tmp, "header_eol.epw")
    raw_lines <- readLines(orig_epw, warn = FALSE)
    raw_lines[[
        6L
    ]] <- "COMMENTS 1,Replayed on 2026-12-11T00:00:00Z with epwshiftr"
    raw_lines[[7L]] <- "COMMENTS 2,Different comment metadata"
    con <- file(hdr_epw, open = "wb")
    writeBin(
        charToRaw(paste0(paste(raw_lines, collapse = "\r\n"), "\r\n")),
        con
    )
    close(con)
    expect_false(identical(
        repro__sha256_file(orig_epw),
        repro__sha256_file(hdr_epw)
    ))
    res_hdr <- repro_replay__compare_epw(orig_epw, hdr_epw)
    expect_true(isTRUE(res_hdr$equivalent))
    expect_equal(res_hdr$max_abs_diff, 0)
    expect_true(is.na(res_hdr$max_abs_diff_field))

    # 3. Sub-tolerance numeric delta (dry_bulb +0.005 <= 0.01)
    sub_epw <- repro_replay_test__edit_epw_col(
        orig_epw,
        file.path(tmp, "sub_tol.epw"),
        "dry_bulb_temperature",
        function(v) {
            v[[10L]] <- v[[10L]] + 0.005
            v
        }
    )
    res_sub <- repro_replay__compare_epw(orig_epw, sub_epw)
    expect_true(isTRUE(res_sub$equivalent))
    expect_equal(res_sub$max_abs_diff, 0.005, tolerance = 1e-9)
    expect_identical(res_sub$max_abs_diff_field, "dry_bulb_temperature")

    # Tight scalar tolerance = 0 catches sub-tolerance delta
    res_strict_tol <- repro_replay__compare_epw(
        orig_epw,
        sub_epw,
        tolerances = 0
    )
    expect_false(isTRUE(res_strict_tol$equivalent))
    expect_identical(res_strict_tol$max_abs_diff_field, "dry_bulb_temperature")

    # 4. Temperature drift > tolerance (0.1 > 0.01)
    temp_epw <- repro_replay_test__edit_epw_col(
        orig_epw,
        file.path(tmp, "temp_drift.epw"),
        "dry_bulb_temperature",
        function(v) {
            v[[25L]] <- v[[25L]] + 0.1
            v
        }
    )
    res_temp <- repro_replay__compare_epw(orig_epw, temp_epw)
    expect_false(isTRUE(res_temp$equivalent))
    expect_equal(res_temp$max_abs_diff, 0.1, tolerance = 1e-9)
    expect_identical(res_temp$max_abs_diff_field, "dry_bulb_temperature")

    # Custom tolerance override allows 0.1 temperature delta
    res_temp_ok <- repro_replay__compare_epw(
        orig_epw,
        temp_epw,
        tolerances = c(dry_bulb_temperature = 0.2)
    )
    expect_true(isTRUE(res_temp_ok$equivalent))

    # 5. Radiation drift > tolerance (2.0 > 0.5)
    rad_epw <- repro_replay_test__edit_epw_col(
        orig_epw,
        file.path(tmp, "rad_drift.epw"),
        "global_horizontal_radiation",
        function(v) {
            v[[12L]] <- v[[12L]] + 2.0
            v
        }
    )
    res_rad <- repro_replay__compare_epw(orig_epw, rad_epw)
    expect_false(isTRUE(res_rad$equivalent))
    expect_equal(res_rad$max_abs_diff, 2.0, tolerance = 1e-9)
    expect_identical(res_rad$max_abs_diff_field, "global_horizontal_radiation")

    # 6. Missing-sentinel flip (valid -> 99.9) -> Inf
    sent_epw <- repro_replay_test__edit_epw_col(
        orig_epw,
        file.path(tmp, "sentinel_flip.epw"),
        "dry_bulb_temperature",
        function(v) {
            v[[5L]] <- 99.9
            v
        }
    )
    res_sent <- repro_replay__compare_epw(orig_epw, sent_epw)
    expect_false(isTRUE(res_sent$equivalent))
    expect_true(is.infinite(res_sent$max_abs_diff))
    expect_identical(res_sent$max_abs_diff_field, "dry_bulb_temperature")

    # 7. All-missing field on both sides -> diff = 0, equivalent = TRUE
    all_miss_a <- repro_replay_test__edit_epw_col(
        orig_epw,
        file.path(tmp, "all_miss_a.epw"),
        "snow_depth",
        function(v) rep(999, length(v))
    )
    all_miss_b <- repro_replay_test__edit_epw_col(
        all_miss_a,
        file.path(tmp, "all_miss_b.epw"),
        "snow_depth",
        function(v) rep(999, length(v))
    )
    res_all_miss <- repro_replay__compare_epw(all_miss_a, all_miss_b)
    expect_true(isTRUE(res_all_miss$equivalent))
    expect_equal(res_all_miss$max_abs_diff, 0)

    # 8. Timeline mismatch (hour altered & row count truncated)
    bad_hr_epw <- repro_replay_test__edit_epw_col(
        orig_epw,
        file.path(tmp, "bad_hour.epw"),
        "hour",
        function(v) {
            v[[1L]] <- 2L
            v
        }
    )
    res_hr <- repro_replay__compare_epw(orig_epw, bad_hr_epw)
    expect_false(isTRUE(res_hr$equivalent))
    expect_true(is.infinite(res_hr$max_abs_diff))
    expect_identical(res_hr$max_abs_diff_field, "timeline")

    trunc_epw <- file.path(tmp, "trunc.epw")
    writeLines(raw_lines[seq_len(100L)], trunc_epw)
    res_trunc <- repro_replay__compare_epw(orig_epw, trunc_epw)
    expect_false(isTRUE(res_trunc$equivalent))
    expect_true(is.infinite(res_trunc$max_abs_diff))
    expect_identical(res_trunc$max_abs_diff_field, "timeline")
})

test_that("repro_replay__compare_parquet handles row reordering, tolerances, NA masks, keys, schema, 0-row, and shared conn", {
    tmp <- withr::local_tempdir()
    orig_pq <- repro_test__write_parquet(
        file.path(tmp, "orig.parquet"),
        n = 24L
    )

    conn <- ddb_connect(":memory:")
    on.exit(
        if (ddb_is_valid(conn)) ddb_disconnect(conn, shutdown = TRUE),
        add = TRUE
    )
    orig_dt <- data.table::as.data.table(ddb_query(
        conn,
        sprintf(
            "SELECT * FROM read_parquet(%s)",
            ddb_literal(conn, store_normalize_path(orig_pq))
        )
    ))

    # 1. Reordered rows -> numerically identical (uses shared conn without closing it)
    reord_dt <- orig_dt[rev(seq_len(nrow(orig_dt)))]
    reord_pq <- repro_replay_test__write_dt_parquet(
        reord_dt,
        file.path(tmp, "reord.parquet")
    )
    res_reord <- repro_replay__compare_parquet(orig_pq, reord_pq, conn = conn)
    expect_true(ddb_is_valid(conn))
    expect_true(isTRUE(res_reord$equivalent))
    expect_equal(res_reord$max_abs_diff, 0)
    expect_true(is.na(res_reord$max_abs_diff_field))

    # 2. Reordered rows + sub-tolerance numeric delta (5e-7 <= 1e-6)
    sub_dt <- data.table::copy(reord_dt)
    data.table::set(
        sub_dt,
        i = 3L,
        j = "value",
        value = sub_dt$value[[3L]] + 5e-7
    )
    sub_pq <- repro_replay_test__write_dt_parquet(
        sub_dt,
        file.path(tmp, "sub.parquet")
    )
    res_sub <- repro_replay__compare_parquet(orig_pq, sub_pq)
    expect_true(isTRUE(res_sub$equivalent))
    expect_lt(abs(res_sub$max_abs_diff - 5e-7), 1e-12)
    expect_identical(res_sub$max_abs_diff_field, "value")

    # 3. Drift > tolerance (1e-4 > 1e-6) and override to pass
    drift_dt <- data.table::copy(reord_dt)
    data.table::set(
        drift_dt,
        i = 1L,
        j = "value",
        value = drift_dt$value[[1L]] + 1e-4
    )
    drift_pq <- repro_replay_test__write_dt_parquet(
        drift_dt,
        file.path(tmp, "drift.parquet")
    )
    res_drift <- repro_replay__compare_parquet(orig_pq, drift_pq)
    expect_false(isTRUE(res_drift$equivalent))
    expect_equal(res_drift$max_abs_diff, 1e-4, tolerance = 1e-10)
    expect_identical(res_drift$max_abs_diff_field, "value")

    res_drift_ok <- repro_replay__compare_parquet(
        orig_pq,
        drift_pq,
        tolerances = c(value = 1e-3)
    )
    expect_true(isTRUE(res_drift_ok$equivalent))

    # 4. NA mask mismatch -> Inf
    na_dt <- data.table::copy(orig_dt)
    data.table::set(na_dt, i = 5L, j = "value", value = NA_real_)
    na_pq <- repro_replay_test__write_dt_parquet(
        na_dt,
        file.path(tmp, "na_mask.parquet")
    )
    res_na <- repro_replay__compare_parquet(orig_pq, na_pq)
    expect_false(isTRUE(res_na$equivalent))
    expect_true(is.infinite(res_na$max_abs_diff))
    expect_identical(res_na$max_abs_diff_field, "value")

    # 5. Key column mismatch -> Inf
    key_dt <- data.table::copy(orig_dt)
    data.table::set(key_dt, i = 1L, j = "site_id", value = "chongqing")
    key_pq <- repro_replay_test__write_dt_parquet(
        key_dt,
        file.path(tmp, "key_diff.parquet")
    )
    res_key <- repro_replay__compare_parquet(orig_pq, key_pq)
    expect_false(isTRUE(res_key$equivalent))
    expect_true(is.infinite(res_key$max_abs_diff))
    expect_identical(res_key$max_abs_diff_field, "site_id")

    # 6. Schema & row count mismatch
    extra_col_dt <- data.table::copy(orig_dt)
    data.table::set(extra_col_dt, j = "extra", value = 1L)
    schema_pq <- repro_replay_test__write_dt_parquet(
        extra_col_dt,
        file.path(tmp, "schema.parquet")
    )
    res_schema <- repro_replay__compare_parquet(orig_pq, schema_pq)
    expect_false(isTRUE(res_schema$equivalent))
    expect_true(is.infinite(res_schema$max_abs_diff))
    expect_identical(res_schema$max_abs_diff_field, "schema")

    short_pq <- repro_replay_test__write_dt_parquet(
        orig_dt[seq_len(10L)],
        file.path(tmp, "short.parquet")
    )
    res_short <- repro_replay__compare_parquet(orig_pq, short_pq)
    expect_false(isTRUE(res_short$equivalent))
    expect_true(is.infinite(res_short$max_abs_diff))
    expect_identical(res_short$max_abs_diff_field, "row_count")

    # 7. Zero-row Parquets with matching schema
    empty_dt <- orig_dt[0L]
    empty_a <- repro_replay_test__write_dt_parquet(
        empty_dt,
        file.path(tmp, "empty_a.parquet")
    )
    empty_b <- repro_replay_test__write_dt_parquet(
        empty_dt,
        file.path(tmp, "empty_b.parquet")
    )
    res_empty <- repro_replay__compare_parquet(empty_a, empty_b)
    expect_true(isTRUE(res_empty$equivalent))
    expect_equal(res_empty$max_abs_diff, 0)
})

test_that("repro_replay__match_outputs pairs exact product_id, logical dimensions, missing, and extra upgrade outputs", {
    make_item <- function(pid, model, exp = "ssp585", scale = "monthly") {
        repro_test__output_for_file(
            path_hint = paste0("outputs/", model, ".epw"),
            product_id = pid,
            pipeline = "future_epw",
            site_id = "chongqing",
            file_size = 1000L,
            sha256 = repro_test__sha("c"),
            dimensions = list(
                source_id = model,
                experiment_id = exp,
                variant_label = "r1i1p1f1",
                grid_label = "gn",
                period = "2050s",
                method = "morph",
                scale = scale
            )
        )
    }

    o1 <- make_item("future_epw--chongqing--BCC--000000000001", "BCC-CSM2-MR")
    o2 <- make_item("future_epw--chongqing--ECE--000000000002", "EC-Earth3")
    o3 <- make_item("future_epw--chongqing--MRI--000000000003", "MRI-ESM2-0")

    # New lock: o1 exact product_id match, o2 new product_id (logical match),
    # o3 missing, n4 brand-new model added during upgrade.
    n1 <- o1
    n2 <- make_item("future_epw--chongqing--ECE--999999999999", "EC-Earth3")
    n2$dimensions$reconstruction <- NULL
    n4 <- make_item("future_epw--chongqing--GFD--000000000004", "GFDL-ESM4")

    orig_lock <- repro_test__lock("future_epw", outputs = list(o1, o2, o3))
    new_lock <- repro_test__lock("future_epw", outputs = list(n1, n2, n4))

    pairs <- repro_replay__match_outputs(orig_lock, new_lock)
    expect_length(pairs, 4L)

    expect_identical(pairs[[1L]]$match_type, "product_id")
    expect_identical(pairs[[1L]]$orig_item$product_id, o1$product_id)
    expect_identical(pairs[[1L]]$new_item$product_id, n1$product_id)

    expect_identical(pairs[[2L]]$match_type, "logical")
    expect_identical(pairs[[2L]]$orig_item$product_id, o2$product_id)
    expect_identical(pairs[[2L]]$new_item$product_id, n2$product_id)

    expect_identical(pairs[[3L]]$match_type, "missing")
    expect_identical(pairs[[3L]]$orig_item$product_id, o3$product_id)
    expect_null(pairs[[3L]]$new_item)

    expect_identical(pairs[[4L]]$match_type, "new")
    expect_null(pairs[[4L]]$orig_item)
    expect_identical(pairs[[4L]]$new_item$product_id, n4$product_id)

    # Empty locks return empty list
    empty_lock <- repro_test__lock("future_epw", outputs = list())
    expect_identical(
        repro_replay__match_outputs(empty_lock, empty_lock),
        list()
    )
})

test_that("repro_replay__attribute_drift detects all 7 evidence-only causes with zero speculation", {
    # 0. Identical locks -> empty character()
    fut_orig <- repro_test__lock("future_epw")
    fut_orig$outputs[[1L]]$dimensions <- list(
        source_id = "BCC-CSM2-MR",
        experiment_id = "ssp585",
        variant_label = "r1i1p1f1",
        grid_label = "gn",
        method = "morph"
    )
    fut_same <- unserialize(serialize(fut_orig, NULL))
    expect_identical(
        repro_replay__attribute_drift(
            fut_orig,
            fut_same,
            fut_orig$outputs[[1L]],
            fut_same$outputs[[1L]]
        ),
        character()
    )

    # Cross-node replica failover (only used_replica / access_candidates changed)
    # must NOT fabricate upstream_climate_file drift!
    fut_replica <- unserialize(serialize(fut_orig, NULL))
    fut_replica$inputs$cmip6_files[[
        1L
    ]]$used_replica$data_node <- "esgf-replica2.dkrz.de"
    fut_replica$inputs$cmip6_files[[1L]]$used_replica$replica <- TRUE
    expect_identical(
        repro_replay__attribute_drift(
            fut_orig,
            fut_replica,
            fut_orig$outputs[[1L]],
            fut_replica$outputs[[1L]]
        ),
        character()
    )

    # Different runtime file_key (e.g. subset_blocks vs full-file store),
    # v-prefixed vs bare version ("v20200101" vs "20200101"), and cross-node
    # instance_id / dataset_id suffixes must NOT trigger upstream_climate_file!
    fut_equiv_cmip <- unserialize(serialize(fut_orig, NULL))
    fut_equiv_cmip$inputs$cmip6_files[[1L]]$file_key <- "subset-block-fresh-key"
    fut_equiv_cmip$inputs$cmip6_files[[1L]]$version <- paste0(
        "v",
        sub("^[vV]", "", fut_orig$inputs$cmip6_files[[1L]]$version)
    )
    fut_equiv_cmip$inputs$cmip6_files[[1L]]$instance_id <- paste0(
        sub("\\|.*$", "", fut_orig$inputs$cmip6_files[[1L]]$instance_id),
        "|esgf-replica2.dkrz.de"
    )
    fut_equiv_cmip$inputs$cmip6_files[[1L]]$dataset_id <- paste0(
        sub("\\|.*$", "", fut_orig$inputs$cmip6_files[[1L]]$dataset_id),
        "|esgf-replica2.dkrz.de"
    )
    expect_identical(
        repro_replay__attribute_drift(
            fut_orig,
            fut_equiv_cmip,
            fut_orig$outputs[[1L]],
            fut_equiv_cmip$outputs[[1L]]
        ),
        character()
    )

    # 1. upstream_climate_file (version / tracking_id / checksum / instance_id)
    for (field in c(
        "version",
        "tracking_id",
        "checksum",
        "instance_id"
    )) {
        lk <- unserialize(serialize(fut_orig, NULL))
        lk$inputs$cmip6_files[[1L]][[field]] <- if (
            identical(field, "checksum")
        ) {
            repro_test__sha("9")
        } else {
            paste0(lk$inputs$cmip6_files[[1L]][[field]], "-v2")
        }
        expect_identical(
            repro_replay__attribute_drift(
                fut_orig,
                lk,
                fut_orig$outputs[[1L]],
                lk$outputs[[1L]]
            ),
            "upstream_climate_file",
            info = field
        )
    }

    # When ALL scientific/content identity fields are absent, file_key acts as
    # fallback identity and still attributes upstream_climate_file drift.
    fut_key_only_a <- unserialize(serialize(fut_orig, NULL))
    for (fld in c("tracking_id", "checksum", "instance_id", "dataset_id")) {
        fut_key_only_a$inputs$cmip6_files[[1L]][[fld]] <- NULL
    }
    fut_key_only_b <- unserialize(serialize(fut_key_only_a, NULL))
    fut_key_only_b$inputs$cmip6_files[[1L]]$file_key <- "other-fallback-key"
    expect_identical(
        repro_replay__attribute_drift(
            fut_key_only_a,
            fut_key_only_b,
            fut_key_only_a$outputs[[1L]],
            fut_key_only_b$outputs[[1L]]
        ),
        "upstream_climate_file"
    )

    # Changing an UNRELATED model's CMIP6 file does not blame BCC-CSM2-MR
    other_cmip <- repro_test__cmip6_file()
    other_cmip$file_key <- "cmip6-file-ece"
    other_cmip$source_id <- "EC-Earth3"
    fut_two_orig <- unserialize(serialize(fut_orig, NULL))
    fut_two_orig$inputs$cmip6_files <- list(
        fut_orig$inputs$cmip6_files[[1L]],
        other_cmip
    )
    fut_two_new <- unserialize(serialize(fut_two_orig, NULL))
    fut_two_new$inputs$cmip6_files[[2L]]$version <- "20260101"
    expect_identical(
        repro_replay__attribute_drift(
            fut_two_orig,
            fut_two_new,
            fut_two_orig$outputs[[1L]],
            fut_two_new$outputs[[1L]]
        ),
        character()
    )

    # Changing a model's historical reference file DOES blame its ssp585 future EPW
    hist_cmip <- repro_test__cmip6_file()
    hist_cmip$file_key <- "cmip6-file-hist"
    hist_cmip$experiment_id <- "historical"
    fut_hist_orig <- unserialize(serialize(fut_orig, NULL))
    fut_hist_orig$inputs$cmip6_files <- list(
        fut_orig$inputs$cmip6_files[[1L]],
        hist_cmip
    )
    fut_hist_new <- unserialize(serialize(fut_hist_orig, NULL))
    fut_hist_new$inputs$cmip6_files[[2L]]$tracking_id <- "hdl:21.14100/hist-v2"
    expect_identical(
        repro_replay__attribute_drift(
            fut_hist_orig,
            fut_hist_new,
            fut_hist_orig$outputs[[1L]],
            fut_hist_new$outputs[[1L]]
        ),
        "upstream_climate_file"
    )

    # 2. baseline_epw (scoped by site_id)
    fut_base <- unserialize(serialize(fut_orig, NULL))
    fut_base$inputs$baseline_epws[[1L]]$sha256 <- repro_test__sha("f")
    fut_base$outputs[[1L]]$baseline_epw_sha256 <- repro_test__sha("f")
    expect_identical(
        repro_replay__attribute_drift(
            fut_orig,
            fut_base,
            fut_orig$outputs[[1L]],
            fut_base$outputs[[1L]]
        ),
        "baseline_epw"
    )

    # 3. input_epws (aggregate_epw: ignores filename_hint relocation, detects sha256/year)
    agg_orig <- repro_test__lock("aggregate_epw")
    agg_reloc <- unserialize(serialize(agg_orig, NULL))
    agg_reloc$inputs$input_epws[[1L]]$filename_hint <- "moved/cq_2020.epw"
    expect_identical(
        repro_replay__attribute_drift(
            agg_orig,
            agg_reloc,
            agg_orig$outputs[[1L]],
            agg_reloc$outputs[[1L]]
        ),
        character()
    )
    agg_chg <- unserialize(serialize(agg_orig, NULL))
    agg_chg$inputs$input_epws[[1L]]$sha256 <- repro_test__sha("e")
    expect_identical(
        repro_replay__attribute_drift(
            agg_orig,
            agg_chg,
            agg_orig$outputs[[1L]],
            agg_chg$outputs[[1L]]
        ),
        "input_epws"
    )

    # 4. reanalysis_input (ignores filename_hint, detects asset sha256 / elevation / access)
    re_orig <- repro_test__lock("reanalysis_epw")
    re_reloc <- unserialize(serialize(re_orig, NULL))
    re_reloc$inputs$reanalysis$assets[[
        1L
    ]]$filename_hint <- "moved/era5_2020.nc"
    expect_identical(
        repro_replay__attribute_drift(
            re_orig,
            re_reloc,
            re_orig$outputs[[1L]],
            re_reloc$outputs[[1L]]
        ),
        character()
    )
    re_chg <- unserialize(serialize(re_orig, NULL))
    re_chg$inputs$reanalysis$assets[[1L]]$sha256 <- repro_test__sha("f")
    expect_identical(
        repro_replay__attribute_drift(
            re_orig,
            re_chg,
            re_orig$outputs[[1L]],
            re_chg$outputs[[1L]]
        ),
        "reanalysis_input"
    )

    # 5. package_or_recipe (version, recipe_version, config_hash, reanalysis impl sha,
    #    aggregate fn_hash/options — and NOT data-dependent selected_years!)
    fut_pkg <- unserialize(serialize(fut_orig, NULL))
    fut_pkg$environment$epwshiftr_version <- "0.2.0"
    expect_identical(
        repro_replay__attribute_drift(
            fut_orig,
            fut_pkg,
            fut_orig$outputs[[1L]],
            fut_pkg$outputs[[1L]]
        ),
        "package_or_recipe"
    )

    fut_recipe <- unserialize(serialize(fut_orig, NULL))
    fut_recipe$resolved_execution$transforms[[1L]]$recipe_version <- "2.0.0"
    expect_identical(
        repro_replay__attribute_drift(
            fut_orig,
            fut_recipe,
            fut_orig$outputs[[1L]],
            fut_recipe$outputs[[1L]]
        ),
        "package_or_recipe"
    )

    re_impl <- unserialize(serialize(re_orig, NULL))
    re_impl$resolved_execution$reanalysis_options$implementation_sha256 <- repro_test__sha(
        "d"
    )
    expect_identical(
        repro_replay__attribute_drift(
            re_orig,
            re_impl,
            re_orig$outputs[[1L]],
            re_impl$outputs[[1L]]
        ),
        "package_or_recipe"
    )

    agg_sel_only <- unserialize(serialize(agg_orig, NULL))
    agg_sel_only$resolved_execution$aggregate$selected_years[[1L]]$Jan <- 2021L
    expect_identical(
        repro_replay__attribute_drift(
            agg_orig,
            agg_sel_only,
            agg_orig$outputs[[1L]],
            agg_sel_only$outputs[[1L]]
        ),
        character()
    )

    agg_fn <- unserialize(serialize(agg_orig, NULL))
    agg_fn$resolved_execution$aggregate$fn_hash <- "newhash123"
    expect_identical(
        repro_replay__attribute_drift(
            agg_orig,
            agg_fn,
            agg_orig$outputs[[1L]],
            agg_fn$outputs[[1L]]
        ),
        "package_or_recipe"
    )

    # 6. environment (r_version / platform / dependencies, separate from epwshiftr_version)
    fut_env <- unserialize(serialize(fut_orig, NULL))
    fut_env$environment$r_version <- "4.5.0"
    fut_env$environment$dependencies$collapse <- "2.2.0"
    expect_identical(
        repro_replay__attribute_drift(
            fut_orig,
            fut_env,
            fut_orig$outputs[[1L]],
            fut_env$outputs[[1L]]
        ),
        "environment"
    )

    # 7. spec_modified
    fut_spec <- unserialize(serialize(fut_orig, NULL))
    fut_spec$spec_sha256 <- repro_test__sha("d")
    expect_identical(
        repro_replay__attribute_drift(
            fut_orig,
            fut_spec,
            fut_orig$outputs[[1L]],
            fut_spec$outputs[[1L]]
        ),
        "spec_modified"
    )

    # Multi-cause combination
    fut_multi <- unserialize(serialize(fut_orig, NULL))
    fut_multi$inputs$cmip6_files[[1L]]$version <- "20260501"
    fut_multi$environment$epwshiftr_version <- "0.2.0"
    fut_multi$environment$platform <- "x86_64-pc-linux-gnu"
    fut_multi$spec_sha256 <- repro_test__sha("e")
    expect_identical(
        repro_replay__attribute_drift(
            fut_orig,
            fut_multi,
            fut_orig$outputs[[1L]],
            fut_multi$outputs[[1L]]
        ),
        c(
            "upstream_climate_file",
            "package_or_recipe",
            "environment",
            "spec_modified"
        )
    )
})

test_that("repro_replay__build_result builds typed 0-row and multi-tier shift_replay_result tables", {
    tmp <- withr::local_tempdir()
    ref_dir <- file.path(tmp, "ref")
    new_dir <- file.path(tmp, "new")
    dir.create(file.path(ref_dir, "outputs"), recursive = TRUE)
    dir.create(file.path(new_dir, "outputs"), recursive = TRUE)

    # 1. Zero-row typed result
    empty_lock <- repro_test__lock("future_epw", outputs = list())
    res_zero <- repro_replay__build_result(
        orig_lock = empty_lock,
        new_lock = empty_lock,
        mode = "strict",
        original_lock_sha256 = repro_test__sha("1"),
        new_lock_sha256 = repro_test__sha("2"),
        spec_sha256 = repro_test__sha("a"),
        new_lock_path = file.path(new_dir, "lock.json")
    )
    expect_s3_class(
        res_zero,
        c("shift_replay_result", "data.table", "data.frame")
    )
    expect_identical(names(res_zero), repro_replay_test__expected_cols)
    expect_identical(nrow(res_zero), 0L)
    expect_true(is.list(res_zero$drift_causes))
    expect_true(is.numeric(res_zero$max_abs_diff))
    expect_true(all(
        repro_replay_test__expected_attrs %in% names(attributes(res_zero))
    ))
    expect_true(isTRUE(attr(res_zero, "all_bit_exact")))
    expect_true(isTRUE(attr(res_zero, "all_equivalent")))
    expect_identical(attr(res_zero, "mode"), "strict")
    expect_identical(attr(res_zero, "pipeline"), "future_epw")

    # 2. Prepare artifacts for bit_exact, numerically_equivalent, materially_drifted,
    #    missing original artifact, missing output, and extra new output
    ref_epw1 <- file.path(ref_dir, "outputs", "o1.epw")
    ref_epw2 <- file.path(ref_dir, "outputs", "o2.epw")
    ref_epw3 <- file.path(ref_dir, "outputs", "o3.epw")
    file.copy(get_cache_epw(), ref_epw1)
    file.copy(get_cache_epw(), ref_epw2)
    file.copy(get_cache_epw(), ref_epw3)

    new_epw1 <- file.path(new_dir, "outputs", "o1.epw")
    file.copy(ref_epw1, new_epw1) # bit_exact

    new_epw2 <- repro_replay_test__edit_epw_col(
        ref_epw2,
        file.path(new_dir, "outputs", "o2.epw"),
        "dry_bulb_temperature",
        function(v) {
            v[[1L]] <- v[[1L]] + 0.004
            v
        }
    ) # numerically_equivalent

    new_epw3 <- repro_replay_test__edit_epw_col(
        ref_epw3,
        file.path(new_dir, "outputs", "o3.epw"),
        "dry_bulb_temperature",
        function(v) {
            v[[1L]] <- v[[1L]] + 0.5
            v
        }
    ) # materially_drifted

    new_epw4 <- file.path(new_dir, "outputs", "o4.epw")
    repro_replay_test__edit_epw_col(
        ref_epw1,
        new_epw4,
        "dry_bulb_temperature",
        function(v) {
            v[[1L]] <- v[[1L]] + 0.002
            v
        }
    ) # original unavailable on disk -> materially_drifted with NA max_abs_diff

    new_epw_extra <- file.path(new_dir, "outputs", "o_extra.epw")
    file.copy(ref_epw1, new_epw_extra)

    make_out <- function(path, hint, pid, model) {
        repro_test__output_for_file(
            path = path,
            path_hint = hint,
            product_id = pid,
            pipeline = "future_epw",
            site_id = "chongqing",
            dimensions = list(source_id = model)
        )
    }

    orig_outs <- list(
        make_out(
            ref_epw1,
            "outputs/o1.epw",
            "future_epw--chongqing--m1--000000000001",
            "M1"
        ),
        make_out(
            ref_epw2,
            "outputs/o2.epw",
            "future_epw--chongqing--m2--000000000002",
            "M2"
        ),
        make_out(
            ref_epw3,
            "outputs/o3.epw",
            "future_epw--chongqing--m3--000000000003",
            "M3"
        ),
        repro_test__output_for_file(
            path_hint = "outputs/missing_ref.epw",
            product_id = "future_epw--chongqing--m4--000000000004",
            pipeline = "future_epw",
            site_id = "chongqing",
            file_size = 1000L,
            sha256 = repro_test__sha("f"),
            dimensions = list(source_id = "M4")
        ),
        repro_test__output_for_file(
            path_hint = "outputs/o5.epw",
            product_id = "future_epw--chongqing--m5--000000000005",
            pipeline = "future_epw",
            site_id = "chongqing",
            file_size = 1000L,
            sha256 = repro_test__sha("e"),
            dimensions = list(source_id = "M5")
        )
    )
    new_outs <- list(
        make_out(
            new_epw1,
            "outputs/o1.epw",
            "future_epw--chongqing--m1--000000000001",
            "M1"
        ),
        make_out(
            new_epw2,
            "outputs/o2.epw",
            "future_epw--chongqing--m2--000000000002",
            "M2"
        ),
        make_out(
            new_epw3,
            "outputs/o3.epw",
            "future_epw--chongqing--m3--000000000003",
            "M3"
        ),
        make_out(
            new_epw4,
            "outputs/o4.epw",
            "future_epw--chongqing--m4--000000000004",
            "M4"
        ),
        make_out(
            new_epw_extra,
            "outputs/o_extra.epw",
            "future_epw--chongqing--m7--000000000007",
            "M7"
        )
    )

    orig_lock <- repro_test__lock("future_epw", outputs = orig_outs)
    new_lock <- repro_test__lock("future_epw", outputs = new_outs)
    new_lock$environment$epwshiftr_version <- "0.2.0"

    res <- repro_replay__build_result(
        orig_lock = orig_lock,
        new_lock = new_lock,
        mode = "upgrade",
        original_lock_sha256 = repro_test__sha("1"),
        new_lock_sha256 = repro_test__sha("2"),
        spec_sha256 = repro_test__sha("a"),
        new_lock_path = file.path(new_dir, "lock.json"),
        new_dir = new_dir,
        reference_dir = ref_dir
    )

    expect_identical(nrow(res), 6L)
    expect_identical(
        res$classification,
        c(
            "bit_exact",
            "numerically_equivalent",
            "materially_drifted",
            "materially_drifted",
            "missing",
            "materially_drifted"
        )
    )
    expect_equal(res$max_abs_diff[[1L]], 0)
    expect_equal(res$max_abs_diff[[2L]], 0.004, tolerance = 1e-9)
    expect_identical(res$max_abs_diff_field[[2L]], "dry_bulb_temperature")
    expect_equal(res$max_abs_diff[[3L]], 0.5, tolerance = 1e-9)
    expect_true(is.na(res$max_abs_diff[[4L]]))
    expect_match(res$message[[4L]], "unavailable")
    expect_true(is.na(res$product_id[[5L]]))
    expect_true(is.na(res$original_product_id[[6L]]))
    expect_identical(res$drift_causes[[2L]], "package_or_recipe")
    expect_false(isTRUE(attr(res, "all_bit_exact")))
    expect_false(isTRUE(attr(res, "all_equivalent")))

    # 3. files override resolves relocated original artifact for numeric equivalence
    reloc_orig <- repro_test__lock(
        "future_epw",
        outputs = list(orig_outs[[2L]])
    )
    reloc_new <- repro_test__lock("future_epw", outputs = list(new_outs[[2L]]))
    res_files <- repro_replay__build_result(
        orig_lock = reloc_orig,
        new_lock = reloc_new,
        mode = "upgrade",
        original_lock_sha256 = repro_test__sha("1"),
        spec_sha256 = repro_test__sha("a"),
        new_dir = new_dir,
        reference_dir = NULL,
        files = stats::setNames(ref_epw2, orig_outs[[2L]]$product_id)
    )
    expect_identical(res_files$classification, "numerically_equivalent")
    expect_false(isTRUE(attr(res_files, "all_bit_exact")))
    expect_true(isTRUE(attr(res_files, "all_equivalent")))
    expect_identical(res_files$drift_causes[[1L]], character())

    # 4. Parquet comparison through build_result
    pq_ref <- repro_test__write_parquet(
        file.path(ref_dir, "blocks", "tas.parquet"),
        n = 12L
    )
    conn <- ddb_connect(":memory:")
    on.exit(ddb_disconnect(conn, shutdown = TRUE), add = TRUE)
    pq_dt <- data.table::as.data.table(ddb_query(
        conn,
        sprintf(
            "SELECT * FROM read_parquet(%s)",
            ddb_literal(conn, store_normalize_path(pq_ref))
        )
    ))
    pq_dt <- pq_dt[rev(seq_len(nrow(pq_dt)))]
    data.table::set(
        pq_dt,
        i = 1L,
        j = "value",
        value = pq_dt$value[[1L]] + 1e-7
    )
    pq_new <- repro_replay_test__write_dt_parquet(
        pq_dt,
        file.path(new_dir, "blocks", "tas.parquet")
    )
    pq_pid <- "extract_cmip6--chongqing--BCC-CSM2-MR--ssp245--tas--0123456789ab"
    pq_orig_lock <- repro_test__lock(
        "extract_cmip6",
        outputs = list(repro_test__output_for_file(
            path = pq_ref,
            path_hint = "blocks/tas.parquet",
            product_id = pq_pid,
            pipeline = "extract_cmip6",
            artifact_type = "parquet",
            site_id = "chongqing",
            usability_status = "not_evaluated",
            qa = NULL
        ))
    )
    pq_new_lock <- repro_test__lock(
        "extract_cmip6",
        outputs = list(repro_test__output_for_file(
            path = pq_new,
            path_hint = "blocks/tas.parquet",
            product_id = pq_pid,
            pipeline = "extract_cmip6",
            artifact_type = "parquet",
            site_id = "chongqing",
            usability_status = "not_evaluated",
            qa = NULL
        ))
    )
    res_pq <- repro_replay__build_result(
        orig_lock = pq_orig_lock,
        new_lock = pq_new_lock,
        mode = "upgrade",
        original_lock_sha256 = repro_test__sha("1"),
        spec_sha256 = repro_test__sha("a"),
        new_dir = new_dir,
        reference_dir = ref_dir
    )
    expect_identical(res_pq$classification, "numerically_equivalent")
    expect_lt(abs(res_pq$max_abs_diff - 1e-7), 1e-12)
    expect_identical(res_pq$max_abs_diff_field, "value")
    expect_true(isTRUE(attr(res_pq, "all_equivalent")))
    expect_true(is.na(res_pq$qa_status))

    # 5. Invalid tolerances fails fast even on 0-row / bit_exact inputs
    expect_error(
        repro_replay__build_result(
            orig_lock = empty_lock,
            new_lock = empty_lock,
            mode = "strict",
            original_lock_sha256 = repro_test__sha("1"),
            spec_sha256 = repro_test__sha("a"),
            tolerances = -1
        ),
        ">= 0"
    )
})
