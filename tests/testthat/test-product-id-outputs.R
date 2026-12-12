# Helper to run a minimal offline staged collect -> extract -> morph -> write
# pipeline into isolated store and export directories for product_id / outputs tests.
# pid_test__run_staged_pipeline {{{
pid_test__run_staged_pipeline <- function(
    epw_path,
    site_id = "test_site",
    nc_path,
    store_path,
    export_dir,
    transform = daily_transform("epwshiftr", variables = "temperature"),
    grid_label = "gn",
    source_id = "BCC-CSM2-MR",
    experiment_id = "ssp585",
    variant_label = "r1i1p1f1",
    period_name = "2060s",
    year = 2060L,
    extraction_method = "nearest",
    prefix = "pid-staged"
) {
    docs <- esgf_test__file_docs(
        nc_path,
        variable_id = "tas",
        datetime_start = sprintf("%d-01-01T00:00:00Z", year),
        datetime_end = sprintf("%d-12-31T23:59:59Z", year),
        frequency = "day",
        table_id = "day"
    )
    data.table::set(docs, j = "id", value = paste0(prefix, "-tas|dataset-1"))
    data.table::set(docs, j = "source_id", value = source_id)
    data.table::set(docs, j = "experiment_id", value = experiment_id)
    data.table::set(docs, j = "variant_label", value = variant_label)
    data.table::set(docs, j = "grid_label", value = grid_label)
    calls <- new.env(parent = emptyenv())
    shift_test__mock_collect(docs, calls)

    req <- shift_request(
        project = "CMIP6",
        scenarios = experiment_id,
        variables = "tas",
        frequency = "day"
    )
    site <- shift_site(
        id = site_id,
        lon = 103.98,
        lat = 1.37,
        label = site_id,
        epw = epw_path
    )
    periods <- stats::setNames(list(as.integer(year)), period_name)
    files <- shift_collect(req, store = store_path, ui = shift_ui("none"))
    climate <- shift_extract(
        files,
        sites = site,
        periods = do.call(epw_morph_periods, periods),
        time = c(
            sprintf("%d-01-01T00:00:00Z", year),
            sprintf("%d-12-31T23:59:59Z", year)
        ),
        extraction_method = extraction_method,
        ui = shift_ui("none")
    )
    morphed <- suppressWarnings(shift_morph(
        climate,
        transform = transform,
        reference = climate,
        strict = FALSE,
        ui = shift_ui("none")
    ))
    epws <- shift_write(
        morphed,
        dir = "outputs/future-epw",
        export_dir = export_dir,
        ui = shift_ui("none")
    )
    list(
        run_id = epws@ids$run_id,
        store_path = store_path,
        export_dir = export_dir,
        morphed = morphed,
        epws = epws,
        run = shift_get(epws@ids$run_id, store = store_path)
    )
}
# }}}

test_that("product_id builders are deterministic, '--'-delimited, and collision-resistant", {
    tr_a <- product_id__resolve_transform_identity(
        recipe = list(
            name = "original_morphing",
            recipe_version = 1L,
            backend = "original_morphing",
            options = list(z_opt = 2, a_opt = "x", neg = -0.0)
        )
    )
    tr_a_reordered <- product_id__resolve_transform_identity(
        recipe = list(
            name = "original_morphing",
            recipe_version = 1L,
            backend = "original_morphing",
            options = list(neg = 0.0, a_opt = "x", z_opt = 2)
        )
    )

    base_identity <- list(
        site_id = "CN--Beijing",
        baseline_epw_sha256 = strrep("a", 64L),
        source_id = "EC-Earth3",
        experiment_id = "ssp585",
        variant_label = "r1i1p1f1",
        grid_label = "gr",
        period = "2050s",
        period_years = c(2051L, 2050L),
        extraction_method = "nearest",
        output_type = "representative_year"
    )
    base_ref <- list(
        experiment = "historical",
        period = "baseline",
        years = c(2014L, 1985L),
        match = c("variant_label", "source_id", "grid_label")
    )
    base_ref_reordered <- list(
        experiment = "historical",
        period = "baseline",
        years = c(1985L, 2014L),
        match = c("grid_label", "source_id", "variant_label")
    )

    id1 <- product_id__future_epw(
        identity = base_identity,
        transform = tr_a,
        reference = base_ref
    )
    id2 <- product_id__future_epw(
        identity = utils::modifyList(
            base_identity,
            list(
                period_years = c(2050L, 2051L, 2050L),
                sequence_id = "",
                weather_year = NA_integer_
            )
        ),
        transform = tr_a_reordered,
        reference = base_ref_reordered
    )

    expect_identical(id1, id2)
    parts <- strsplit(id1, "--", fixed = TRUE)[[1L]]
    expect_identical(parts[[1L]], "future_epw")
    # Internal '--' inside site_id collapses to '-' so '--' stays unambiguous.
    expect_identical(parts[[2L]], "CN-Beijing")
    expect_identical(parts[[3L]], "EC-Earth3")
    expect_identical(parts[[4L]], "r1i1p1f1")
    expect_identical(parts[[5L]], "gr")
    expect_identical(parts[[6L]], "ssp585")
    expect_identical(parts[[7L]], "2050s")
    expect_identical(parts[[8L]], "original_morphing")
    expect_match(parts[[length(parts)]], "^[0-9a-f]{12}$")

    # Changing baseline SHA, option value, extraction method, seed, weather year,
    # period_years under the same period label, reference period/years, or
    # calibration/observed_reference scientific fields must NEVER collide on
    # product_id. Query filter `match` and download route `access` are excluded
    # from canonical identity so ShiftRun and standalone ShiftOutputs match.
    id_diff_baseline <- product_id__future_epw(
        identity = utils::modifyList(
            base_identity,
            list(baseline_epw_sha256 = strrep("b", 64L))
        ),
        transform = tr_a,
        reference = base_ref
    )
    tr_diff_opt <- tr_a
    tr_diff_opt$options$z_opt <- 3
    id_diff_opt <- product_id__future_epw(
        identity = base_identity,
        transform = tr_diff_opt,
        reference = base_ref
    )
    id_diff_seed <- product_id__future_epw(
        identity = utils::modifyList(
            base_identity,
            list(stochastic_seed = 42L)
        ),
        transform = tr_a,
        reference = base_ref
    )
    id_diff_year <- product_id__future_epw(
        identity = utils::modifyList(
            base_identity,
            list(
                output_type = "annual_sequence",
                sequence_id = "seq1",
                weather_year = 2051L
            )
        ),
        transform = tr_a,
        reference = base_ref
    )
    id_diff_extract <- product_id__future_epw(
        identity = utils::modifyList(
            base_identity,
            list(extraction_method = "bilinear")
        ),
        transform = tr_a,
        reference = base_ref
    )
    id_diff_period_years <- product_id__future_epw(
        identity = utils::modifyList(
            base_identity,
            list(period_years = c(2050L, 2052L))
        ),
        transform = tr_a,
        reference = base_ref
    )
    id_diff_ref_years <- product_id__future_epw(
        identity = base_identity,
        transform = tr_a,
        reference = utils::modifyList(base_ref, list(years = c(1991L, 2020L)))
    )
    id_diff_ref_period <- product_id__future_epw(
        identity = base_identity,
        transform = tr_a,
        reference = utils::modifyList(base_ref, list(period = "hist_alt"))
    )
    # Query filter `match` is excluded from canonical reference identity so
    # ShiftRun (spec_json) and standalone ShiftOutputs (epw_climate_summary)
    # hash identically.
    id_same_ref_match <- product_id__future_epw(
        identity = base_identity,
        transform = tr_a,
        reference = utils::modifyList(base_ref, list(match = "source_id"))
    )
    expect_identical(id1, id_same_ref_match)
    id_no_ref <- product_id__future_epw(
        identity = base_identity,
        transform = tr_a,
        reference = NULL
    )
    cal_era5_a <- list(
        mode = "reanalysis",
        dataset = "era5",
        product = "single_levels",
        years = 1991:2010,
        access = "auto"
    )
    cal_era5_b <- utils::modifyList(cal_era5_a, list(years = 1995:2014))
    cal_era5_cds <- utils::modifyList(cal_era5_a, list(access = "cds"))
    cal_era5_land <- utils::modifyList(cal_era5_a, list(product = "land"))
    cal_era5_summary <- list(
        source = "ERA5",
        experiment = "observation",
        variant_label = "reanalysis",
        table_id = c(
            "reanalysis-era5-single-levels-timeseries",
            "reanalysis-era5-single-levels"
        ),
        period = "observed",
        years_json = as.character(jsonlite::toJSON(1991:2010)),
        variables = c("tas", "hurs")
    )
    cal_obs_a <- list(
        kind = "observed_summary",
        source = "station_obs",
        years = 1991:2010,
        variables = c("tas", "hurs")
    )
    cal_obs_b <- utils::modifyList(
        cal_obs_a,
        list(variables = c("tas", "rsds"))
    )

    id_cal_era5_a <- product_id__future_epw(
        identity = base_identity,
        transform = tr_a,
        reference = base_ref,
        calibration = cal_era5_a
    )
    id_cal_era5_a_spec <- product_id__future_epw(
        identity = base_identity,
        transform = tr_a,
        reference = base_ref,
        calibration = shift_era5(
            years = 2010:1991,
            product = "single_levels",
            access = "auto"
        )
    )
    id_cal_era5_cds <- product_id__future_epw(
        identity = base_identity,
        transform = tr_a,
        reference = base_ref,
        calibration = cal_era5_cds
    )
    id_cal_era5_summary <- product_id__future_epw(
        identity = base_identity,
        transform = tr_a,
        reference = base_ref,
        calibration = cal_era5_summary
    )
    expect_identical(id_cal_era5_a, id_cal_era5_a_spec)
    expect_identical(id_cal_era5_a, id_cal_era5_cds)
    expect_identical(id_cal_era5_a, id_cal_era5_summary)

    id_cal_era5_b <- product_id__future_epw(
        identity = base_identity,
        transform = tr_a,
        reference = base_ref,
        calibration = cal_era5_b
    )
    id_cal_era5_land <- product_id__future_epw(
        identity = base_identity,
        transform = tr_a,
        reference = base_ref,
        calibration = cal_era5_land
    )
    id_cal_obs_a <- product_id__future_epw(
        identity = base_identity,
        transform = tr_a,
        reference = base_ref,
        calibration = cal_obs_a
    )
    id_cal_obs_b <- product_id__future_epw(
        identity = base_identity,
        transform = tr_a,
        reference = base_ref,
        calibration = cal_obs_b
    )

    all_ids <- c(
        id1,
        id_diff_baseline,
        id_diff_opt,
        id_diff_seed,
        id_diff_year,
        id_diff_extract,
        id_diff_period_years,
        id_diff_ref_years,
        id_diff_ref_period,
        id_no_ref,
        id_cal_era5_a,
        id_cal_era5_b,
        id_cal_era5_land,
        id_cal_obs_a,
        id_cal_obs_b
    )
    expect_identical(length(unique(all_ids)), length(all_ids))
    expect_true(grepl("--seq1--2051--[0-9a-f]{12}$", id_diff_year))

    # Aggregated EPW product_id is order-independent on input years/hashes and
    # sensitive to aggregation parameters.
    agg_1 <- product_id__aggregated_epw(
        site_id = "beijing",
        agg_method = "tmy",
        weights = c(
            dry_bulb_temperature = 1 / 3,
            relative_humidity = 1 / 3,
            global_horizontal_radiation = 1 / 3
        ),
        boundary_smoothing_hours = 6L,
        input_years = c(2051L, 2050L),
        input_sha256s = c(strrep("2", 64L), strrep("1", 64L)),
        identity = list(
            source_id = "EC-Earth3",
            experiment_id = "ssp585",
            variant_label = "r1i1p1f1",
            grid_label = "gr",
            transform_method = "original_morphing"
        )
    )
    agg_2 <- product_id__aggregated_epw(
        site_id = "beijing",
        agg_method = "tmy",
        weights = c(
            global_horizontal_radiation = 1 / 3,
            dry_bulb_temperature = 1 / 3,
            relative_humidity = 1 / 3
        ),
        boundary_smoothing_hours = 6L,
        input_years = c(2050L, 2051L),
        input_sha256s = c(strrep("1", 64L), strrep("2", 64L)),
        identity = list(
            source_id = "EC-Earth3",
            experiment_id = "ssp585",
            variant_label = "r1i1p1f1",
            grid_label = "gr",
            transform_method = "original_morphing"
        )
    )
    agg_diff_smooth <- product_id__aggregated_epw(
        site_id = "beijing",
        agg_method = "tmy",
        weights = c(
            dry_bulb_temperature = 1 / 3,
            relative_humidity = 1 / 3,
            global_horizontal_radiation = 1 / 3
        ),
        boundary_smoothing_hours = 0L,
        input_years = c(2050L, 2051L),
        input_sha256s = c(strrep("1", 64L), strrep("2", 64L)),
        identity = list(
            source_id = "EC-Earth3",
            experiment_id = "ssp585",
            variant_label = "r1i1p1f1",
            grid_label = "gr",
            transform_method = "original_morphing"
        )
    )
    expect_identical(agg_1, agg_2)
    expect_false(identical(agg_1, agg_diff_smooth))
    expect_match(agg_1, "^aggregated_epw--beijing--.*--tmy--[0-9a-f]{12}$")

    # Empty 0-row (including 0-column) tables must stay 0 rows through both
    # QA normalization and output enrichment while exposing all standard
    # provenance and QA columns with stable types.
    empty_norm <- morph_store__normalize_output_qa(data.table::data.table())
    expect_identical(nrow(empty_norm), 0L)
    expect_true(all(
        c("qa_status", "readback_verified", "qa_json") %in% names(empty_norm)
    ))
    empty_typed <- morph_store__normalize_output_qa(data.table::data.table(
        output_id = character()
    ))
    expect_identical(nrow(empty_typed), 0L)

    expected_empty_cols <- c(
        "product_id",
        "site_id",
        "grid_label",
        "method",
        "scale",
        "reconstruction",
        "baseline_epw_sha256",
        "sha256",
        "file_size",
        "package_version",
        "config_hash",
        "qa_status",
        "readback_verified",
        "qa_warning_count",
        "qa_abnormal_replaced",
        "qa_physical_issues",
        "qa_json"
    )
    empty_enriched <- shift_outputs_enrich__epw_outputs(
        outputs = data.table::data.table()
    )
    expect_identical(nrow(empty_enriched), 0L)
    expect_true(all(expected_empty_cols %in% names(empty_enriched)))
    expect_type(empty_enriched$product_id, "character")
    expect_type(empty_enriched$file_size, "double")
    expect_type(empty_enriched$readback_verified, "logical")
    expect_type(empty_enriched$qa_warning_count, "integer")

    empty_enriched_typed <- shift_outputs_enrich__epw_outputs(
        outputs = data.table::data.table(
            output_id = character(),
            path = character()
        )
    )
    expect_identical(nrow(empty_enriched_typed), 0L)
    expect_true(all(
        c("output_id", "path", expected_empty_cols) %in%
            names(empty_enriched_typed)
    ))
    expect_identical(names(empty_enriched_typed)[[1L]], "product_id")
    expect_identical(names(empty_enriched_typed)[[2L]], "output_id")
})

test_that("shift_outputs() exposes full provenance and identical product_id across directories", {
    skip_on_cran()
    local_test_cache()

    tmp <- tempfile("pid-cross-dir-")
    dir.create(tmp, recursive = TRUE)
    on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

    # Create two copies of the exact same baseline EPW in separate directories.
    base_src <- get_cache_epw()
    epw_a <- file.path(tmp, "inputs-a", "baseline-a.epw")
    epw_b <- file.path(tmp, "inputs-b", "baseline-b.epw")
    epw_mod <- file.path(tmp, "inputs-mod", "baseline-mod.epw")
    for (p in c(epw_a, epw_b, epw_mod)) {
        dir.create(dirname(p), recursive = TRUE, showWarnings = FALSE)
        file.copy(base_src, p, overwrite = TRUE)
    }
    # Alter 1 byte in Comments 1 of epw_mod so baseline SHA-256 changes.
    mod_lines <- readLines(epw_mod, warn = FALSE)
    mod_lines[[6L]] <- paste0(mod_lines[[6L]], " modified")
    writeLines(mod_lines, epw_mod, useBytes = TRUE)

    nc <- file.path(tmp, "tas_2060.nc")
    cmip6_fixture__write(nc, 2060L, "tas")

    res_a <- pid_test__run_staged_pipeline(
        epw_path = epw_a,
        site_id = "sgp_city",
        nc_path = nc,
        store_path = file.path(tmp, "store-a"),
        export_dir = file.path(tmp, "export-a"),
        prefix = "cross-a"
    )
    res_b <- pid_test__run_staged_pipeline(
        epw_path = epw_b,
        site_id = "sgp_city",
        nc_path = nc,
        store_path = file.path(tmp, "store-b"),
        export_dir = file.path(tmp, "export-b"),
        prefix = "cross-b"
    )

    out_a <- shift_outputs(res_a$epws, refresh = FALSE)
    out_b <- shift_outputs(res_b$epws, refresh = FALSE)
    out_run_a <- shift_outputs(res_a$run, refresh = FALSE)

    expected_cols <- c(
        "product_id",
        "site_id",
        "grid_label",
        "method",
        "scale",
        "reconstruction",
        "baseline_epw_sha256",
        "sha256",
        "file_size",
        "package_version",
        "config_hash",
        "qa_status",
        "readback_verified",
        "qa_warning_count",
        "qa_abnormal_replaced",
        "qa_physical_issues",
        "qa_json"
    )
    expect_true(all(expected_cols %in% names(out_a)))
    expect_true(all(expected_cols %in% names(out_run_a)))
    expect_false(anyDuplicated(names(out_a)) > 0L)
    expect_false(anyDuplicated(names(out_run_a)) > 0L)
    tr_expected <- daily_transform("epwshiftr", variables = "temperature")
    expect_identical(out_a$method[[1L]], tr_expected@method)
    expect_identical(out_a$scale[[1L]], tr_expected@scale)
    expect_identical(out_a$reconstruction[[1L]], tr_expected@reconstruction)
    expect_identical(out_run_a$method[[1L]], tr_expected@method)
    expect_identical(out_run_a$scale[[1L]], tr_expected@scale)
    expect_identical(out_run_a$reconstruction[[1L]], tr_expected@reconstruction)

    # Identical scientific inputs in different stores/output dirs yield the
    # exact same product_id across both ShiftOutputs and ShiftRun views.
    expect_identical(out_a$product_id, out_b$product_id)
    expect_identical(out_a$product_id, out_run_a$product_id)
    expect_match(
        out_a$product_id[[1L]],
        "^future_epw--sgp_city--BCC-CSM2-MR--r1i1p1f1--gn--ssp585--2060s--epwshiftr--[0-9a-f]{12}$"
    )

    # Verify exact provenance values against ground truth on disk and DuckDB.
    expect_identical(out_a$site_id[[1L]], "sgp_city")
    expect_identical(out_a$grid_label[[1L]], "gn")
    expect_identical(
        out_a$baseline_epw_sha256[[1L]],
        state__checksum_file(epw_a, "sha256")
    )
    written_abs <- store_abs_path(out_a$path[[1L]], root = res_a$store_path)
    expect_identical(
        out_a$sha256[[1L]],
        state__checksum_file(written_abs, "sha256")
    )
    expect_equal(
        out_a$file_size[[1L]],
        as.numeric(file.info(written_abs, extra_cols = FALSE)$size)
    )
    expect_identical(
        out_a$package_version[[1L]],
        as.character(utils::packageVersion("epwshiftr"))
    )
    expect_identical(
        out_run_a$config_hash[[1L]],
        as.character(res_a$run@meta$run$spec_hash[[1L]])
    )
    expect_match(out_a$config_hash[[1L]], "^[0-9a-f]{64}$")

    # Verify clean write-time QA summary columns.
    expect_identical(out_a$qa_status[[1L]], "ok")
    expect_true(isTRUE(out_a$readback_verified[[1L]]))
    expect_identical(out_a$qa_warning_count[[1L]], 0L)
    expect_identical(out_a$qa_abnormal_replaced[[1L]], 0L)
    expect_identical(out_a$qa_physical_issues[[1L]], 0L)
    expect_true(nzchar(out_a$qa_json[[1L]]))

    # Store-backed and no-store fallback product_ids must match identically
    # (including canonical recipe backend/profile/methods/policy, period_years,
    # and reference identity).
    store_a <- EsgStore$new(res_a$store_path, create = FALSE)
    on.exit(try(store_a$close(), silent = TRUE), add = TRUE)
    raw_rows_a <- shift_inspect__epw_output_rows(
        store_a,
        res_a$epws@ids$morph_id
    )
    store_a$close()

    out_nostore_raw <- shift_outputs_enrich__epw_outputs(
        store = NULL,
        outputs = raw_rows_a,
        stage = res_a$epws
    )
    expect_identical(out_nostore_raw$product_id, out_a$product_id)

    detached_stage <- res_a$epws
    detached_stage@store_path <- file.path(tmp, "nonexistent-store")
    out_nostore_stage <- shift_outputs(detached_stage, refresh = FALSE)
    expect_identical(out_nostore_stage$product_id, out_a$product_id)

    # Same period label ("2060s") with a different target year span (2061L vs
    # 2060L) must produce a distinct product_id.
    nc_2061 <- file.path(tmp, "tas_2061.nc")
    cmip6_fixture__write(nc_2061, 2061L, "tas")
    res_2061 <- pid_test__run_staged_pipeline(
        epw_path = epw_a,
        site_id = "sgp_city",
        nc_path = nc_2061,
        store_path = file.path(tmp, "store-2061"),
        export_dir = file.path(tmp, "export-2061"),
        period_name = "2060s",
        year = 2061L,
        prefix = "cross-2061"
    )
    out_2061 <- shift_outputs(res_2061$epws, refresh = FALSE)
    expect_identical(out_2061$period[[1L]], out_a$period[[1L]])
    expect_false(identical(out_2061$product_id, out_a$product_id))

    # Standalone ShiftOutputs (no shift_run row) still populate persisted
    # package_version from epw_output.package_version; when shift_run exists,
    # shift_run.package_version takes precedence.
    store_standalone <- EsgStore$new(res_b$store_path, create = FALSE)
    on.exit(try(store_standalone$close(), silent = TRUE), add = TRUE)
    ddb_exec(store__conn(store_standalone), "DELETE FROM shift_run")
    store_standalone$close()
    standalone_stage <- shift_stage__new(
        ShiftOutputs,
        "outputs",
        store_path = res_b$store_path,
        ids = list(morph_id = res_b$epws@ids$morph_id),
        meta = list(format = "epw", outputs = data.table::data.table())
    )
    out_standalone <- shift_outputs(standalone_stage, refresh = FALSE)
    expect_identical(
        out_standalone$package_version[[1L]],
        as.character(utils::packageVersion("epwshiftr"))
    )
    expect_identical(out_standalone$product_id, out_a$product_id)

    store_prec <- EsgStore$new(res_a$store_path, create = FALSE)
    on.exit(try(store_prec$close(), silent = TRUE), add = TRUE)
    ddb_exec(
        store__conn(store_prec),
        "UPDATE shift_run SET package_version = '9.9.9'"
    )
    store_prec$close()
    out_prec <- shift_outputs(res_a$epws, refresh = FALSE)
    expect_identical(out_prec$package_version[[1L]], "9.9.9")

    # Changing baseline EPW bytes deterministically changes product_id.
    res_mod <- pid_test__run_staged_pipeline(
        epw_path = epw_mod,
        site_id = "sgp_city",
        nc_path = nc,
        store_path = file.path(tmp, "store-mod"),
        export_dir = file.path(tmp, "export-mod"),
        prefix = "cross-mod"
    )
    out_mod <- shift_outputs(res_mod$epws, refresh = FALSE)
    expect_false(identical(
        out_mod$baseline_epw_sha256,
        out_a$baseline_epw_sha256
    ))
    expect_false(identical(out_mod$product_id, out_a$product_id))

    # Changing transform options deterministically changes product_id.
    res_opt <- pid_test__run_staged_pipeline(
        epw_path = epw_a,
        site_id = "sgp_city",
        nc_path = nc,
        store_path = file.path(tmp, "store-opt"),
        export_dir = file.path(tmp, "export-opt"),
        transform = daily_transform(
            "epwshiftr",
            variables = "temperature",
            ground_temperatures = "preserve"
        ),
        prefix = "cross-opt"
    )
    out_opt <- shift_outputs(res_opt$epws, refresh = FALSE)
    expect_false(identical(out_opt$product_id, out_a$product_id))
})

test_that("shift_check() accurately distinguishes clean, warning, failed-readback, legacy, and missing outputs", {
    skip_on_cran()
    local_test_cache()

    tmp <- tempfile("pid-check-")
    dir.create(tmp, recursive = TRUE)
    on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

    epw_src <- get_cache_epw()
    nc <- file.path(tmp, "tas_2060.nc")
    cmip6_fixture__write(nc, 2060L, "tas")

    res <- pid_test__run_staged_pipeline(
        epw_path = epw_src,
        site_id = "check_city",
        nc_path = nc,
        store_path = file.path(tmp, "store"),
        export_dir = file.path(tmp, "export"),
        prefix = "check-case"
    )

    # 1. Healthy output: 0 output-stage QA diagnostics; strict = TRUE succeeds.
    # Persisted morphing diagnostics from the tas-only fixture (inherited DTR)
    # remain visible on the re-opened ShiftRun.
    diag_ok_stage <- shift_check(res$epws, strict = TRUE)
    diag_ok_run <- shift_check(res$run, strict = TRUE)
    expect_identical(nrow(diag_ok_stage), 0L)
    expect_identical(nrow(diag_ok_run[diag_ok_run$stage == "outputs"]), 0L)
    expect_true(all(diag_ok_run$code == "daily_temperature_dtr_inherited"))

    # 2. Inject an abnormal value into morphed Parquet and rewrite EPW so
    # write-time QA records qa_status = "warning" with abnormal replacement count.
    store <- EsgStore$new(res$store_path, create = FALSE)
    on.exit(try(store$close(), silent = TRUE), add = TRUE)
    res_rows <- morph_store__read_morph_rows(
        store,
        "epw_morph_result",
        res$epws@ids$morph_id
    )
    parquet_abs <- store_abs_path(
        res_rows$output_path[[1L]],
        root = res$store_path
    )
    morphed_dt <- morph_store__parquet_read(store, parquet_abs)
    data.table::set(
        morphed_dt,
        i = 10L,
        j = "dry_bulb_temperature",
        value = 999
    )
    morpher__parquet_write(store, morphed_dt, parquet_abs)
    store$close()

    epws_warn <- shift_write(
        res$morphed,
        dir = "outputs/future-epw",
        export_dir = file.path(tmp, "export-warn"),
        overwrite = TRUE,
        ui = shift_ui("none")
    )
    run_warn <- shift_get(epws_warn@ids$run_id, store = res$store_path)

    out_warn <- shift_outputs(epws_warn, refresh = FALSE)
    expect_identical(out_warn$qa_status[[1L]], "warning")
    expect_true(isTRUE(out_warn$readback_verified[[1L]]))
    expect_gte(out_warn$qa_abnormal_replaced[[1L]], 1L)
    expect_gte(out_warn$qa_warning_count[[1L]], 1L)

    # Loose-audit policy: QA warnings emit severity = "warning" and do NOT
    # abort shift_check(..., strict = TRUE).
    diag_warn <- shift_check(epws_warn, strict = TRUE)
    expect_true("epw_qa_warning" %in% diag_warn$code)
    expect_true(all(diag_warn$severity == "warning"))
    expect_true(grepl(
        out_warn$product_id[[1L]],
        diag_warn$message[[1L]],
        fixed = TRUE
    ))

    diag_warn_run <- shift_check(run_warn, strict = TRUE)
    expect_true("epw_qa_warning" %in% diag_warn_run$code)

    # Refreshing ShiftOutputs and re-checking must not duplicate diagnostics.
    refreshed_warn <- shift_inspect__refresh(epws_warn)
    expect_identical(
        nrow(shift_check(refreshed_warn, strict = FALSE)),
        nrow(diag_warn)
    )

    # 3. Missing exported EPW file triggers error & strict abort.
    unlink(out_warn$export_path[[1L]])
    diag_missing_exp <- shift_check(epws_warn, strict = FALSE)
    expect_true("missing_exported_epw_output" %in% diag_missing_exp$code)
    expect_true(any(
        diag_missing_exp$code == "missing_exported_epw_output" &
            diag_missing_exp$severity == "error"
    ))
    expect_error(shift_check(epws_warn, strict = TRUE))

    # 4. Simulate failed readback_verified = FALSE in DuckDB -> error & abort.
    store2 <- EsgStore$new(res$store_path, create = FALSE)
    on.exit(try(store2$close(), silent = TRUE), add = TRUE)
    ddb_exec(
        store__conn(store2),
        sprintf(
            "UPDATE epw_output SET readback_verified = FALSE WHERE morph_id = %s",
            ddb_literal(store__conn(store2), epws_warn@ids$morph_id)
        )
    )
    store2$close()
    diag_rb <- shift_check(epws_warn, strict = FALSE)
    expect_true(any(
        diag_rb$code == "epw_readback_failed" & diag_rb$severity == "error"
    ))
    expect_error(shift_check(epws_warn, strict = TRUE))

    # 5. Simulate legacy pre-QA row (NULL readback_verified / qa_status / qa_json)
    # with valid file -> info diagnostic only, does not abort strict = TRUE.
    # Restore exported file first so missing_exported_epw_output clears.
    file.copy(
        store_abs_path(out_warn$path[[1L]], root = res$store_path),
        out_warn$export_path[[1L]],
        overwrite = TRUE
    )
    store3 <- EsgStore$new(res$store_path, create = FALSE)
    on.exit(try(store3$close(), silent = TRUE), add = TRUE)
    ddb_exec(
        store__conn(store3),
        sprintf(
            "UPDATE epw_output SET readback_verified = NULL, qa_status = NULL, qa_json = NULL WHERE morph_id = %s",
            ddb_literal(store__conn(store3), epws_warn@ids$morph_id)
        )
    )
    store3$close()
    diag_legacy <- shift_check(epws_warn, strict = TRUE)
    expect_true(any(
        diag_legacy$code == "epw_qa_unrecorded" & diag_legacy$severity == "info"
    ))

    # 6. Delete store-backed EPW file -> missing_epw_output error & strict abort.
    unlink(store_abs_path(out_warn$path[[1L]], root = res$store_path))
    diag_missing <- shift_check(epws_warn, strict = FALSE)
    expect_true(any(
        diag_missing$code == "missing_epw_output" &
            diag_missing$severity == "error"
    ))
    expect_error(shift_check(epws_warn, strict = TRUE))
})

test_that("ShiftBatch shift_outputs(), shift_check(), and aggregated outputs expose product_id without duplicate columns", {
    skip_on_cran()
    local_test_cache()

    tmp <- tempfile("pid-batch-")
    dir.create(tmp, recursive = TRUE)
    on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

    epw_src <- get_cache_epw()
    nc <- file.path(tmp, "tas_2060.nc")
    cmip6_fixture__write(nc, 2060L, "tas")

    child_1 <- pid_test__run_staged_pipeline(
        epw_path = epw_src,
        site_id = "city_one",
        nc_path = nc,
        store_path = file.path(tmp, "store-c1"),
        export_dir = file.path(tmp, "export-c1"),
        prefix = "batch-c1"
    )
    child_2 <- pid_test__run_staged_pipeline(
        epw_path = epw_src,
        site_id = "city_two",
        nc_path = nc,
        store_path = file.path(tmp, "store-c2"),
        export_dir = file.path(tmp, "export-c2"),
        prefix = "batch-c2"
    )

    tr_batch <- daily_transform("epwshiftr", variables = "temperature")
    manifest <- data.table::data.table(
        site_id = c("city_one", "city_two"),
        child_key = c(
            "city_one--daily-epwshiftr--BCC-CSM2-MR",
            "city_two--daily-epwshiftr--BCC-CSM2-MR"
        ),
        method = c(tr_batch@method, tr_batch@method),
        scale = c(tr_batch@scale, tr_batch@scale),
        reconstruction = c(tr_batch@reconstruction, tr_batch@reconstruction),
        model = c("BCC-CSM2-MR", "BCC-CSM2-MR"),
        member = c("r1i1p1f1", "r1i1p1f1"),
        grid = c("gn", "gn"),
        calibration_used = c(FALSE, FALSE),
        store = c(child_1$store_path, child_2$store_path),
        output_dir = c(child_1$export_dir, child_2$export_dir)
    )
    batch <- shift_batch__new(
        batch_id = "batch_test_pid",
        batch_root = file.path(tmp, "batch-root"),
        children = stats::setNames(
            list(child_1$run, child_2$run),
            manifest$child_key
        ),
        manifest = manifest,
        periods = epw_morph_periods(`2060s` = 2060L),
        climate = shift_cmip6(
            model = "BCC-CSM2-MR",
            scenarios = "ssp585",
            member = "r1i1p1f1",
            grid = "gn",
            frequency = "day"
        ),
        discovery = list(
            identities = data.table::data.table(),
            candidates = list(),
            selection = data.table::data.table()
        ),
        shared_plan = list(),
        output_dir = file.path(tmp, "batch-out"),
        dry_run = FALSE
    )

    batch_out <- shift_outputs(batch, refresh = FALSE)
    expect_identical(nrow(batch_out), 2L)
    expect_false(anyDuplicated(names(batch_out)) > 0L)
    expect_true(all(
        c(
            SHIFT_BATCH_IDENTITY_COLS,
            "product_id",
            "grid_label",
            "baseline_epw_sha256",
            "sha256",
            "file_size",
            "package_version",
            "config_hash",
            "qa_status",
            "readback_verified",
            "qa_warning_count",
            "qa_abnormal_replaced",
            "qa_physical_issues",
            "qa_json"
        ) %in%
            names(batch_out)
    ))
    expect_identical(
        batch_out$product_id[[1L]],
        shift_outputs(child_1$run, refresh = FALSE)$product_id[[1L]]
    )
    expect_identical(
        batch_out$product_id[[2L]],
        shift_outputs(child_2$run, refresh = FALSE)$product_id[[1L]]
    )
    expect_false(identical(
        batch_out$product_id[[1L]],
        batch_out$product_id[[2L]]
    ))

    # Clean batch check passes with 0 output-stage QA diagnostics (only the
    # persisted tas-only DTR inheritance warnings from the two child runs).
    diag_batch_clean <- shift_check(batch, strict = TRUE)
    expect_identical(
        nrow(diag_batch_clean[diag_batch_clean$stage == "outputs"]),
        0L
    )
    expect_true(all(
        diag_batch_clean$code == "daily_temperature_dtr_inherited"
    ))

    # Aggregated EPW outputs also carry deterministic path-independent product_id
    # across separate output directories and reuse calls.
    epw_2050 <- file.path(tmp, "ann-2050.epw")
    epw_2051 <- file.path(tmp, "ann-2051.epw")
    base_epw <- epw_file_read(epw_src)
    dt_50 <- data.table::copy(base_epw$data())
    data.table::set(dt_50, j = "year", value = rep.int(2050L, nrow(dt_50)))
    epw_obj_50 <- base_epw$clone()
    suppressMessages(epw_obj_50$set(dt_50))
    epw_obj_50$save(epw_2050, overwrite = TRUE)

    dt_51 <- data.table::copy(base_epw$data())
    data.table::set(dt_51, j = "year", value = rep.int(2051L, nrow(dt_51)))
    data.table::set(
        dt_51,
        j = "dry_bulb_temperature",
        value = pmin(65, dt_51$dry_bulb_temperature + 1.5)
    )
    epw_obj_51 <- base_epw$clone()
    suppressMessages(epw_obj_51$set(dt_51))
    epw_obj_51$save(epw_2051, overwrite = TRUE)

    agg_spec <- epw_aggregate(
        "select_year",
        metric = "mean_dry_bulb",
        quantile = 1
    )
    agg_a <- shift_epw_aggregate(
        c(epw_2050, epw_2051),
        method = agg_spec,
        dir = file.path(tmp, "agg-dir-a"),
        sites = "city_one",
        ui = shift_ui("none")
    )
    agg_b <- shift_epw_aggregate(
        c(epw_2050, epw_2051),
        method = agg_spec,
        dir = file.path(tmp, "agg-dir-b"),
        sites = "city_one",
        ui = shift_ui("none")
    )
    agg_reused <- shift_epw_aggregate(
        c(epw_2050, epw_2051),
        method = agg_spec,
        dir = file.path(tmp, "agg-dir-a"),
        sites = "city_one",
        ui = shift_ui("none")
    )
    agg_diff <- shift_epw_aggregate(
        c(epw_2050, epw_2051),
        method = epw_aggregate(
            "select_year",
            metric = "mean_dry_bulb",
            quantile = 0
        ),
        dir = file.path(tmp, "agg-dir-diff"),
        sites = "city_one",
        ui = shift_ui("none")
    )

    expect_identical(agg_a$product_id, agg_b$product_id)
    expect_identical(agg_a$product_id, agg_reused$product_id)
    expect_true(isTRUE(agg_reused$reused[[1L]]))
    expect_false(identical(agg_a$product_id, agg_diff$product_id))
    expect_identical(
        agg_a$sha256[[1L]],
        state__checksum_file(agg_a$epw[[1L]], "sha256")
    )
    expect_equal(
        agg_a$file_size[[1L]],
        as.numeric(file.info(agg_a$epw[[1L]], extra_cols = FALSE)$size)
    )
    expect_identical(
        agg_a$package_version[[1L]],
        as.character(utils::packageVersion("epwshiftr"))
    )
    # Aggregated EPWs expose write-time QA columns on both fresh and reused runs.
    agg_qa_cols <- c(
        "qa_status",
        "readback_verified",
        "qa_warning_count",
        "qa_abnormal_replaced",
        "qa_physical_issues",
        "qa_json"
    )
    expect_true(all(agg_qa_cols %in% names(agg_a)))
    expect_true(all(agg_qa_cols %in% names(agg_reused)))
    expect_identical(agg_a$qa_status[[1L]], "ok")
    expect_true(isTRUE(agg_a$readback_verified[[1L]]))
    expect_identical(agg_a$qa_warning_count[[1L]], 0L)
    expect_identical(agg_a$qa_abnormal_replaced[[1L]], 0L)
    expect_identical(agg_a$qa_physical_issues[[1L]], 0L)
    expect_true(nzchar(agg_a$qa_json[[1L]]))
    expect_identical(agg_reused$qa_status[[1L]], "ok")
    expect_true(isTRUE(agg_reused$readback_verified[[1L]]))
    expect_identical(agg_reused$qa_warning_count[[1L]], 0L)
    expect_identical(agg_reused$qa_json[[1L]], agg_a$qa_json[[1L]])

    # Legacy receipt without QA metadata reuses cleanly with NA QA columns.
    legacy_dir <- file.path(tmp, "agg-dir-legacy")
    agg_legacy_seed <- shift_epw_aggregate(
        c(epw_2050, epw_2051),
        method = agg_spec,
        dir = legacy_dir,
        sites = "city_one",
        ui = shift_ui("none")
    )
    legacy_receipt <- jsonlite::read_json(
        agg_legacy_seed$receipt[[1L]],
        simplifyVector = FALSE
    )
    legacy_receipt$qa_status <- NULL
    legacy_receipt$readback_verified <- NULL
    legacy_receipt$qa_json <- NULL
    jsonlite::write_json(
        legacy_receipt,
        agg_legacy_seed$receipt[[1L]],
        auto_unbox = TRUE,
        pretty = TRUE,
        null = "null"
    )
    agg_legacy_reused <- shift_epw_aggregate(
        c(epw_2050, epw_2051),
        method = agg_spec,
        dir = legacy_dir,
        sites = "city_one",
        ui = shift_ui("none")
    )
    expect_true(isTRUE(agg_legacy_reused$reused[[1L]]))
    expect_true(is.na(agg_legacy_reused$qa_status[[1L]]))
    expect_true(is.na(agg_legacy_reused$readback_verified[[1L]]))
    expect_true(is.na(agg_legacy_reused$qa_warning_count[[1L]]))
    expect_true(is.na(agg_legacy_reused$qa_abnormal_replaced[[1L]]))
    expect_true(is.na(agg_legacy_reused$qa_physical_issues[[1L]]))
    expect_true(is.na(agg_legacy_reused$qa_json[[1L]]))

    # Attach aggregated outputs to ShiftBatch and verify shift_outputs(batch,
    # aggregated = TRUE) exposes QA columns and shift_check(batch) validates
    # clean, warning, failed-readback, legacy, and missing aggregated EPWs.
    batch@meta$aggregated <- agg_a
    batch_agg_out <- shift_outputs(batch, aggregated = TRUE)
    expect_identical(batch_agg_out$product_id, agg_a$product_id)
    expect_true(all(agg_qa_cols %in% names(batch_agg_out)))
    expect_identical(batch_agg_out$qa_status[[1L]], "ok")
    expect_true(isTRUE(batch_agg_out$readback_verified[[1L]]))
    diag_batch_agg_clean <- shift_check(batch, strict = TRUE)
    expect_identical(
        nrow(diag_batch_agg_clean[diag_batch_agg_clean$stage == "outputs"]),
        0L
    )
    expect_true(all(
        diag_batch_agg_clean$code == "daily_temperature_dtr_inherited"
    ))

    # Custom aggregation introducing a non-finite hour triggers write-time QA
    # warning on shift_epw_aggregate() and epw_qa_warning on shift_check(batch).
    agg_warn <- shift_epw_aggregate(
        c(epw_2050, epw_2051),
        method = epw_aggregate(
            "custom",
            id = "inject_na_hour",
            fn = function(years_dt, meta) {
                yr_dt <- data.table::copy(years_dt[source_year == 2050L])
                data.table::set(
                    yr_dt,
                    i = 10L,
                    j = "dry_bulb_temperature",
                    value = NA_real_
                )
                yr_dt
            }
        ),
        dir = file.path(tmp, "agg-dir-warn"),
        sites = "city_one",
        ui = shift_ui("none")
    )
    expect_identical(agg_warn$qa_status[[1L]], "warning")
    expect_true(isTRUE(agg_warn$readback_verified[[1L]]))
    expect_gte(agg_warn$qa_abnormal_replaced[[1L]], 1L)
    expect_gte(agg_warn$qa_warning_count[[1L]], 1L)
    batch@meta$aggregated <- agg_warn
    diag_agg_warn <- shift_check(batch, strict = TRUE)
    expect_true(any(
        diag_agg_warn$code == "epw_qa_warning" &
            diag_agg_warn$severity == "warning"
    ))

    # Legacy aggregated output with NA QA -> epw_qa_unrecorded info only.
    batch@meta$aggregated <- agg_legacy_reused
    diag_agg_legacy <- shift_check(batch, strict = TRUE)
    expect_true(any(
        diag_agg_legacy$code == "epw_qa_unrecorded" &
            diag_agg_legacy$severity == "info"
    ))

    # Failed readback on aggregated output -> epw_readback_failed error & abort.
    agg_rb_fail <- data.table::copy(agg_a)
    data.table::set(agg_rb_fail, j = "readback_verified", value = FALSE)
    batch@meta$aggregated <- agg_rb_fail
    diag_agg_rb <- shift_check(batch, strict = FALSE)
    expect_true(any(
        diag_agg_rb$code == "epw_readback_failed" &
            diag_agg_rb$severity == "error"
    ))
    expect_error(shift_check(batch, strict = TRUE))

    # Missing aggregated EPW file -> missing_aggregated_epw_output error & abort.
    batch@meta$aggregated <- agg_a
    unlink(agg_a$epw[[1L]])
    diag_batch_agg <- shift_check(batch, strict = FALSE)
    expect_true(any(
        diag_batch_agg$code == "missing_aggregated_epw_output" &
            diag_batch_agg$severity == "error"
    ))
    expect_error(shift_check(batch, strict = TRUE))

    # Delete one child store EPW -> ShiftBatch shift_check catches it with child identity.
    unlink(store_abs_path(batch_out$path[[1L]], root = child_1$store_path))
    diag_batch_child <- shift_check(batch, strict = FALSE)
    expect_true(any(
        diag_batch_child$code == "missing_epw_output" &
            diag_batch_child$severity == "error" &
            diag_batch_child$site_id == "city_one"
    ))
})

test_that("ShiftRun and standalone ShiftOutputs have identical product_id with reference match and ERA5/observed calibration", {
    skip_on_cran()
    local_test_cache()

    tmp <- tempfile("pid-ref-cal-parity-")
    dir.create(tmp, recursive = TRUE)
    on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

    epw_src <- get_cache_epw()
    nc <- file.path(tmp, "tas_2060.nc")
    cmip6_fixture__write(nc, 2060L, "tas")

    res <- pid_test__run_staged_pipeline(
        epw_path = epw_src,
        site_id = "parity_city",
        nc_path = nc,
        store_path = file.path(tmp, "store-parity"),
        export_dir = file.path(tmp, "export-parity"),
        prefix = "parity-case"
    )
    morph_id <- res$epws@ids$morph_id
    run_id <- res$run_id

    # Seed realistic persisted reference (`epw_climate_summary` with historical
    # baseline) + ERA5 observed calibration (`epw_climate_summary` linked via
    # `epw_morph_observed_reference`), while the ShiftRun carries a full
    # ShiftReferenceSpec (`match = c("source_id", "variant_label", "grid_label")`)
    # and ShiftReanalysisSpec (`shift_era5(1995:2004, product = "single_levels",
    # access = "auto")`) in `shift_run.spec_json`.
    st <- EsgStore$new(res$store_path, create = FALSE)
    on.exit(try(st$close(), silent = TRUE), add = TRUE)
    conn <- store__conn(st)

    plan_row <- store_catalog__read_in(
        conn,
        "epw_morph_plan",
        "morph_id",
        morph_id
    )
    orig_ref_id <- plan_row[["reference_summary_id"]][[1L]]
    ref_rows <- store_catalog__read_in(
        conn,
        "epw_climate_summary",
        "summary_id",
        orig_ref_id
    )

    hist_ref_id <- "sum_hist_ref_parity"
    hist_rows <- data.table::copy(ref_rows[1L])
    data.table::set(hist_rows, j = "summary_row_id", value = "row_hist_ref_1")
    data.table::set(hist_rows, j = "summary_id", value = hist_ref_id)
    data.table::set(hist_rows, j = "experiment_id", value = "historical")
    data.table::set(hist_rows, j = "period", value = "baseline")
    data.table::set(hist_rows, j = "years_json", value = "[1995,1996,1997]")
    store__replace_rows(st, "epw_climate_summary", hist_rows, "summary_row_id")

    era5_obs_id <- "sum_era5_obs_parity"
    era5_rows <- data.table::copy(ref_rows[1L])
    data.table::set(era5_rows, j = "summary_row_id", value = "row_era5_obs_1")
    data.table::set(era5_rows, j = "summary_id", value = era5_obs_id)
    data.table::set(era5_rows, j = "source_id", value = "ERA5")
    data.table::set(era5_rows, j = "experiment_id", value = "observation")
    data.table::set(era5_rows, j = "variant_label", value = "reanalysis")
    data.table::set(
        era5_rows,
        j = "table_id",
        value = "reanalysis-era5-single-levels-timeseries"
    )
    data.table::set(era5_rows, j = "variable_id", value = "tas")
    data.table::set(era5_rows, j = "period", value = "observed")
    data.table::set(
        era5_rows,
        j = "years_json",
        value = as.character(jsonlite::toJSON(1995:2004))
    )
    store__replace_rows(st, "epw_climate_summary", era5_rows, "summary_row_id")

    ddb_exec(
        conn,
        sprintf(
            "UPDATE epw_morph_plan SET reference_summary_id = %s WHERE morph_id = %s",
            ddb_literal(conn, hist_ref_id),
            ddb_literal(conn, morph_id)
        )
    )
    store__replace_rows(
        st,
        "epw_morph_observed_reference",
        data.table::data.table(
            morph_id = morph_id,
            observed_summary_id = era5_obs_id,
            created_at = state__now_utc()
        ),
        "morph_id"
    )

    ref_spec <- shift_reference(
        years = 1995:1997,
        period = "baseline",
        match = c("source_id", "variant_label", "grid_label")
    )
    era5_spec <- shift_era5(
        years = 1995:2004,
        product = "single_levels",
        access = "auto"
    )
    sr_row <- store_catalog__read_in(conn, "shift_run", "run_id", run_id)
    spec_obj <- shift_run_store__decode_json(
        sr_row[["spec_json"]][[1L]],
        default = list()
    )
    spec_obj$reference <- shift_persist__reference_spec_value(
        ref_spec,
        role = "model_historical"
    )
    spec_obj$observed_reference <- shift_persist__reference_spec_value(
        era5_spec,
        role = "observed_reference"
    )
    ddb_exec(
        conn,
        sprintf(
            "UPDATE shift_run SET task = 'future_epw', morph_id = %s, spec_json = %s WHERE run_id = %s",
            ddb_literal(conn, morph_id),
            ddb_literal(
                conn,
                as.character(jsonlite::toJSON(
                    spec_obj,
                    auto_unbox = TRUE,
                    null = "null"
                ))
            ),
            ddb_literal(conn, run_id)
        )
    )
    st$close()

    run_reopened <- shift_get(run_id, store = res$store_path)
    out_from_run <- shift_outputs(run_reopened, refresh = FALSE)

    # No-store fallback with in-memory ShiftOutputs -> ShiftMorphed carrying
    # ShiftReferenceSpec + ShiftReanalysisSpec.
    morphed_mem <- res$morphed
    morphed_mem@meta$reference <- ref_spec
    morphed_mem@meta$reference_spec <- ref_spec
    morphed_mem@meta$reference_periods <- NULL
    morphed_mem@meta$observed_reference <- era5_spec
    morphed_mem@meta$observed_reference_spec <- era5_spec
    detached_epws <- res$epws
    detached_epws@meta$morphed <- morphed_mem
    detached_epws@store_path <- file.path(tmp, "nonexistent-parity-store")
    out_from_nostore <- shift_outputs(detached_epws, refresh = FALSE)

    # Standalone ShiftOutputs: delete shift_run row and pass no in-memory morphed.
    st2 <- EsgStore$new(res$store_path, create = FALSE)
    on.exit(try(st2$close(), silent = TRUE), add = TRUE)
    ddb_exec(store__conn(st2), "DELETE FROM shift_run")
    st2$close()

    standalone_stage <- shift_stage__new(
        ShiftOutputs,
        "outputs",
        store_path = res$store_path,
        ids = list(morph_id = morph_id),
        meta = list(format = "epw", outputs = data.table::data.table())
    )
    out_from_standalone <- shift_outputs(standalone_stage, refresh = FALSE)

    expect_identical(out_from_run$product_id, out_from_standalone$product_id)
    expect_identical(out_from_run$product_id, out_from_nostore$product_id)

    # Changing ERA5 product to "land" changes product_id while preserving
    # parity between ShiftRun and standalone ShiftOutputs.
    st3 <- EsgStore$new(res$store_path, create = FALSE)
    on.exit(try(st3$close(), silent = TRUE), add = TRUE)
    conn3 <- store__conn(st3)
    ddb_exec(
        conn3,
        sprintf(
            "UPDATE epw_climate_summary SET table_id = 'reanalysis-era5-land-timeseries' WHERE summary_id = %s",
            ddb_literal(conn3, era5_obs_id)
        )
    )
    st3$close()

    out_land_standalone <- shift_outputs(standalone_stage, refresh = FALSE)
    expect_false(identical(
        out_land_standalone$product_id,
        out_from_standalone$product_id
    ))

    # Non-reanalysis observed summary calibration also preserves parity.
    st4 <- EsgStore$new(res$store_path, create = FALSE)
    on.exit(try(st4$close(), silent = TRUE), add = TRUE)
    conn4 <- store__conn(st4)
    ddb_exec(
        conn4,
        sprintf(
            "UPDATE epw_climate_summary SET source_id = 'station_obs', variant_label = 'station', table_id = 'day' WHERE summary_id = %s",
            ddb_literal(conn4, era5_obs_id)
        )
    )
    obs_spec_obj <- spec_obj
    obs_spec_obj$observed_reference <- list(
        mode = "plan",
        role = "observed_reference",
        plan_id = "obs_plan_1",
        periods = list(observed = 1995:2004)
    )
    sr_restore <- data.table::copy(sr_row)
    data.table::set(sr_restore, j = "task", value = "future_epw")
    data.table::set(sr_restore, j = "morph_id", value = morph_id)
    data.table::set(
        sr_restore,
        j = "spec_json",
        value = as.character(jsonlite::toJSON(
            obs_spec_obj,
            auto_unbox = TRUE,
            null = "null"
        ))
    )
    store__replace_rows(st4, "shift_run", sr_restore, "run_id")
    st4$close()

    out_obs_run <- shift_outputs(
        shift_get(run_id, store = res$store_path),
        refresh = FALSE
    )
    st5 <- EsgStore$new(res$store_path, create = FALSE)
    on.exit(try(st5$close(), silent = TRUE), add = TRUE)
    ddb_exec(store__conn(st5), "DELETE FROM shift_run")
    st5$close()
    out_obs_standalone <- shift_outputs(standalone_stage, refresh = FALSE)

    expect_identical(out_obs_run$product_id, out_obs_standalone$product_id)
    expect_false(identical(
        out_obs_standalone$product_id,
        out_from_standalone$product_id
    ))
})

test_that("shift_epw_aggregate(batch) and shift_epw_aggregate(child_run) produce identical product_id", {
    skip_on_cran()
    local_test_cache()

    tmp <- tempfile("pid-agg-batch-child-")
    dir.create(tmp, recursive = TRUE)
    on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

    epw_src <- get_cache_epw()
    nc_50 <- file.path(tmp, "tas_2050.nc")
    nc_51 <- file.path(tmp, "tas_2051.nc")
    cmip6_fixture__write(nc_50, 2050L, "tas")
    cmip6_fixture__write(nc_51, 2051L, "tas")

    docs_50 <- esgf_test__file_docs(
        nc_50,
        variable_id = "tas",
        datetime_start = "2050-01-01T00:00:00Z",
        datetime_end = "2050-12-31T23:59:59Z",
        frequency = "day",
        table_id = "day"
    )
    docs_51 <- esgf_test__file_docs(
        nc_51,
        variable_id = "tas",
        datetime_start = "2051-01-01T00:00:00Z",
        datetime_end = "2051-12-31T23:59:59Z",
        frequency = "day",
        table_id = "day"
    )
    docs <- data.table::rbindlist(list(docs_50, docs_51), use.names = TRUE)
    data.table::set(
        docs,
        j = "id",
        value = c("agg-par-tas-2050|ds1", "agg-par-tas-2051|ds1")
    )
    data.table::set(docs, j = "source_id", value = "BCC-CSM2-MR")
    data.table::set(docs, j = "experiment_id", value = "ssp585")
    data.table::set(docs, j = "variant_label", value = "r1i1p1f1")
    data.table::set(docs, j = "grid_label", value = "gn")
    calls <- new.env(parent = emptyenv())
    shift_test__mock_collect(docs, calls)

    tr <- daily_transform("epwshiftr", variables = "temperature")
    store_child <- file.path(tmp, "store-child")
    export_child <- file.path(tmp, "export-child")
    site <- shift_site(
        id = "agg_city",
        lon = 103.98,
        lat = 1.37,
        label = "agg_city",
        epw = epw_src
    )
    files <- shift_collect(
        shift_request(
            project = "CMIP6",
            scenarios = "ssp585",
            variables = "tas",
            frequency = "day"
        ),
        store = store_child,
        ui = shift_ui("none")
    )
    climate <- shift_extract(
        files,
        sites = site,
        periods = epw_morph_periods(`2050` = 2050L, `2051` = 2051L),
        time = c("2050-01-01T00:00:00Z", "2051-12-31T23:59:59Z"),
        extraction_method = "nearest",
        ui = shift_ui("none")
    )
    morphed <- suppressWarnings(shift_morph(
        climate,
        transform = tr,
        reference = climate,
        strict = FALSE,
        ui = shift_ui("none")
    ))
    epws <- shift_write(
        morphed,
        dir = "outputs/future-epw",
        export_dir = export_child,
        ui = shift_ui("none")
    )
    child_run <- shift_get(epws@ids$run_id, store = store_child)

    manifest <- data.table::data.table(
        site_id = "agg_city",
        child_key = "agg_city--daily-epwshiftr--BCC-CSM2-MR",
        method = tr@method,
        scale = tr@scale,
        reconstruction = tr@reconstruction,
        model = "BCC-CSM2-MR",
        member = "r1i1p1f1",
        grid = "gn",
        calibration_used = FALSE,
        store = store_child,
        output_dir = export_child
    )
    batch <- shift_batch__new(
        batch_id = "batch_agg_parity",
        batch_root = file.path(tmp, "batch-root"),
        children = stats::setNames(list(child_run), manifest$child_key),
        manifest = manifest,
        periods = epw_morph_periods(`2050` = 2050L, `2051` = 2051L),
        climate = shift_cmip6(
            model = "BCC-CSM2-MR",
            scenarios = "ssp585",
            member = "r1i1p1f1",
            grid = "gn",
            frequency = "day"
        ),
        discovery = list(
            identities = data.table::data.table(),
            candidates = list(),
            selection = data.table::data.table()
        ),
        shared_plan = list(),
        output_dir = file.path(tmp, "batch-out"),
        dry_run = FALSE
    )

    out_batch <- shift_outputs(batch, refresh = FALSE)
    out_child <- shift_outputs(child_run, refresh = FALSE)
    expect_false(anyDuplicated(names(out_batch)) > 0L)
    expect_false(anyDuplicated(names(out_child)) > 0L)
    expect_identical(out_batch$method, out_child$method)
    expect_identical(out_batch$scale, out_child$scale)
    expect_identical(out_batch$reconstruction, out_child$reconstruction)

    agg_spec <- epw_aggregate(
        "select_year",
        metric = "mean_dry_bulb",
        quantile = 0.5
    )
    agg_batch <- shift_epw_aggregate(
        batch,
        method = agg_spec,
        dir = file.path(tmp, "agg-from-batch"),
        ui = shift_ui("none")
    )
    agg_child <- shift_epw_aggregate(
        child_run,
        method = agg_spec,
        dir = file.path(tmp, "agg-from-child"),
        ui = shift_ui("none")
    )
    expect_identical(agg_batch$product_id, agg_child$product_id)
})

test_that("epw_aggregate('custom') audits baseline sentinels accurately for both 12-row and 8760-row outputs", {
    skip_on_cran()
    local_test_cache()

    tmp <- tempfile("pid-custom-qa-")
    dir.create(tmp, recursive = TRUE)
    on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

    base_epw <- epw_file_read(get_cache_epw())
    epw_2050 <- file.path(tmp, "cust-2050.epw")
    epw_2051 <- file.path(tmp, "cust-2051.epw")

    # Inject an inherent wind_speed sentinel (999) in disjoint months across
    # years 2050 (January) and 2051 (February).
    dt_50 <- data.table::copy(base_epw$data())
    data.table::set(dt_50, j = "year", value = rep.int(2050L, nrow(dt_50)))
    jan_row <- which(dt_50$month == 1L)[[10L]]
    feb_row <- which(dt_50$month == 2L)[[10L]]
    data.table::set(dt_50, i = jan_row, j = "wind_speed", value = 999)
    epw_obj_50 <- base_epw$clone()
    suppressMessages(epw_obj_50$set(dt_50))
    epw_obj_50$save(epw_2050, overwrite = TRUE)

    dt_51 <- data.table::copy(base_epw$data())
    data.table::set(dt_51, j = "year", value = rep.int(2051L, nrow(dt_51)))
    data.table::set(dt_51, i = feb_row, j = "wind_speed", value = 999)
    epw_obj_51 <- base_epw$clone()
    suppressMessages(epw_obj_51$set(dt_51))
    epw_obj_51$save(epw_2051, overwrite = TRUE)

    # 1. 12-row month-selection picking year 2051 for month 2: month-matched
    # baseline recognizes year 2051's inherent sentinel without false warning.
    agg_12 <- shift_epw_aggregate(
        c(epw_2050, epw_2051),
        method = epw_aggregate(
            "custom",
            id = "pick_months_2051_feb",
            boundary_smoothing_hours = 0L,
            fn = function(years_dt, meta) {
                data.table::data.table(
                    month = 1:12,
                    year = c(2050L, 2051L, rep.int(2050L, 10L))
                )
            }
        ),
        dir = file.path(tmp, "agg-cust-12"),
        sites = "cust_site",
        ui = shift_ui("none")
    )
    expect_identical(agg_12$qa_status[[1L]], "ok")
    expect_true(isTRUE(agg_12$readback_verified[[1L]]))
    expect_identical(agg_12$qa_abnormal_replaced[[1L]], 0L)

    # 2. 8760-row custom hourly returning clean year 2051 with an explicit EPW
    # missing sentinel (999) at feb_row (where year 2050 was valid):
    # baseline = NULL preserves explicit sentinels without false warnings.
    agg_8760_clean <- shift_epw_aggregate(
        c(epw_2050, epw_2051),
        method = epw_aggregate(
            "custom",
            id = "hourly_2051_clean",
            boundary_smoothing_hours = 0L,
            fn = function(years_dt, meta) {
                out <- data.table::copy(years_dt[source_year == 2051L])
                data.table::set(
                    out,
                    i = feb_row,
                    j = "wind_speed",
                    value = 999
                )
                out
            }
        ),
        dir = file.path(tmp, "agg-cust-8760-clean"),
        sites = "cust_site",
        ui = shift_ui("none")
    )
    expect_identical(agg_8760_clean$qa_status[[1L]], "ok")
    expect_true(isTRUE(agg_8760_clean$readback_verified[[1L]]))
    expect_identical(agg_8760_clean$qa_abnormal_replaced[[1L]], 0L)

    # 3. 8760-row custom hourly injecting NA_real_ at jan_row (where year 2050
    # had a sentinel) while preserving year 2051's valid sentinel at feb_row:
    # baseline = NULL ensures the new NA at jan_row is NOT masked by year 2050's
    # sentinel and triggers exactly one audited replacement.
    agg_8760_na <- shift_epw_aggregate(
        c(epw_2050, epw_2051),
        method = epw_aggregate(
            "custom",
            id = "hourly_2051_inject_na",
            boundary_smoothing_hours = 0L,
            fn = function(years_dt, meta) {
                out <- data.table::copy(years_dt[source_year == 2051L])
                data.table::set(
                    out,
                    i = feb_row,
                    j = "wind_speed",
                    value = 999
                )
                data.table::set(
                    out,
                    i = jan_row,
                    j = "wind_speed",
                    value = NA_real_
                )
                out
            }
        ),
        dir = file.path(tmp, "agg-cust-8760-na"),
        sites = "cust_site",
        ui = shift_ui("none")
    )
    expect_identical(agg_8760_na$qa_status[[1L]], "warning")
    expect_true(isTRUE(agg_8760_na$readback_verified[[1L]]))
    expect_identical(agg_8760_na$qa_abnormal_replaced[[1L]], 1L)
})

test_that("0-row shift_outputs() returns typed 0-row data.table with all provenance and QA columns", {
    expected_cols <- c(
        "product_id",
        "site_id",
        "grid_label",
        "method",
        "scale",
        "reconstruction",
        "baseline_epw_sha256",
        "sha256",
        "file_size",
        "package_version",
        "config_hash",
        "qa_status",
        "readback_verified",
        "qa_warning_count",
        "qa_abnormal_replaced",
        "qa_physical_issues",
        "qa_json"
    )

    tmp <- tempfile("pid-zero-row-")
    dir.create(tmp, recursive = TRUE)
    on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

    empty_stage <- shift_stage__new(
        ShiftOutputs,
        "outputs",
        store_path = file.path(tmp, "nonexistent-store"),
        ids = list(morph_id = "missing_morph"),
        meta = list(format = "epw", outputs = data.table::data.table())
    )
    out_stage <- shift_outputs(empty_stage, refresh = FALSE)
    expect_identical(nrow(out_stage), 0L)
    expect_true(all(expected_cols %in% names(out_stage)))

    empty_run <- shift_stage__new(
        ShiftRun,
        "run",
        store_path = file.path(tmp, "nonexistent-store"),
        ids = list(run_id = "run_empty", morph_id = NA_character_),
        meta = list(
            run = data.table::data.table(
                run_id = "run_empty",
                task = "future_epw",
                status = "planned"
            )
        )
    )
    out_run <- shift_outputs(empty_run, refresh = FALSE)
    expect_identical(nrow(out_run), 0L)
    expect_true(all(expected_cols %in% names(out_run)))

    out_agg_empty <- shift_outputs(
        empty_run,
        refresh = FALSE,
        aggregated = TRUE
    )
    expect_identical(nrow(out_agg_empty), 0L)
    expect_true(all(
        c(
            "qa_status",
            "readback_verified",
            "qa_warning_count",
            "qa_abnormal_replaced",
            "qa_physical_issues",
            "qa_json"
        ) %in%
            names(out_agg_empty)
    ))
})

# vim: fdm=marker :
