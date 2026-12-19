# End-to-end offline tests for `shift_replay(..., mode = "upgrade")`:
# 3-tier classification (`bit_exact`, `numerically_equivalent`,
# `materially_drifted`), evidence-only drift attribution across all drift
# dimensions, custom `tolerances`, and `parent_lock_sha256` lock chaining.

test_that("upgrade replay produces bit_exact, writes schema-valid chained lock with parent_lock_sha256, and chains across generations", {
    tmp <- withr::local_tempdir("replay-upgrade-chain-")
    fix <- repro_test__future_fixture(
        tmp,
        future_years = 2060L,
        hist_year = 2019L
    )
    repro_test__mock_esgf(fix$docs)

    orig_out <- file.path(tmp, "gen1-out")
    batch <- suppressWarnings(shift_epw_future(
        sites = fix$site,
        climate = fix$climate,
        periods = list(`2060s` = 2060L),
        transform = daily_transform("epwshiftr", variables = "temperature"),
        dir = orig_out,
        reference = shift_reference(2019L),
        store = file.path(tmp, "gen1-store"),
        control = shift_control(strict = FALSE, download = "never"),
        ui = shift_ui("none")
    ))
    spec_path <- file.path(orig_out, "spec.json")
    lock1_path <- file.path(orig_out, "lock.json")
    spec <- shift_spec(batch, path = spec_path)
    lock1 <- shift_lock(
        batch,
        path = lock1_path,
        spec = spec,
        output_dir = orig_out
    )
    lock1_sha <- repro__sha256_file(lock1_path)

    # Generation 2: identical inputs -> bit_exact + chained lock.json
    gen2_out <- file.path(tmp, "gen2-out")
    res2 <- suppressWarnings(shift_replay(
        spec = spec_path,
        lock = lock1_path,
        mode = "upgrade",
        dir = gen2_out,
        baselines = c(sgp = fix$base_epw),
        ui = shift_ui("none")
    ))
    expect_s3_class(res2, "shift_replay_result")
    expect_identical(attr(res2, "mode"), "upgrade")
    expect_gt(nrow(res2), 0L)
    expect_true(isTRUE(attr(res2, "all_bit_exact")))
    expect_true(isTRUE(attr(res2, "all_equivalent")))
    expect_identical(res2$classification, "bit_exact")
    expect_equal(res2$max_abs_diff, 0)
    expect_length(res2$drift_causes[[1L]], 0L)

    lock2_path <- attr(res2, "new_lock_path")
    expect_true(file.exists(lock2_path))
    lock2_disk <- jsonlite::fromJSON(lock2_path, simplifyVector = FALSE)
    expect_no_error(schema__validate_lock(lock2_disk, mode = "assert"))
    expect_identical(lock2_disk$parent_lock_sha256, lock1_sha)
    expect_identical(attr(res2, "original_lock_sha256"), lock1_sha)
    expect_identical(
        attr(res2, "new_lock_sha256"),
        repro__sha256_file(lock2_path)
    )

    # Generation 3: chains onto lock2_sha
    gen3_out <- file.path(tmp, "gen3-out")
    res3 <- suppressWarnings(shift_replay(
        spec = spec_path,
        lock = lock2_path,
        mode = "upgrade",
        dir = gen3_out,
        baselines = c(sgp = fix$base_epw),
        ui = shift_ui("none")
    ))
    lock3_disk <- jsonlite::fromJSON(
        attr(res3, "new_lock_path"),
        simplifyVector = FALSE
    )
    expect_no_error(schema__validate_lock(lock3_disk, mode = "assert"))
    expect_identical(
        lock3_disk$parent_lock_sha256,
        repro__sha256_file(lock2_path)
    )
    expect_output(print(res3), "upgrade")
})

test_that("upgrade replay classifies header-only diffs as numerically_equivalent and attributes upstream_climate_file and baseline_epw drift", {
    tmp <- withr::local_tempdir("replay-upgrade-future-")
    fix <- repro_test__future_fixture(
        tmp,
        future_years = 2060L,
        hist_year = 2019L
    )

    orig_out <- file.path(tmp, "orig-out")
    batch <- local({
        repro_test__mock_esgf(fix$docs)
        suppressWarnings(shift_epw_future(
            sites = fix$site,
            climate = fix$climate,
            periods = list(`2060s` = 2060L),
            transform = daily_transform("epwshiftr", variables = "temperature"),
            dir = orig_out,
            reference = shift_reference(2019L),
            store = file.path(tmp, "orig-store"),
            control = shift_control(strict = FALSE, download = "never"),
            ui = shift_ui("none")
        ))
    })
    spec_path <- file.path(orig_out, "spec.json")
    lock_path <- file.path(orig_out, "lock.json")
    spec <- shift_spec(batch, path = spec_path)
    lock <- shift_lock(
        batch,
        path = lock_path,
        spec = spec,
        output_dir = orig_out
    )

    # 1. Header-only comment edit on reference artifact -> numerically_equivalent
    orig_epw_path <- file.path(orig_out, lock$outputs[[1L]]$path_hint)
    hdr_copy_dir <- file.path(tmp, "ref-header-diff")
    dir.create(hdr_copy_dir, recursive = TRUE)
    hdr_epw_path <- file.path(hdr_copy_dir, lock$outputs[[1L]]$path_hint)
    dir.create(dirname(hdr_epw_path), recursive = TRUE)
    epw_lines <- readLines(orig_epw_path, warn = FALSE)
    epw_lines[[6L]] <- paste0(epw_lines[[6L]], " [reformatted-header]")
    writeLines(epw_lines, hdr_epw_path)

    lock_hdr <- lock
    lock_hdr$outputs[[1L]]$sha256 <- repro__sha256_file(hdr_epw_path)
    lock_hdr$outputs[[1L]]$file_size <- as.integer(file.size(hdr_epw_path))
    lock_hdr_path <- file.path(hdr_copy_dir, "lock.json")
    repro__write_json_atomic(lock_hdr, lock_hdr_path, overwrite = TRUE)

    res_num_eq <- local({
        repro_test__mock_esgf(fix$docs)
        suppressWarnings(shift_replay(
            spec = spec_path,
            lock = lock_hdr_path,
            mode = "upgrade",
            dir = file.path(tmp, "upgrade-num-eq"),
            baselines = c(sgp = fix$base_epw),
            reference_dir = hdr_copy_dir,
            ui = shift_ui("none")
        ))
    })
    expect_identical(res_num_eq$classification, "numerically_equivalent")
    expect_false(isTRUE(attr(res_num_eq, "all_bit_exact")))
    expect_true(isTRUE(attr(res_num_eq, "all_equivalent")))
    expect_equal(res_num_eq$max_abs_diff, 0)

    # 2. Upstream CMIP6 file upgraded to v2 (+3.0K warmer) -> materially_drifted
    #    attributed to "upstream_climate_file"
    nc_v2 <- file.path(tmp, "nc-v2", basename(fix$nc_future[[1L]]))
    dir.create(dirname(nc_v2), recursive = TRUE)
    write_local_cmip6_netcdf_fixture(
        nc_v2,
        2060L,
        "tas",
        frequency = "day"
    )
    local({
        nc <- RNetCDF::open.nc(nc_v2, write = TRUE)
        on.exit(RNetCDF::close.nc(nc), add = TRUE)
        RNetCDF::var.put.nc(nc, "tas", RNetCDF::var.get.nc(nc, "tas") + 3.0)
    })
    docs_v2 <- data.table::rbindlist(
        list(
            repro_test__cmip6_file_docs(
                nc_v2,
                year = 2060L,
                tracking_id = "hdl:21.14100/v2-tas-2060",
                version = 20250601L
            ),
            repro_test__cmip6_file_docs(
                fix$nc_hist,
                year = 2019L,
                experiment_id = "historical"
            )
        ),
        use.names = TRUE,
        fill = TRUE
    )
    res_up <- local({
        repro_test__mock_esgf(docs_v2)
        suppressWarnings(shift_replay(
            spec = spec_path,
            lock = lock_path,
            mode = "upgrade",
            dir = file.path(tmp, "upgrade-cmip6-v2"),
            baselines = c(sgp = fix$base_epw),
            ui = shift_ui("none")
        ))
    })
    expect_identical(res_up$classification, "materially_drifted")
    expect_false(isTRUE(attr(res_up, "all_equivalent")))
    expect_true(res_up$max_abs_diff > 1.0)
    expect_true("upstream_climate_file" %in% res_up$drift_causes[[1L]])
    expect_false("baseline_epw" %in% res_up$drift_causes[[1L]])

    # 3. Baseline EPW modified (+0.2C) -> materially_drifted under default tol,
    #    attributed to "baseline_epw", and numerically_equivalent with custom tol!
    base_warm <- file.path(tmp, "inputs-v2", "SGP_Singapore.epw")
    dir.create(dirname(base_warm), recursive = TRUE)
    epw_b <- EpwFile$new(fix$base_epw)
    dt_b <- epw_b$data()
    data.table::set(
        dt_b,
        j = "dry_bulb_temperature",
        value = round(dt_b$dry_bulb_temperature + 0.2, 1)
    )
    epw_b$set(dt_b)
    epw_b$save(base_warm, overwrite = TRUE)

    res_base_drift <- local({
        repro_test__mock_esgf(fix$docs)
        suppressWarnings(shift_replay(
            spec = spec_path,
            lock = lock_path,
            mode = "upgrade",
            dir = file.path(tmp, "upgrade-base-drift"),
            baselines = c(sgp = base_warm),
            ui = shift_ui("none")
        ))
    })
    expect_identical(res_base_drift$classification, "materially_drifted")
    expect_true("baseline_epw" %in% res_base_drift$drift_causes[[1L]])
    expect_false("upstream_climate_file" %in% res_base_drift$drift_causes[[1L]])
    expect_gt(res_base_drift$max_abs_diff, 0.05)

    # Same run with relaxed custom tolerances -> numerically_equivalent
    res_base_tol <- local({
        repro_test__mock_esgf(fix$docs)
        suppressWarnings(shift_replay(
            spec = spec_path,
            lock = lock_path,
            mode = "upgrade",
            dir = file.path(tmp, "upgrade-base-tol"),
            baselines = c(sgp = base_warm),
            tolerances = c(
                dry_bulb_temperature = 0.5,
                dew_point_temperature = 0.5,
                relative_humidity = 5.0
            ),
            ui = shift_ui("none")
        ))
    })
    expect_identical(res_base_tol$classification, "numerically_equivalent")
    expect_true(isTRUE(attr(res_base_tol, "all_equivalent")))
    expect_true("baseline_epw" %in% res_base_tol$drift_causes[[1L]])

    # Missing reference artifact on disk surfaces structural message in Details
    res_no_ref <- local({
        repro_test__mock_esgf(fix$docs)
        suppressWarnings(shift_replay(
            spec = spec_path,
            lock = lock_path,
            mode = "upgrade",
            dir = file.path(tmp, "upgrade-no-ref"),
            baselines = c(sgp = base_warm),
            reference_dir = file.path(tmp, "missing-ref"),
            ui = shift_ui("none")
        ))
    })
    expect_true(is.na(res_no_ref$max_abs_diff))
    expect_output(
        print(res_no_ref, width = 100L),
        "original artifact is unavailable on disk"
    )
})

test_that("upgrade replay attributes reanalysis_input, input_epws, package_or_recipe, environment, and spec_modified", {
    tmp <- withr::local_tempdir("replay-upgrade-causes-")

    # --- 1. reanalysis_input drift on reanalysis_epw ---
    nc1 <- repro_test__write_era5_epw_nc(
        file.path(tmp, "era5_2001_v1.nc"),
        year = 2001L,
        timezone = 8,
        tas_k = 295.15
    )
    nc2 <- repro_test__write_era5_epw_nc(
        file.path(tmp, "era5_2001_v2.nc"),
        year = 2001L,
        timezone = 8,
        tas_k = 298.15
    )
    site_gz <- shift_site(
        "Guangzhou",
        lon = 113.30,
        lat = 23.10,
        metadata = list(timezone = 8, elevation = 41, country = "CHN")
    )
    re_orig_dir <- file.path(tmp, "re-orig")
    re_orig <- shift_epw_reanalysis(
        shift_era5(2001L),
        site_gz,
        dir = re_orig_dir,
        data = nc1,
        extraction_method = "bilinear"
    )
    re_spec_path <- file.path(re_orig_dir, "spec.json")
    re_lock_path <- file.path(re_orig_dir, "lock.json")
    re_spec <- shift_spec(re_orig, path = re_spec_path)
    re_lock <- shift_lock(re_orig, path = re_lock_path, spec = re_spec)

    res_re_up <- shift_replay(
        spec = re_spec_path,
        lock = re_lock_path,
        mode = "upgrade",
        dir = file.path(tmp, "re-upgrade"),
        inputs = nc2,
        ui = shift_ui("none")
    )
    expect_identical(res_re_up$classification, "materially_drifted")
    expect_true("reanalysis_input" %in% res_re_up$drift_causes[[1L]])
    expect_true(res_re_up$max_abs_diff > 1.0)

    # --- 2. package_or_recipe + environment + spec_modified on reanalysis_epw ---
    lock_old_env <- re_lock
    lock_old_env$environment$epwshiftr_version <- "0.0.1"
    lock_old_env$environment$r_version <- "4.0.0"
    lock_old_path <- file.path(tmp, "re-old-env-lock.json")
    repro__write_json_atomic(lock_old_env, lock_old_path, overwrite = TRUE)
    mod_re_spec <- re_spec
    mod_re_spec$external_references <- list(list(
        id = "ref-v2",
        kind = "audit"
    ))
    res_env <- shift_replay(
        spec = mod_re_spec,
        lock = lock_old_path,
        mode = "upgrade",
        dir = file.path(tmp, "re-upgrade-env"),
        inputs = nc1,
        reference_dir = re_orig_dir,
        ui = shift_ui("none")
    )
    causes_env <- res_env$drift_causes[[1L]]
    expect_true("package_or_recipe" %in% causes_env)
    expect_true("environment" %in% causes_env)
    expect_true("spec_modified" %in% causes_env)
    expect_false("reanalysis_input" %in% causes_env)

    # --- 3. input_epws drift on aggregate_epw ---
    ann_v1 <- file.path(tmp, "agg-in-v1")
    ann_v2 <- file.path(tmp, "agg-in-v2")
    dir.create(ann_v1, recursive = TRUE)
    dir.create(ann_v2, recursive = TRUE)
    epw_v1 <- vapply(
        2015:2017,
        function(yr) {
            repro_test__write_annual_epw(
                file.path(ann_v1, sprintf("Guangzhou_%d.epw", yr)),
                yr,
                offset = (yr - 2016) * 0.5
            )
        },
        character(1L)
    )
    epw_v2 <- vapply(
        2015:2017,
        function(yr) {
            repro_test__write_annual_epw(
                file.path(ann_v2, sprintf("Guangzhou_%d.epw", yr)),
                yr,
                offset = (yr - 2016) * 0.5 + 2.5
            )
        },
        character(1L)
    )
    agg_orig_dir <- file.path(tmp, "agg-orig")
    agg_orig <- suppressWarnings(shift_epw_aggregate(
        epw_v1,
        method = epw_aggregate("tmy"),
        dir = agg_orig_dir,
        sites = "Guangzhou",
        ui = shift_ui("none")
    ))
    agg_spec_path <- file.path(agg_orig_dir, "spec.json")
    agg_lock_path <- file.path(agg_orig_dir, "lock.json")
    agg_spec <- shift_spec(agg_orig, path = agg_spec_path)
    agg_lock <- shift_lock(agg_orig, path = agg_lock_path, spec = agg_spec)

    res_agg_up <- suppressWarnings(shift_replay(
        spec = agg_spec_path,
        lock = agg_lock_path,
        mode = "upgrade",
        dir = file.path(tmp, "agg-upgrade"),
        inputs = ann_v2,
        ui = shift_ui("none")
    ))
    expect_identical(res_agg_up$classification, "materially_drifted")
    expect_true("input_epws" %in% res_agg_up$drift_causes[[1L]])
    expect_true(res_agg_up$max_abs_diff > 1.0)
})

test_that("upgrade Spec-to-S7 helpers preserve model = NULL and honor calibration dataset and options", {
    # 1. model = NULL in upgrade mode must stay NULL ("all compatible models"),
    #    never silently coerced to 3L.
    spec_all_models <- list(
        sources = list(
            cmip6 = list(
                provider = "cmip6",
                model = NULL,
                scenarios = list("ssp585"),
                activity = "ScenarioMIP",
                common = TRUE
            )
        )
    )
    cm_all <- repro_replay__cmip6_from_spec_lock(
        spec_all_models,
        lock = NULL,
        mode = "upgrade"
    )
    expect_true(S7::S7_inherits(cm_all, ShiftCmip6Spec))
    expect_null(cm_all@model)
    expect_null(cm_all@n_models)

    spec_count_models <- spec_all_models
    spec_count_models$sources$cmip6$model <- 2
    cm_two <- repro_replay__cmip6_from_spec_lock(
        spec_count_models,
        lock = NULL,
        mode = "upgrade"
    )
    expect_null(cm_two@model)
    expect_identical(cm_two@n_models, 2L)

    # 2. calibration honors dataset ("era5" / "era6") and forwards options.
    spec_cal_era5 <- list(
        calibration = list(
            mode = "reanalysis",
            dataset = "era5",
            product = "single_levels",
            access = "cds",
            periods = list(observed = list(2001L, 2002L)),
            options = list(timeout = 120, poll_interval = 10)
        )
    )
    cal_era5 <- repro_replay__calibration_from_spec(spec_cal_era5)
    expect_true(S7::S7_inherits(cal_era5, ShiftReanalysisSpec))
    expect_identical(cal_era5@dataset, "era5")
    expect_identical(cal_era5@years, c(2001L, 2002L))
    expect_equal(cal_era5@options$timeout, 120)
    expect_equal(cal_era5@options$poll_interval, 10)

    spec_cal_era6 <- spec_cal_era5
    spec_cal_era6$calibration$dataset <- "era6"
    expect_error(
        repro_replay__calibration_from_spec(spec_cal_era6),
        class = "epwshiftr_reanalysis_unavailable"
    )
})

# vim: fdm=marker :
