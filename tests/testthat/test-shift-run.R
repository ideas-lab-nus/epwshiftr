# Plan against shared local catalogs; no live ESGF request is needed.
test_local_dependencies(list(
    availability = test_cmip6_availability,
    shift_resolve__cmip6_period_coverage = test_cmip6_period_coverage
))

test_that("empty collection is partial instead of waiting for another stage", {
    calls <- new.env(parent = emptyenv())
    calls$values <- character()
    calls$file_fields <- list()
    calls$dataset_all <- logical()
    calls$dataset_limit <- list()
    empty <- esgf_test__file_docs("empty.nc")[0, , drop = FALSE]
    shift_test__mock_collect(empty, calls)

    files <- shift_collect(
        shift_request(project = "CMIP6", frequency = "mon"),
        store = tempfile("shift-empty-store-"),
        ui = shift_ui("none")
    )

    expect_identical(shift_status(files), "partial")
    expect_identical(shift_status(shift_get(files)), "partial")
})

test_that("shift_* stages run through extract, relaxed morph, and EPW output", {
    skip_on_cran()

    nc_dir <- withr::local_tempdir()
    nc <- file.path(nc_dir, local_cmip6_nc_file(2060L, variable_id = "tas"))
    write_local_cmip6_netcdf_fixture(nc, 2060L, variable_id = "tas")

    calls <- new.env(parent = emptyenv())
    calls$values <- character()
    shift_test__mock_collect(
        esgf_test__file_docs(basename(nc), opendap_url = nc, download_url = nc),
        calls
    )

    req <- shift_request(
        project = "CMIP6",
        scenarios = "ssp585",
        variables = "tas",
        frequency = "day"
    )
    site <- shift_site(
        "SIN",
        lon = 103.98,
        lat = 1.37,
        label = "singapore",
        epw = get_cache_epw()
    )
    store_path <- tempfile("shift-store-")
    periods <- epw_morph_periods(`2060s` = 2060L)
    time_window <- c("2060-01-01T00:00:00Z", "2060-12-31T23:59:59Z")

    files <- shift_collect(req, store = store_path, label = "shift-full")
    climate <- shift_extract(
        files,
        sites = site,
        periods = periods,
        time = time_window
    )
    climate_resumed <- shift_extract(
        files,
        sites = site,
        periods = periods,
        time = time_window
    )
    # Reopen both tasks through their persisted arguments, using the same real
    # climate fixture and the existing downstream result assertions.
    climate_resumed <- shift_resume(
        shift_cancel(climate_resumed),
        ui = shift_ui("none")
    )
    dl <- shift_download(files, run = FALSE, check = FALSE)
    climate_after_download <- shift_extract(
        dl,
        sites = site,
        periods = periods,
        time = time_window
    )
    transform <- daily_transform("epwshiftr", variables = "temperature")
    expect_warning(
        morphed <- shift_morph(
            climate,
            transform = transform,
            reference = climate,
            strict = FALSE
        ),
        "experimental"
    )
    morphed <- shift_resume(shift_cancel(morphed), ui = shift_ui("none"))
    epws <- shift_write(morphed, dir = "shift-epw")

    expect_true(S7::S7_inherits(files, ShiftFiles))
    expect_true(S7::S7_inherits(dl, ShiftDownload))
    expect_true(S7::S7_inherits(climate, ShiftClimate))
    expect_true(S7::S7_inherits(climate_resumed, ShiftClimate))
    expect_true(S7::S7_inherits(climate_after_download, ShiftClimate))
    expect_true(S7::S7_inherits(climate@meta$files, ShiftFiles))
    expect_null(climate@meta$download)
    expect_true(S7::S7_inherits(
        climate_after_download@meta$download,
        ShiftDownload
    ))
    expect_true(S7::S7_inherits(morphed, ShiftMorphed))
    expect_true(S7::S7_inherits(epws, ShiftOutputs))

    expect_identical(
        shift_inspect__ids(epws)$run_id,
        shift_inspect__ids(files)$run_id
    )
    expect_false(identical(
        shift_inspect__ids(climate_resumed)$run_id,
        shift_inspect__ids(files)$run_id
    ))
    expect_identical(
        shift_inspect__ids(climate_resumed)$plan_id,
        shift_inspect__ids(climate)$plan_id
    )
    expect_equal(shift_status(shift_get(epws)), "waiting")
    expect_equal(shift_status(climate), "extracted")
    expect_equal(shift_status(climate_resumed), "extracted")
    expect_equal(shift_status(climate_after_download), "extracted")
    expect_true(
        length(shift_inspect__ids(climate_after_download)$plan_id) >= 1L
    )
    expect_true(nrow(shift_inspect(climate, "coverage")) >= 1L)

    climate_cols <- c(
        "site_id",
        "variable_id",
        "time",
        "lon",
        "lat",
        "value",
        "units"
    )
    preview <- shift_data(climate, n = 2L, columns = climate_cols)
    expect_equal(nrow(preview), 2L)
    expect_named(preview, climate_cols)
    expect_equal(unique(preview$site_id), "SIN")
    expect_equal(unique(preview$variable_id), "tas")
    expect_equal(nrow(shift_data(climate, n = 0L)), 0L)
    expect_equal(nrow(shift_data(climate, variables = "missing")), 0L)
    expect_error(shift_data(climate, case_id = "missing"), "case_id")
    expect_error(shift_data(files), "ShiftClimate")
    expect_equal(shift_status(morphed), "morphed")
    expect_equal(shift_status(epws), "written")

    morphed_preview <- shift_data(
        morphed,
        n = 2L,
        columns = c(
            "case_id",
            "source_id",
            "experiment_id",
            "variant_label",
            "period",
            "dry_bulb_temperature",
            "relative_humidity"
        )
    )
    expect_equal(nrow(morphed_preview), 2L)
    expect_true(all(
        c("case_id", "period", "dry_bulb_temperature") %in%
            names(morphed_preview)
    ))
    expect_equal(unique(morphed_preview$period), "2060s")
    expect_equal(nrow(shift_data(morphed, case_id = "missing")), 0L)
    expect_error(shift_data(morphed, variables = "tas"), "variables")
    expect_error(
        shift_data(morphed, n = 1L, columns = "missing_column"),
        "Unknown"
    )

    epw_preview <- shift_data(
        epws,
        n = 2L,
        columns = c(
            "output_id",
            "case_id",
            "path",
            "period",
            "dry_bulb_temperature"
        )
    )
    expect_equal(nrow(epw_preview), 2L)
    expect_true(all(
        c("output_id", "case_id", "path", "dry_bulb_temperature") %in%
            names(epw_preview)
    ))
    expect_equal(unique(epw_preview$period), "2060s")
    expect_equal(nrow(shift_data(epws, case_id = "missing")), 0L)

    expect_named(
        morphed@meta$workflow,
        c(
            "preflight",
            "climate",
            "baseline",
            "preview",
            "plan",
            "diagnostics",
            "cases",
            "results",
            "outputs"
        )
    )
    expect_null(morphed@meta$workflow$outputs)
    expect_true(nrow(shift_outputs(epws)) >= 1L)
    epw_run <- shift_get(epws)
    expect_identical(epw_run@ids$query_id, shift_inspect__ids(files)$query_id)
    expect_identical(epw_run@ids$morph_id, shift_inspect__ids(morphed)$morph_id)
    # Persisted standalone results retain their scientific comparison identity.
    summary <- shift_summary(epw_run, refresh = FALSE)
    expect_identical(unique(summary$method), transform@method)
    expect_identical(unique(summary$scale), transform@scale)
    expect_identical(unique(summary$reconstruction), transform@reconstruction)
    expect_setequal(summary$model, shift_outputs(epws)$source_id)
    expect_setequal(summary$scenario, shift_outputs(epws)$experiment_id)
    expect_equal(sum(summary$epw_files), nrow(shift_outputs(epws)))
    expect_equal(
        sum(summary$cases),
        data.table::uniqueN(shift_outputs(epws)$case_id)
    )
})

test_that("scoped execution context restores nested, null, and failing values", {
    expect_null(shift_run__current_reporter())
    expect_identical(shift_run__catalog_unit_total(default = 7L), 7L)
    expect_null(shift_run__current_run_override())

    observed <- shift_run__with_scope(
        list(
            reporter = "rep-1",
            catalog_unit_total = 3L,
            run_override = "run-1"
        ),
        {
            outer <- shift_run__scope_get()
            inner <- shift_run__with_reporter(NULL, {
                list(
                    reporter = shift_run__current_reporter(),
                    total = shift_run__catalog_unit_total(),
                    override = shift_run__current_run_override()
                )
            })
            nested_total <- shift_run__with_catalog_unit_total(
                5L,
                shift_run__catalog_unit_total()
            )
            nested_override <- shift_run__with_run_override(
                "run-2",
                shift_run__current_run_override()
            )
            list(
                outer = outer,
                inner = inner,
                nested_total = nested_total,
                nested_override = nested_override,
                restored = shift_run__scope_get()
            )
        }
    )

    expect_identical(
        observed$outer,
        list(
            reporter = "rep-1",
            catalog_unit_total = 3L,
            run_override = "run-1",
            cmip6_pin = NULL
        )
    )
    expect_identical(
        observed$inner,
        list(reporter = NULL, total = 3L, override = "run-1")
    )
    expect_identical(observed$nested_total, 5L)
    expect_identical(observed$nested_override, "run-2")
    expect_identical(observed$restored, observed$outer)

    expect_null(shift_run__current_reporter())
    expect_identical(shift_run__catalog_unit_total(), 1L)
    expect_null(shift_run__current_run_override())

    expect_error(
        shift_run__with_scope(
            list(reporter = "rep-err", catalog_unit_total = 9L),
            stop("scoped failure")
        ),
        "scoped failure"
    )
    expect_null(shift_run__current_reporter())
    expect_identical(shift_run__catalog_unit_total(), 1L)
    expect_error(
        shift_run__with_scope(list(unknown_field = 1L), NULL),
        "Unknown shift execution scope"
    )
})

test_that("failure commands are concise for default stores and explicit otherwise", {
    default_store <- tempfile("shift-default-command-store-")
    custom_store <- tempfile("shift-custom-command-store-")
    withr::local_options(epwshiftr.dir.store = default_store)

    expect_identical(
        shift_print__run_command("shift_resume", "run-test", default_store),
        'shift_resume("run-test")'
    )
    expect_identical(
        shift_print__run_command(
            "shift_inspect",
            "run-test",
            default_store,
            'what = "logs", tail = 20L'
        ),
        'shift_inspect("run-test", what = "logs", tail = 20L)'
    )
    custom <- shift_print__run_command("shift_resume", "run-test", custom_store)
    expect_match(custom, 'shift_resume\\("run-test", store = ', perl = TRUE)
    expect_match(custom, store_normalize_path(custom_store), fixed = TRUE)
})

test_that("case coverage requires mandatory fragments and allows complete alternatives", {
    cases <- data.table::data.table(
        source_id = "model",
        experiment_id = "ssp245",
        variant_label = "r1i1p1f1",
        grid_label = "gn"
    )
    mk_cov <- function(exp, vars, complete) {
        data.table::data.table(
            source_id = "model",
            experiment_id = exp,
            variant_label = "r1i1p1f1",
            grid_label = "gn",
            variable_id = vars,
            plan_id = paste0("plan-", seq_along(vars)),
            complete = complete
        )
    }
    fut <- mk_cov("ssp245", c("tas", "tas"), c(TRUE, TRUE))
    ref <- mk_cov("historical", c("tas", "tas"), c(TRUE, FALSE))
    res <- shift_run__case_fulfilment(cases, fut, ref, "tas", TRUE)
    expect_identical(
        c(res$status, res$missing_reason),
        c("missing", "reference/tas")
    )

    data.table::set(ref, j = "complete", value = c(TRUE, TRUE))
    data.table::set(fut, j = "complete", value = c(TRUE, FALSE))
    res <- shift_run__case_fulfilment(cases, fut, ref, "tas", TRUE)
    expect_identical(
        c(res$status, res$missing_reason),
        c("missing", "future/tas")
    )

    data.table::set(fut, j = "complete", value = c(TRUE, TRUE))
    res <- shift_run__case_fulfilment(cases, fut, ref, "tas", TRUE)
    expect_identical(res$status, "ready")
    expect_true(is.na(res$missing_reason))

    # Optional failures do not block a complete required-variable alternative
    alt_cov <- mk_cov(
        "ssp245",
        c("tas", "tasmin", "hurs", "hurs", "huss", "ps"),
        c(TRUE, FALSE, TRUE, FALSE, TRUE, TRUE)
    )
    alt_res <- shift_run__case_fulfilment(
        cases,
        alt_cov,
        data.table::data.table(),
        c("tas", "hurs"),
        FALSE,
        requirements = list(
            tas = list("tas"),
            hurs = list("hurs", c("huss", "tas", "ps"))
        )
    )
    expect_identical(alt_res$status, "ready")
    expect_identical(
        shift_run__complete_variables(data.table::data.table()),
        character()
    )
})

test_that("shift_epw_future() publishes external EPWs directly, auto-reclaims morph parquets, and rebuilds offline", {
    skip_on_cran()

    calls <- cli_shift_test_mock_monthly_fixtures()
    test_local_dependencies(list(
        availability = function(...) {
            args <- list(...)
            args$source <- "EC-Earth3"
            do.call(test_cmip6_availability, args)
        }
    ))
    climate <- shift_cmip6(
        model = 1L,
        scenarios = "ssp585",
        frequency = "mon",
        table = "Amon",
        grid = "gr",
        index_nodes = "https://example.org"
    )
    transform <- monthly_transform("epwshiftr")
    site <- shift_site(
        "SIN",
        lon = 103.98,
        lat = 1.37,
        label = "singapore",
        epw = get_cache_epw()
    )
    store_path <- withr::local_tempdir()
    out_dir <- withr::local_tempdir()
    out_dir_b <- withr::local_tempdir()
    out_dir_sec <- withr::local_tempdir()
    out_dir_ov <- withr::local_tempdir()

    batch <- shift_epw_future(
        sites = site,
        climate = climate,
        periods = list(`2060s` = 2060L),
        transform = transform,
        dir = out_dir,
        store = store_path,
        control = shift_control(strict = FALSE),
        ui = shift_ui("none")
    )

    child <- batch@meta$children[[1L]]
    outputs <- shift_outputs(batch, refresh = FALSE)
    expect_equal(nrow(outputs), 1L)
    expect_identical(outputs$storage_state, "external")
    expect_true(is.na(outputs$path))
    expect_true(file.exists(outputs$export_path))
    expect_identical(
        outputs$export_sha256,
        checksum_file(outputs$export_path)
    )
    expect_identical(
        outputs$export_size,
        as.numeric(file.info(outputs$export_path, extra_cols = FALSE)$size)
    )
    expect_length(
        list.files(
            file.path(child@store_path, "outputs", "future-epw"),
            pattern = "[.]epw$",
            recursive = TRUE
        ),
        0L
    )

    store <- EsgStore$new(child@store_path)
    on.exit(try(store$close(), silent = TRUE), add = TRUE)
    morph_id <- child@ids$morph_id
    morph_res <- morph_store__read_morph_rows(
        store,
        "epw_morph_result",
        morph_id,
        normalize = TRUE
    )
    expect_identical(morph_res$storage_state, "pruned")
    expect_false(anyNA(morph_res$pruned_at))
    art_rows <- store_catalog__read_in(
        store__conn(store),
        "artifact",
        "artifact_id",
        morph_res$artifact_id
    )
    expect_identical(art_rows$storage_state, "pruned")
    expect_false(anyNA(art_rows$pruned_at))
    expect_length(
        list.files(
            file.path(child@store_path, "outputs", "epw-morph"),
            pattern = "[.]parquet$",
            recursive = TRUE
        ),
        0L
    )
    proc_ref <- morph_store__process_reference(
        morph_res,
        store_root = child@store_path,
        required = TRUE
    )
    expect_true(file.exists(store_abs_path(
        proc_ref$path,
        root = child@store_path
    )))
    store$close()

    expect_equal(sum(shift_check(batch)$severity == "error"), 0L)
    out_stage <- shift_inspect__result(child)
    expect_identical(
        shift_outputs(out_stage, refresh = FALSE)$product_id,
        outputs$product_id
    )
    expect_identical(
        shift_outputs(child, refresh = FALSE)$product_id,
        outputs$product_id
    )
    expect_identical(
        shift_check(out_stage)[stage == "outputs"]$severity,
        shift_check(child)[stage == "outputs"]$severity
    )
    expect_identical(
        shift_check(batch)$severity,
        shift_check(child)$severity
    )
    sum_ext <- shift_summary(batch, refresh = FALSE, weather = TRUE)
    expect_identical(sum_ext$epw_files, 1L)
    expect_identical(sum_ext$weather_hours, 8760L)

    epw_rows <- shift_data(
        shift_stage__new(
            ShiftOutputs,
            "outputs",
            store_path = child@store_path,
            ids = list(morph_id = morph_id)
        ),
        n = 2L,
        columns = c("export_path", "dry_bulb_temperature")
    )
    expect_equal(nrow(epw_rows), 2L)
    expect_identical(epw_rows$export_path, rep(outputs$export_path, 2L))

    morphed_stage <- shift_stage__new(
        ShiftMorphed,
        "morphed",
        store_path = child@store_path,
        ids = list(morph_id = morph_id)
    )
    expect_error(
        shift_data(morphed_stage),
        class = "epwshiftr_artifact_pruned"
    )

    # Secondary shift_write() export must not overwrite the authoritative external path.
    shift_write(
        shift_get(child@ids$run_id, store = child@store_path),
        dir = out_dir_sec,
        ui = shift_ui("none")
    )
    unlink(out_dir_sec, recursive = TRUE)
    reopened_child <- shift_get(child@ids$run_id, store = child@store_path)
    expect_identical(
        shift_outputs(reopened_child)$export_path,
        outputs$export_path
    )
    expect_equal(sum(shift_check(reopened_child)$severity == "error"), 0L)
    expect_equal(nrow(shift_data(reopened_child, n = 2L)), 2L)

    # Corrupted external EPWs are flagged by shift_check(), rejected by shift_data(),
    # and repaired offline by shift_resume() without requiring source NetCDFs.
    orig_sha <- outputs$export_sha256
    writeLines("CORRUPTED-EPW", outputs$export_path)
    corrupt_diags <- shift_check(batch)
    expect_true("corrupted_exported_epw_output" %in% corrupt_diags$code)
    expect_error(
        shift_data(batch),
        class = "epwshiftr_artifact_corrupted"
    )
    nc_bak_dir <- withr::local_tempdir()
    nc_files <- unname(calls$files)
    file.rename(nc_files, file.path(nc_bak_dir, basename(nc_files)))
    local({
        withr::local_options(list(epwshiftr.dir_cache = tempfile()))
        testthat::local_mocked_bindings(
            query__collect = function(...) {
                stop("Unexpected remote catalog call")
            },
            opendap__fetch = function(...) {
                stop("Unexpected remote OPeNDAP call")
            },
            .package = "epwshiftr"
        )
        repaired_corrupt <- shift_resume(batch, ui = shift_ui("none"))
        expect_identical(shift_status(repaired_corrupt), "completed")
        expect_identical(checksum_file(outputs$export_path), orig_sha)
    })

    # Offline shift_resume(batch) also rebuilds deleted external EPWs from saved extracts.
    unlink(outputs$export_path)
    local({
        withr::local_options(list(epwshiftr.dir_cache = tempfile()))
        testthat::local_mocked_bindings(
            query__collect = function(...) {
                stop("Unexpected remote catalog call")
            },
            opendap__fetch = function(...) {
                stop("Unexpected remote OPeNDAP call")
            },
            .package = "epwshiftr"
        )
        rebuilt_batch <- shift_resume(batch, ui = shift_ui("none"))
        expect_identical(shift_status(rebuilt_batch), "completed")
        expect_true(file.exists(outputs$export_path))
        expect_identical(checksum_file(outputs$export_path), orig_sha)
        expect_equal(sum(shift_check(rebuilt_batch)$severity == "error"), 0L)
        expect_length(
            list.files(
                file.path(child@store_path, "outputs", "epw-morph"),
                pattern = "[.]parquet$",
                recursive = TRUE
            ),
            0L
        )
    })

    # A -> B -> A delivery preserves A's outputs without failing or hijacking child A.
    file.rename(file.path(nc_bak_dir, basename(nc_files)), nc_files)
    batch_b <- shift_epw_future(
        sites = site,
        climate = climate,
        periods = list(`2060s` = 2060L),
        transform = transform,
        dir = out_dir_b,
        store = store_path,
        control = shift_control(strict = FALSE),
        ui = shift_ui("none")
    )
    expect_identical(
        shift_outputs(shift_get(
            child@ids$run_id,
            store = child@store_path
        ))$export_path,
        outputs$export_path
    )
    batch_a2 <- shift_epw_future(
        sites = site,
        climate = climate,
        periods = list(`2060s` = 2060L),
        transform = transform,
        dir = out_dir,
        store = store_path,
        control = shift_control(strict = FALSE),
        ui = shift_ui("none")
    )
    expect_identical(shift_status(batch_a2), "completed")
    expect_identical(
        shift_outputs(batch_a2, refresh = FALSE)$export_path,
        outputs$export_path
    )

    # Runs configured with overwrite = TRUE repair both corrupted and deleted EPWs
    # offline from saved extracts across both foreground and worker execution.
    batch_ov <- shift_epw_future(
        sites = site,
        climate = climate,
        periods = list(`2060s` = 2060L),
        transform = transform,
        dir = out_dir_ov,
        store = store_path,
        control = shift_control(strict = FALSE, overwrite = TRUE),
        ui = shift_ui("none")
    )
    ov_out <- shift_outputs(batch_ov, refresh = FALSE)
    expect_true(file.exists(ov_out$export_path))
    writeLines("CORRUPTED-OV", ov_out$export_path)
    file.rename(nc_files, file.path(nc_bak_dir, basename(nc_files)))
    local({
        withr::local_options(list(epwshiftr.dir_cache = tempfile()))
        testthat::local_mocked_bindings(
            query__collect = function(...) {
                stop("Unexpected remote catalog call")
            },
            opendap__fetch = function(...) {
                stop("Unexpected remote OPeNDAP call")
            },
            .package = "epwshiftr"
        )
        rebuilt_ov <- shift_resume(batch_ov, ui = shift_ui("none"))
        expect_identical(shift_status(rebuilt_ov), "completed")
        expect_identical(
            checksum_file(ov_out$export_path),
            ov_out$export_sha256
        )

        # Detached worker execution via shift_job__job_main() also uses saved extracts offline.
        ov_child <- batch_ov@meta$children[[1L]]
        unlink(ov_out$export_path)
        ov_store <- shift_run_store__open(ov_child)
        ov_job <- tryCatch(
            shift_run_store__job_create(
                ov_store,
                ov_child@ids$run_id,
                mode = "process",
                ui = shift_ui("none")
            ),
            finally = try(ov_store$close(), silent = TRUE)
        )
        shift_job__job_main(
            ov_child@store_path,
            ov_child@ids$run_id,
            ov_job$job_id[[1L]]
        )
        expect_true(file.exists(ov_out$export_path))
        expect_identical(
            checksum_file(ov_out$export_path),
            ov_out$export_sha256
        )
    })
})

test_that("shift_control(keep_internal_outputs = TRUE) hashes separately, keeps internal copies, and isolates dual-copy runs", {
    skip_on_cran()

    calls <- cli_shift_test_mock_monthly_fixtures()
    test_local_dependencies(list(
        availability = function(...) {
            args <- list(...)
            args$source <- "EC-Earth3"
            do.call(test_cmip6_availability, args)
        }
    ))
    climate <- shift_cmip6(
        model = 1L,
        scenarios = "ssp585",
        frequency = "mon",
        table = "Amon",
        grid = "gr",
        index_nodes = "https://example.org"
    )
    transform <- monthly_transform("epwshiftr")
    site <- shift_site(
        "SIN",
        lon = 103.98,
        lat = 1.37,
        label = "singapore",
        epw = get_cache_epw()
    )
    store_path <- withr::local_tempdir()
    out_dir_a <- withr::local_tempdir()
    out_dir_b <- withr::local_tempdir()

    batch <- shift_epw_future(
        sites = site,
        climate = climate,
        periods = list(`2060s` = 2060L),
        transform = transform,
        dir = out_dir_a,
        store = store_path,
        control = shift_control(
            strict = FALSE,
            keep_internal_outputs = TRUE
        ),
        ui = shift_ui("none")
    )

    child <- batch@meta$children[[1L]]
    outputs <- shift_outputs(batch, refresh = FALSE)
    expect_equal(nrow(outputs), 1L)
    expect_identical(outputs$storage_state, "internal")
    expect_false(is.na(outputs$path))
    expect_true(file.exists(store_abs_path(
        outputs$path,
        root = child@store_path
    )))
    expect_true(file.exists(outputs$export_path))
    expect_identical(
        outputs$export_sha256,
        checksum_file(outputs$export_path)
    )
    expect_identical(
        outputs$export_size,
        as.numeric(file.info(outputs$export_path, extra_cols = FALSE)$size)
    )

    # Replacing a dual-copy export with unrelated weather flags shift_check(),
    # falls back to verified internal weather in shift_data(), and repairs via shift_resume().
    morphed_tdb <- shift_data(
        batch,
        n = 1L,
        columns = "dry_bulb_temperature"
    )$dry_bulb_temperature
    baseline_tdb <- epw_file_read(get_cache_epw())$data()$dry_bulb_temperature[[
        1L
    ]]
    expect_false(isTRUE(all.equal(morphed_tdb, baseline_tdb)))
    expect_true(file.copy(
        get_cache_epw(),
        outputs$export_path,
        overwrite = TRUE
    ))
    expect_true(
        "corrupted_exported_epw_output" %in% shift_check(batch)$code
    )
    expect_equal(
        shift_data(
            batch,
            n = 1L,
            columns = "dry_bulb_temperature"
        )$dry_bulb_temperature,
        morphed_tdb
    )
    repaired_swap <- shift_resume(batch, ui = shift_ui("none"))
    expect_identical(shift_status(repaired_swap), "completed")
    expect_identical(
        checksum_file(outputs$export_path),
        outputs$export_sha256
    )

    # Deleting the exported copy of a dual-copy run still allows shift_summary()
    # and shift_data() to read the surviving internal EPW, then shift_resume() restores it.
    unlink(outputs$export_path)
    sum_fallback <- shift_summary(batch, refresh = FALSE, weather = TRUE)
    expect_identical(sum_fallback$epw_files, 1L)
    expect_identical(sum_fallback$weather_hours, 8760L)
    expect_equal(nrow(shift_data(batch, n = 2L)), 2L)
    expect_false(shift_run_store__with_store(
        child,
        function(s) shift_run__run_artifacts_complete(s, child@ids$run_id)
    ))

    rebuilt_dual <- shift_resume(batch, ui = shift_ui("none"))
    expect_identical(shift_status(rebuilt_dual), "completed")
    expect_true(file.exists(outputs$export_path))
    expect_identical(
        checksum_file(outputs$export_path),
        outputs$export_sha256
    )
    expect_true(shift_run_store__with_store(
        child,
        function(s) shift_run__run_artifacts_complete(s, child@ids$run_id)
    ))

    # Dual-copy A -> dual-copy B -> external-only A isolates A's paths in both
    # shift_outputs() and shift_data(), and reuses verified A via artifact hash.
    batch_b <- shift_epw_future(
        sites = site,
        climate = climate,
        periods = list(`2060s` = 2060L),
        transform = transform,
        dir = out_dir_b,
        store = store_path,
        control = shift_control(
            strict = FALSE,
            keep_internal_outputs = TRUE
        ),
        ui = shift_ui("none")
    )
    child_b <- batch_b@meta$children[[1L]]
    out_b <- shift_outputs(batch_b, refresh = FALSE)
    expect_identical(
        shift_outputs(batch, refresh = FALSE)$export_path,
        outputs$export_path
    )
    expect_identical(
        shift_data(
            batch,
            n = 1L,
            columns = "export_path",
            refresh = FALSE
        )$export_path,
        outputs$export_path
    )
    ext_after_b <- shift_epw_future(
        sites = site,
        climate = climate,
        periods = list(`2060s` = 2060L),
        transform = transform,
        dir = out_dir_a,
        store = store_path,
        control = shift_control(strict = FALSE),
        ui = shift_ui("none")
    )
    expect_identical(shift_status(ext_after_b), "completed")
    expect_false(identical(batch@ids$batch_id, ext_after_b@ids$batch_id))
    ext_outputs <- shift_outputs(ext_after_b, refresh = FALSE)
    expect_identical(ext_outputs$storage_state, "external")
    expect_identical(ext_outputs$export_path, outputs$export_path)

    # A subsequent flat dual-copy run must not delete nested dual-copy A's internal row.
    batch_flat <- shift_epw_future(
        sites = site,
        climate = climate,
        periods = list(`2060s` = 2060L),
        transform = transform,
        dir = out_dir_a,
        store = store_path,
        control = shift_control(
            strict = FALSE,
            keep_internal_outputs = TRUE,
            output_layout = "flat"
        ),
        ui = shift_ui("none")
    )
    expect_identical(shift_status(batch_flat), "completed")
    unlink(out_b$export_path)
    expect_true(shift_run_store__with_store(
        child,
        function(s) shift_run__run_artifacts_complete(s, child@ids$run_id)
    ))
    expect_false(shift_run_store__with_store(
        child_b,
        function(s) shift_run__run_artifacts_complete(s, child_b@ids$run_id)
    ))
})

test_that("multi-year direct export handles auto-reclaim recovery, member ordering, per-file summary, and extract tamper detection", {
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
    tr <- daily_transform("linear_scaling", output = "multi_year")
    store_dir <- file.path(tmp, "store")
    dir_a <- file.path(tmp, "out-a")
    times <- seq(
        as.POSIXct("2019-01-01 00:00:00", tz = "UTC"),
        as.POSIXct("2020-12-31 23:00:00", tz = "UTC"),
        by = "hour"
    )
    reanalysis_store__ingest_series(
        store = store_dir,
        site = fix$site,
        variable_id = "tas",
        years = 2019:2020,
        field_data = data.table::data.table(
            utc_time = times,
            value = 300.15 + 2 * sin(seq_along(times) / 24),
            grid_lat = 1.25,
            grid_lon = 104.0,
            grid_dist_km = 13.5
        ),
        units = "K",
        product = "single_levels",
        access = "cds",
        extraction_method = "nearest",
        asset_sha256 = repro_test__sha("1"),
        overwrite = TRUE
    )

    batch <- suppressWarnings(shift_epw_future(
        sites = fix$site,
        climate = fix$climate,
        periods = list(`2050s` = c(2050L, 2051L)),
        transform = tr,
        reference = shift_reference(2019:2020),
        calibration = shift_era5(2019:2020),
        dir = dir_a,
        store = store_dir,
        control = shift_control(strict = FALSE),
        ui = shift_ui("none")
    ))
    child <- batch@meta$children[[1L]]
    out <- shift_outputs(batch, refresh = FALSE)
    expect_equal(nrow(out), 2L)
    expect_identical(out$weather_year, c(2050L, 2051L))
    expect_true(all(file.exists(out$export_path)))
    expect_identical(
        list.files(
            file.path(child@store_path, "outputs", "epw-morph"),
            pattern = "\\.parquet$",
            recursive = TRUE
        ),
        character()
    )
    expect_true(shift_run_store__with_store(
        child,
        function(s) shift_run__run_artifacts_complete(s, child@ids$run_id)
    ))

    # Truncating member 1 (2050) fails completion checks, surfaces per-file
    # unreadability, and preserves c(2050L, 2051L) order after offline repair.
    orig_sha <- out$export_sha256
    writeLines("CORRUPTED", out$export_path[[1L]])
    expect_false(shift_run_store__with_store(
        child,
        function(s) shift_run__run_artifacts_complete(s, child@ids$run_id)
    ))
    sum_dt <- shift_summary(batch, weather = TRUE, ui = shift_ui("none"))
    expect_identical(sum_dt$epw_files[[1L]], 2L)
    expect_identical(sum_dt$available_files[[1L]], 1L)
    expect_identical(sum_dt$unreadable_files[[1L]], 1L)
    expect_false(is.na(sum_dt$weather_error[[1L]]))

    local({
        testthat::local_mocked_bindings(
            query__collect = function(...) stop("Unexpected remote call"),
            opendap__fetch = function(...) stop("Unexpected remote fetch"),
            .package = "epwshiftr"
        )
        repaired <- suppressWarnings(shift_resume(batch, ui = shift_ui("none")))
        expect_identical(shift_status(repaired), "completed")
        expect_identical(
            shift_outputs(repaired, refresh = FALSE)$weather_year,
            c(2050L, 2051L)
        )
        expect_identical(
            vapply(
                out$export_path,
                checksum_file,
                character(1L),
                USE.NAMES = FALSE
            ),
            orig_sha
        )
    })

    # Tampering with a saved extract Parquet invalidates extracts_complete();
    # paired with a damaged owned EPW, shift_resume() re-acquires and repairs
    # cleanly without tripping pre-existing output ownership guards.
    ext_rel <- shift_run_store__with_store(child, function(s) {
        r <- store_catalog__read_in(
            store__conn(s),
            "extraction_result",
            "plan_id",
            shift_run__decode_id_json(child@meta$run$plan_ids_json[[1L]])
        )
        r$output_path[[1L]]
    })
    writeLines("BAD_EXTRACT", file.path(child@store_path, ext_rel))
    expect_false(shift_run_store__with_store(
        child,
        function(s) shift_run__extracts_complete(s, child@ids$run_id)
    ))
    writeLines("CORRUPTED", out$export_path[[2L]])
    reacquired <- suppressWarnings(shift_resume(batch, ui = shift_ui("none")))
    expect_identical(shift_status(reacquired), "completed")
    expect_identical(
        vapply(
            out$export_path,
            checksum_file,
            character(1L),
            USE.NAMES = FALSE
        ),
        orig_sha
    )
})

test_that("multi-member dual-copy runs stay isolated across layouts, bound shift_data, and fall back to artifact hashes", {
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
    tr <- daily_transform("linear_scaling", output = "multi_year")
    store_dir <- file.path(tmp, "store")
    dir_a <- file.path(tmp, "out-a")
    dir_b <- file.path(tmp, "out-b")
    dir.create(dir_a, recursive = TRUE, showWarnings = FALSE)
    dir.create(dir_b, recursive = TRUE, showWarnings = FALSE)
    dir_a <- normalizePath(dir_a, winslash = "/", mustWork = TRUE)
    dir_b <- normalizePath(dir_b, winslash = "/", mustWork = TRUE)
    times <- seq(
        as.POSIXct("2019-01-01 00:00:00", tz = "UTC"),
        as.POSIXct("2020-12-31 23:00:00", tz = "UTC"),
        by = "hour"
    )
    reanalysis_store__ingest_series(
        store = store_dir,
        site = fix$site,
        variable_id = "tas",
        years = 2019:2020,
        field_data = data.table::data.table(
            utc_time = times,
            value = 300.15 + 2 * sin(seq_along(times) / 24),
            grid_lat = 1.25,
            grid_lon = 104.0,
            grid_dist_km = 13.5
        ),
        units = "K",
        product = "single_levels",
        access = "cds",
        extraction_method = "nearest",
        asset_sha256 = repro_test__sha("1"),
        overwrite = TRUE
    )

    batch_a <- suppressWarnings(shift_epw_future(
        sites = fix$site,
        climate = fix$climate,
        periods = list(`2050s` = c(2050L, 2051L)),
        transform = tr,
        reference = shift_reference(2019:2020),
        calibration = shift_era5(2019:2020),
        dir = dir_a,
        store = store_dir,
        control = shift_control(
            strict = FALSE,
            keep_internal_outputs = TRUE,
            output_layout = "nested"
        ),
        ui = shift_ui("none")
    ))
    batch_b <- suppressWarnings(shift_epw_future(
        sites = fix$site,
        climate = fix$climate,
        periods = list(`2050s` = c(2050L, 2051L)),
        transform = tr,
        reference = shift_reference(2019:2020),
        calibration = shift_era5(2019:2020),
        dir = dir_b,
        store = store_dir,
        control = shift_control(
            strict = FALSE,
            keep_internal_outputs = TRUE,
            output_layout = "flat"
        ),
        ui = shift_ui("none")
    ))

    child_a <- batch_a@meta$children[[1L]]
    child_b_dir <- normalizePath(
        batch_b@meta$children[[1L]]@meta$run$output_dir[[1L]],
        winslash = "/",
        mustWork = TRUE
    )
    out_a <- shift_outputs(batch_a, refresh = FALSE)
    out_b <- shift_outputs(batch_b, refresh = FALSE)
    expect_equal(nrow(out_a), 2L)
    expect_equal(nrow(out_b), 2L)
    expect_true(all(startsWith(out_a$export_path, paste0(dir_a, "/"))))
    expect_true(all(startsWith(out_b$export_path, paste0(dir_b, "/"))))
    expect_true(all(dirname(out_b$export_path) == child_b_dir))
    expect_equal(
        nrow(shift_check(shift_inspect__result(child_a))[severity == "error"]),
        0L
    )

    # Legacy internal exports lacking export_sha256/export_size still validate
    # against their linked store artifact when require_integrity = TRUE.
    shift_run_store__with_store(child_a, function(s) {
        rows <- store_catalog__read_in(
            store__conn(s),
            "epw_output",
            "output_id",
            out_a$output_id
        )
        row1 <- rows[1L]
        data.table::set(row1, j = "export_sha256", value = NA_character_)
        data.table::set(row1, j = "export_size", value = NA_real_)
        expect_true(morph_store__export_file_valid(
            row1,
            s,
            require_integrity = TRUE
        ))
    })

    # Bounded shift_data(n = 1L) only hashes/reads member 1, even if member 2 is damaged.
    writeLines("BAD_EPW", out_a$export_path[[2L]])
    int_2 <- store_abs_path(out_a$path[[2L]], root = child_a@store_path)
    writeLines("BAD_INT", int_2)
    expect_equal(nrow(shift_data(child_a, n = 1L)), 1L)
})

test_that("repair refuses cross-run valid EPWs, validates baseline identity, and retains standalone Parquets", {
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
    shared_out <- file.path(tmp, "shared-out")

    # 1. Cross-run overwrite protection & internal-only isolation vs standalone Parquet retention.
    base_copy <- file.path(tmp, "editable-base.epw")
    expect_true(file.copy(get_cache_epw(), base_copy, overwrite = TRUE))
    site_copy <- shift_site("sgp", epw = base_copy)
    clim_ext <- suppressWarnings(shift_extract(
        fix$climate,
        sites = site_copy,
        years = list(historical = 2019L, ssp585 = 2060L),
        variables = "tas",
        extraction_method = "nearest",
        acquisition = "http",
        store = store_dir,
        ui = shift_ui("none")
    ))
    morphed_standalone <- suppressWarnings(shift_morph(
        clim_ext,
        baseline = site_copy,
        transform = tr,
        reference = shift_reference(2019L),
        ui = shift_ui("none")
    ))
    expect_equal(nrow(shift_data(morphed_standalone, n = 1L)), 1L)

    epws_int <- suppressWarnings(shift_write(
        morphed_standalone,
        dir = "outputs/internal-standalone",
        ui = shift_ui("none")
    ))
    b_dual <- suppressWarnings(shift_epw_future(
        sites = site_copy,
        climate = fix$climate,
        periods = list(`2060s` = 2060L),
        transform = tr,
        reference = shift_reference(2019L),
        dir = file.path(tmp, "dual-out"),
        store = store_dir,
        control = shift_control(
            strict = FALSE,
            keep_internal_outputs = TRUE,
            extraction_method = "nearest"
        ),
        ui = shift_ui("none")
    ))
    b_near <- suppressWarnings(shift_epw_future(
        sites = site_copy,
        climate = fix$climate,
        periods = list(`2060s` = 2060L),
        transform = tr,
        reference = shift_reference(2019L),
        dir = shared_out,
        store = store_dir,
        control = shift_control(
            strict = FALSE,
            extraction_method = "nearest"
        ),
        ui = shift_ui("none")
    ))
    expect_true(all(is.na(shift_outputs(epws_int)$export_path)))
    expect_equal(nrow(shift_check(epws_int)[severity == "error"]), 0L)
    expect_equal(nrow(shift_check(b_dual)[severity == "error"]), 0L)
    expect_equal(nrow(shift_data(morphed_standalone, n = 1L)), 1L)
    # Reclaimed future_epw morph Parquets report status/storage_state = "pruned".
    near_morph_art <- shift_run_store__with_store(
        b_near@meta$children[[1L]],
        function(s) {
            mr <- store_catalog__read_in(
                store__conn(s),
                "epw_morph_result",
                "morph_id",
                b_near@meta$children[[1L]]@meta$run$morph_id[[1L]]
            )
            s$validate(artifact_id = mr$artifact_id)
        }
    )
    expect_identical(near_morph_art$status, "pruned")
    expect_identical(near_morph_art$storage_state, "pruned")

    # Bilinear dual-copy overwrite replaces shared_out cleanly; even after a
    # secondary export elsewhere shifts epw_output.export_path, resuming nearest
    # without overwrite = TRUE must refuse to clobber bilinear's valid EPW.
    b_bilin <- suppressWarnings(shift_epw_future(
        sites = site_copy,
        climate = fix$climate,
        periods = list(`2060s` = 2060L),
        transform = tr,
        reference = shift_reference(2019L),
        dir = shared_out,
        store = store_dir,
        control = shift_control(
            strict = FALSE,
            overwrite = TRUE,
            keep_internal_outputs = TRUE,
            extraction_method = "bilinear"
        ),
        ui = shift_ui("none")
    ))
    bilin_out <- shift_outputs(b_bilin, refresh = FALSE)
    shift_write(
        shift_inspect__result(b_bilin@meta$children[[1L]]),
        dir = file.path(tmp, "bilin-secondary"),
        ui = shift_ui("none")
    )
    expect_false(identical(
        shift_status(suppressWarnings(shift_resume(
            b_near,
            ui = shift_ui("none")
        ))),
        "completed"
    ))
    expect_identical(
        checksum_file(bilin_out$export_path),
        bilin_out$export_sha256
    )
    expect_equal(nrow(shift_check(b_bilin)[severity == "error"]), 0L)

    # 2. Baseline identity verification rejects modified baseline EPWs before modifying the run.
    unlink(bilin_out$export_path)
    writeLines(
        c("! modified baseline", readLines(base_copy)[-1L]),
        base_copy
    )
    expect_error(
        suppressWarnings(shift_resume(b_bilin, ui = shift_ui("none"))),
        class = "epwshiftr_baseline_changed"
    )

    # 3. Selective batch baseline check ignores intact children and does not
    # pollute batch shared_failure receipts when an active child baseline changed.
    base_a <- file.path(tmp, "site-a.epw")
    base_b <- file.path(tmp, "site-b.epw")
    expect_true(file.copy(get_cache_epw(), base_a, overwrite = TRUE))
    expect_true(file.copy(get_cache_epw(), base_b, overwrite = TRUE))
    b2_store <- file.path(tmp, "b2-store")
    batch2 <- suppressWarnings(shift_epw_future(
        sites = list(
            shift_site("site_a", epw = base_a),
            shift_site("site_b", epw = base_b)
        ),
        climate = fix$climate,
        periods = list(`2060s` = 2060L),
        transform = tr,
        reference = shift_reference(2019L),
        dir = file.path(tmp, "b2-out"),
        store = b2_store,
        control = shift_control(strict = FALSE),
        ui = shift_ui("none")
    ))
    out2 <- shift_outputs(batch2, refresh = FALSE)
    lines_a <- readLines(base_a)
    lines_a[[6L]] <- "COMMENTS 1,changed intact site A"
    writeLines(lines_a, base_a)
    unlink(out2$export_path[grepl("site_b", out2$site_id)])
    batch2_resumed <- suppressWarnings(shift_resume(
        batch2,
        ui = shift_ui("none")
    ))
    expect_identical(shift_status(batch2_resumed), "completed")

    # Force site_b down the has_extracts = FALSE path with a modified baseline;
    # batch receipt must not record shared_failure = "unknown source".
    unlink(out2$export_path[grepl("site_b", out2$site_id)])
    shift_run_store__with_store(
        batch2_resumed@meta$children[[2L]],
        function(s) {
            c2 <- batch2_resumed@meta$children[[2L]]
            pids <- shift_run__decode_id_json(c2@meta$run$plan_ids_json[[1L]])
            res_rows <- store_catalog__read_in(
                store__conn(s),
                "extraction_result",
                "plan_id",
                pids
            )
            unlink(store_abs_path(res_rows$output_path[[1L]], root = s$path))
        }
    )
    lines_b <- readLines(base_b)
    lines_b[[6L]] <- "COMMENTS 1,changed rebuilding site B"
    writeLines(lines_b, base_b)
    expect_error(
        suppressWarnings(shift_resume(batch2_resumed, ui = shift_ui("none"))),
        class = "epwshiftr_baseline_changed"
    )
    receipt2 <- shift_batch__receipt_read(
        file.path(b2_store, "batches"),
        batch2_resumed@ids$batch_id
    )
    expect_null(receipt2$shared_failure)
})

test_that("partial future_epw runs retry missing extraction scenarios on resume", {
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
    nc_126 <- file.path(
        tmp,
        "tas_day_EC-Earth3_ssp126_r1i1p1f1_gr_20600101-20601231.nc"
    )
    write_local_cmip6_netcdf_fixture(nc_126, 2060L, variable_id = "tas")
    nc_126_bak <- paste0(nc_126, ".bak")
    doc_126 <- data.table::copy(fix$docs[fix$docs$experiment_id == "ssp585"][
        1L
    ])
    data.table::set(doc_126, j = "experiment_id", value = "ssp126")
    data.table::set(
        doc_126,
        j = "dataset_id",
        value = sub("ssp585", "ssp126", doc_126$dataset_id)
    )
    data.table::set(
        doc_126,
        j = "id",
        value = sprintf("%s|%s", basename(nc_126), doc_126$dataset_id)
    )
    data.table::set(
        doc_126,
        j = "instance_id",
        value = sub("ssp585", "ssp126", doc_126$instance_id)
    )
    data.table::set(
        doc_126,
        j = "master_id",
        value = sub("ssp585", "ssp126", doc_126$master_id)
    )
    data.table::set(doc_126, j = "title", value = basename(nc_126))
    data.table::set(
        doc_126,
        j = "url",
        value = list(c(
            sprintf("%s|application/netcdf|OPENDAP", nc_126),
            sprintf("%s|application/netcdf|HTTPServer", nc_126)
        ))
    )
    docs_2sc <- data.table::rbindlist(
        list(fix$docs, doc_126),
        use.names = TRUE,
        fill = TRUE
    )
    shift_test__mock_collect(docs_2sc)
    tr <- daily_transform("epwshiftr", variables = "temperature")
    clim_2sc <- shift_cmip6(
        model = fix$climate@model,
        scenarios = c("ssp126", "ssp585"),
        member = fix$climate@member,
        grid = fix$climate@grid,
        frequency = fix$climate@frequency,
        table = fix$climate@table,
        activity = fix$climate@activity,
        index_nodes = fix$climate@index_nodes
    )

    expect_true(file.rename(nc_126, nc_126_bak))
    partial_batch <- suppressWarnings(shift_epw_future(
        sites = fix$site,
        climate = clim_2sc,
        periods = list(`2060s` = 2060L),
        transform = tr,
        reference = shift_reference(2019L),
        dir = file.path(tmp, "partial-out"),
        store = file.path(tmp, "partial-store"),
        control = shift_control(strict = FALSE, allow_partial = TRUE),
        ui = shift_ui("none")
    ))
    expect_identical(shift_status(partial_batch), "partial")
    expect_equal(nrow(shift_outputs(partial_batch, refresh = FALSE)), 1L)

    # Remove historical NetCDF so resume only succeeds by reusing intact prior
    # extracts while still retrying the newly restored ssp126 extraction plan.
    expect_true(file.rename(nc_126_bak, nc_126))
    unlink(fix$nc_hist)
    completed_batch <- suppressWarnings(shift_resume(
        partial_batch,
        ui = shift_ui("none")
    ))
    expect_identical(shift_status(completed_batch), "completed")
    expect_equal(nrow(shift_outputs(completed_batch, refresh = FALSE)), 2L)

    # Relative non-existent dir canonicalizes at creation so changing working
    # directories never drops persisted outputs or creates duplicate deliveries.
    wd1 <- file.path(tmp, "wd1")
    wd2 <- file.path(tmp, "wd2")
    dir.create(wd1)
    dir.create(wd2)
    rel_store <- file.path(tmp, "rel-store")
    rel_child <- withr::with_dir(wd1, {
        b_rel <- suppressWarnings(shift_epw_future(
            sites = fix$site,
            climate = fix$climate,
            periods = list(`2060s` = 2060L),
            transform = tr,
            reference = shift_reference(2019L),
            dir = "rel-nonexistent-out",
            store = rel_store,
            control = shift_control(strict = FALSE),
            ui = shift_ui("none")
        ))
        b_rel@meta$children[[1L]]
    })
    withr::with_dir(wd2, {
        reopened_rel <- shift_get(rel_child)
        expect_equal(nrow(shift_outputs(reopened_rel, refresh = FALSE)), 1L)
        suppressWarnings(shift_resume(reopened_rel, ui = shift_ui("none")))
        expect_false(dir.exists(file.path(wd2, "rel-nonexistent-out")))
    })
})

test_that("subset_blocks-backed future_epw repairs deleted EPWs offline from saved extracts", {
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
    shared_store <- file.path(tmp, "shared-store")
    out_dir <- file.path(tmp, "out")

    # Acquire extracts into shared_store subset_blocks first (Stage 2), then run
    # future_epw backed by subset_blocks, remove shared extracts/NetCDFs, and
    # verify shift_resume() recovers offline from child saved extracts.
    gcm <- suppressWarnings(shift_extract(
        fix$climate,
        sites = shift_site(id = "sgp", lon = 103.98, lat = 1.37),
        years = list(historical = 2019L, ssp585 = 2060L),
        variables = "tas",
        extraction_method = "bilinear",
        acquisition = "http",
        store = shared_store,
        ui = shift_ui("none")
    ))
    expect_identical(shift_status(gcm), "extracted")

    batch <- suppressWarnings(shift_epw_future(
        sites = fix$site,
        climate = fix$climate,
        periods = list(`2060s` = 2060L),
        transform = tr,
        reference = shift_reference(2019L),
        dir = out_dir,
        store = shared_store,
        control = shift_control(strict = FALSE),
        ui = shift_ui("none")
    ))
    outputs <- shift_outputs(batch, refresh = FALSE)
    expect_true(file.exists(outputs$export_path))

    unlink(outputs$export_path)
    unlink(c(fix$nc_future, fix$nc_hist))
    local({
        withr::local_options(list(epwshiftr.dir_cache = tempfile()))
        testthat::local_mocked_bindings(
            query__collect = function(...) {
                stop("Unexpected remote catalog call")
            },
            opendap__fetch = function(...) {
                stop("Unexpected remote OPeNDAP call")
            },
            subset_adapter__child_extract = function(...) {
                stop(
                    "Unexpected subset_store lookup when child extracts are complete"
                )
            },
            .package = "epwshiftr"
        )
        rebuilt <- suppressWarnings(shift_resume(batch, ui = shift_ui("none")))
        expect_identical(shift_status(rebuilt), "completed")
        expect_identical(
            checksum_file(outputs$export_path),
            outputs$export_sha256
        )
    })
})

test_that("shift_run__reset_invalid_extract_plans propagates validation errors and protects zero-copy imports", {
    skip_on_cran()
    tmp <- withr::local_tempdir()

    # 1. Validation error must propagate and leave intact extracts untouched.
    st_err <- EsgStore$new(file.path(tmp, "store-val-err"))
    on.exit(try(st_err$close(), silent = TRUE), add = TRUE)
    pq_ok <- file.path(st_err$path, "extracts", "ok.parquet")
    dir.create(dirname(pq_ok), recursive = TRUE, showWarnings = FALSE)
    writeBin(as.raw(1:16), pq_ok)
    aid_ok <- st_err$register_artifact("extract", pq_ok)
    store__replace_rows(
        st_err,
        "extraction_plan",
        data.frame(
            plan_id = "plan-ok",
            status = "done",
            updated_at = state__now_utc(),
            stringsAsFactors = FALSE
        ),
        "plan_id"
    )
    store__replace_rows(
        st_err,
        "extraction_result",
        data.frame(
            result_id = "res-ok",
            plan_id = "plan-ok",
            file_key = "fk-ok",
            query_id = "q-ok",
            artifact_id = aid_ok,
            output_path = store_rel_path(pq_ok, root = st_err$path),
            year = 2060L,
            row_count = 10L,
            storage_state = "internal",
            stringsAsFactors = FALSE
        ),
        "result_id"
    )
    store__replace_rows(
        st_err,
        "shift_run",
        data.frame(
            run_id = "run-val-err",
            task = "future_epw",
            status = "completed",
            plan_ids_json = jsonlite::toJSON("plan-ok", auto_unbox = FALSE),
            stringsAsFactors = FALSE
        ),
        "run_id"
    )
    testthat::with_mocked_bindings(
        store_catalog__validate = function(...) {
            stop("simulated disk I/O error")
        },
        .package = "epwshiftr",
        expect_error(
            shift_run__reset_invalid_extract_plans(st_err, "run-val-err"),
            "simulated disk I/O error"
        )
    )
    expect_true(file.exists(pq_ok))
    expect_identical(
        nrow(store_catalog__read_in(
            store__conn(st_err),
            "extraction_result",
            "plan_id",
            "plan-ok"
        )),
        1L
    )
    st_err$close()

    # 2. Invalidated zero-copy imported extract detaches metadata without
    #    unlinking the external worker store file.
    st_recv <- EsgStore$new(file.path(tmp, "store-recv"))
    on.exit(try(st_recv$close(), silent = TRUE), add = TRUE)
    st_worker <- EsgStore$new(file.path(st_recv$path, "child-worker"))
    on.exit(try(st_worker$close(), silent = TRUE), add = TRUE)
    pq_ext <- file.path(st_worker$path, "extracts", "worker.parquet")
    dir.create(dirname(pq_ext), recursive = TRUE, showWarnings = FALSE)
    writeBin(as.raw(1:20), pq_ext)
    aid_imp <- st_recv$register_artifact(
        "extract",
        pq_ext,
        metadata = list(
            extraction_receipt_sha256 = "abc123",
            original_artifact_id = "orig-1"
        )
    )
    store__replace_rows(
        st_recv,
        "extraction_plan",
        data.frame(
            plan_id = "plan-imp",
            status = "done",
            updated_at = state__now_utc(),
            stringsAsFactors = FALSE
        ),
        "plan_id"
    )
    store__replace_rows(
        st_recv,
        "extraction_result",
        data.frame(
            result_id = "res-imp",
            plan_id = "plan-imp",
            file_key = "fk-imp",
            query_id = "q-imp",
            artifact_id = aid_imp,
            output_path = pq_ext,
            year = 2060L,
            row_count = 10L,
            storage_state = "internal",
            stringsAsFactors = FALSE
        ),
        "result_id"
    )
    store__replace_rows(
        st_recv,
        "shift_run",
        data.frame(
            run_id = "run-recv",
            task = "future_epw",
            status = "completed",
            plan_ids_json = jsonlite::toJSON("plan-imp", auto_unbox = FALSE),
            stringsAsFactors = FALSE
        ),
        "run_id"
    )
    # Tamper worker file so receiver validation marks plan-imp bad.
    writeBin(as.raw(21:40), pq_ext)
    reset_ids <- shift_run__reset_invalid_extract_plans(st_recv, "run-recv")
    expect_identical(reset_ids, "plan-imp")
    expect_true(file.exists(pq_ext))
    expect_identical(
        nrow(store_catalog__read_in(
            store__conn(st_recv),
            "extraction_result",
            "plan_id",
            "plan-imp"
        )),
        0L
    )
})

# vim: fdm=marker :
