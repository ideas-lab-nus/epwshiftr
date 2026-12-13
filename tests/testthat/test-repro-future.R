test_that("repro-core helpers enforce JSON shapes, relative paths, QA mapping, and secret detection", {
    expect_identical(repro__json_array(NULL), list())
    expect_identical(repro__json_array(character()), list())
    expect_identical(repro__json_array("a"), list("a"))
    expect_identical(repro__json_array(c(a = 1L, b = 2L)), list(1L, 2L))
    expect_identical(repro__json_object(NULL), repro_test__empty_obj())
    expect_identical(repro__json_object(c(a = 1L)), list(a = 1L))

    h1 <- repro__canonical_sha256(list(b = 2L, a = list(y = "x", x = 1L)))
    h2 <- repro__canonical_sha256(list(a = list(x = 1L, y = "x"), b = 2L))
    expect_match(h1, "^[0-9a-f]{64}$")
    expect_identical(h1, h2)

    expect_identical(
        repro__iso_utc(as.POSIXct("2026-12-09 12:34:56", tz = "UTC")),
        "2026-12-09T12:34:56Z"
    )
    expect_identical(
        repro__iso_utc("2026-12-09T12:34:56Z"),
        "2026-12-09T12:34:56Z"
    )
    expect_null(repro__iso_utc(NULL))

    env <- repro__environment()
    expect_identical(
        env$epwshiftr_version,
        as.character(utils::packageVersion("epwshiftr"))
    )
    expect_true(all(
        c(
            "collapse",
            "RNetCDF",
            "duckdb",
            "data.table",
            "S7",
            "jsonlite",
            "checkmate",
            "curl",
            "mirai"
        ) %in%
            names(env$dependencies)
    ))
    expect_identical(
        repro__environment(as.character(jsonlite::toJSON(
            env,
            auto_unbox = TRUE,
            null = "null"
        ))),
        env
    )

    tmp <- withr::local_tempdir()
    sub_epw <- file.path(tmp, "sub", "city.epw")
    dir.create(dirname(sub_epw), recursive = TRUE)
    writeLines("x", sub_epw)
    expect_identical(
        repro__rel_path_hint(sub_epw, base_dir = tmp),
        "sub/city.epw"
    )
    expect_identical(
        repro__rel_path_hint("/abs/outside/city.epw", base_dir = tmp),
        "city.epw"
    )
    expect_identical(
        repro__rel_path_hint(
            "outputs/future-epw/2050/city.epw",
            base_dir = tmp
        ),
        "outputs/future-epw/2050/city.epw"
    )
    expect_identical(
        repro__rel_path_hint("../outside/city.epw", base_dir = tmp),
        "city.epw"
    )
    expect_identical(
        repro__rel_path_hint("C:\\Users\\demo\\city.epw"),
        "city.epw"
    )
    expect_identical(
        repro__rel_path_hint("\\\\server\\share\\city.epw"),
        "city.epw"
    )
    expect_null(repro__rel_path_hint(NA_character_))
    expect_null(repro__rel_path_hint(""))

    expect_identical(
        repro__qa_to_lock("ok", readback_verified = TRUE)$status,
        "pass"
    )
    expect_identical(
        repro__qa_to_lock(
            "warning",
            readback_verified = TRUE,
            warning_count = 2L
        )$status,
        "warn"
    )
    expect_identical(
        repro__qa_to_lock("ok", readback_verified = FALSE)$status,
        "fail"
    )

    expect_true(repro__assert_no_secrets(list(
        file_key = "fk_1",
        source_key = "sk_1",
        tracking_id = "hdl:21.14100/12345678-1234-1234-1234-123456789abc",
        access_candidates = list(list(
            protocol = "opendap",
            url = "https://esgf.example.org/thredds/dodsC/a.nc"
        ))
    )))
    expect_error(
        repro__assert_no_secrets(list(cds_key = "safe-looking")),
        "credential or secret"
    )
    expect_error(
        repro__assert_no_secrets(list(
            note = "12345:12345678-1234-1234-1234-123456789abc"
        )),
        "cds_uid_uuid"
    )
    expect_error(
        repro__assert_no_secrets(list(header = "Bearer supersecrettoken12345")),
        "bearer_header"
    )
    expect_error(
        repro__assert_no_secrets(list(
            url = "https://user:pass123@esgf.example.org/file.nc"
        )),
        "url_credentials"
    )

    json_path <- file.path(tmp, "sample.json")
    repro__write_json_atomic(list(a = 1L), json_path, overwrite = FALSE)
    expect_true(file.exists(json_path))
    expect_error(
        repro__write_json_atomic(list(a = 2L), json_path, overwrite = FALSE),
        "already exists"
    )
    repro__write_json_atomic(list(a = 2L), json_path, overwrite = TRUE)
    expect_identical(jsonlite::fromJSON(json_path)$a, 2L)
})

test_that("ShiftPlan, standalone ShiftRun, saved run ID, and ShiftOutputs export schema-valid Spec and Lock", {
    skip_on_cran()
    local_test_cache()

    tmp <- withr::local_tempdir()
    fix <- repro_test__future_fixture(
        tmp,
        site_id = "sgp_city",
        label = "Singapore"
    )
    shift_test__mock_collect_filtered(fix$docs, new.env(parent = emptyenv()))

    store_path <- file.path(tmp, "store-run")
    export_dir <- file.path(tmp, "export-run")
    plan <- repro_test__future_plan(
        fix,
        store = store_path,
        export_dir = export_dir,
        control = shift_control(strict = FALSE, extraction_method = "bilinear")
    )

    ext_refs <- list(list(
        id = "obs-registry-2026",
        kind = "station_archive",
        title = "Observed station metadata",
        version = "1.0"
    ))
    plan_spec <- shift_spec(plan, external_references = ext_refs)
    expect_s3_class(plan_spec, "shift_spec")
    expect_identical(plan_spec$pipeline, "future_epw")
    expect_identical(plan_spec$sites[[1L]]$id, "sgp_city")
    expect_identical(plan_spec$sites[[1L]]$epw_hint, "SGP_Singapore.epw")
    expect_identical(plan_spec$sites[[1L]]$epw_sha256, fix$base_sha)
    expect_identical(plan_spec$control$extraction_method, "bilinear")
    expect_length(plan_spec$external_references, 1L)
    spec_out <- capture.output(print(plan_spec, width = 80L))
    expect_true(any(grepl("Workflow Spec \\[future_epw\\]", spec_out)))
    expect_true(any(grepl(
        "External refs: 1 \\(obs-registry-2026\\)",
        spec_out
    )))
    spec_verbose <- capture.output(
        print(plan_spec, width = 100L, verbose = TRUE)
    )
    expect_true(any(grepl(
        repro__canonical_sha256(plan_spec),
        spec_verbose,
        fixed = TRUE
    )))
    expect_error(shift_lock(plan), "ShiftPlan")

    run <- suppressWarnings(shift_run(plan, ui = shift_ui("none")))
    expect_identical(shift_status(run, refresh = FALSE), "completed")

    st <- EsgStore$new(store_path, create = FALSE)
    on.exit(try(st$close(), silent = TRUE), add = TRUE)
    ep_tbl <- store__read_table(st, "extraction_plan")
    sr_tbl <- shift_run_store__read_run(st, run@ids$run_id)
    expect_true(
        "calendar" %in%
            names(ep_tbl) &&
            any(!is.na(ep_tbl$calendar) & nzchar(ep_tbl$calendar))
    )
    expect_true(
        "environment_json" %in%
            names(sr_tbl) &&
            !is.na(sr_tbl$environment_json[[1L]]) &&
            nzchar(sr_tbl$environment_json[[1L]])
    )
    st$close()

    spec_file <- file.path(export_dir, "spec.json")
    lock_file <- file.path(export_dir, "lock.json")
    lock <- shift_lock(
        run,
        path = lock_file,
        spec_path = spec_file,
        external_references = ext_refs,
        overwrite = TRUE
    )
    expect_s3_class(lock, "shift_lock")
    lock_out <- capture.output(print(lock, n = 1L, width = 80L))
    expect_true(any(grepl("Workflow Lock \\[future_epw\\]", lock_out)))
    expect_true(any(grepl("Baselines \\(1\\)", lock_out)))
    expect_true(any(grepl("CMIP6 Files", lock_out)))
    expect_true(any(grepl("Outputs \\(1\\)", lock_out)))
    lock_verbose <- capture.output(print(lock, width = 100L, verbose = TRUE))
    expect_true(any(grepl(lock$spec_sha256, lock_verbose, fixed = TRUE)))
    expect_true(file.exists(spec_file) && file.exists(lock_file))

    reloaded_spec <- shift_spec(spec_file)
    reloaded_lock <- shift_lock(lock_file)
    expect_s3_class(reloaded_spec, "shift_spec")
    expect_s3_class(reloaded_lock, "shift_lock")
    expect_identical(reloaded_spec$pipeline, "future_epw")
    expect_identical(reloaded_lock$spec_sha256, lock$spec_sha256)
    expect_s3_class(shift_spec(reloaded_spec), "shift_spec")
    expect_s3_class(shift_lock(reloaded_lock), "shift_lock")

    parsed_spec <- jsonlite::fromJSON(spec_file, simplifyVector = FALSE)
    parsed_lock <- jsonlite::fromJSON(lock_file, simplifyVector = FALSE)
    expect_true(schema__validate_spec(parsed_spec, mode = "test"))
    expect_true(schema__validate_lock(parsed_lock, mode = "test"))
    expect_identical(
        parsed_lock$spec_sha256,
        repro__canonical_sha256(parsed_spec)
    )
    repro_test__assert_no_abs_paths(parsed_spec, "future_spec")
    repro_test__assert_no_abs_paths(parsed_lock, "future_lock")

    expect_length(parsed_lock$inputs$baseline_epws, 1L)
    b0 <- parsed_lock$inputs$baseline_epws[[1L]]
    expect_identical(b0$site_id, "sgp_city")
    expect_identical(b0$sha256, fix$base_sha)
    expect_true(b0$file_size > 0L && !is.null(b0$city) && nzchar(b0$city))
    expect_identical(b0$path_hint, "SGP_Singapore.epw")

    f_idx <- which(vapply(
        parsed_lock$inputs$cmip6_files,
        function(x) identical(x$experiment_id, "ssp585"),
        logical(1L)
    ))
    expect_true(length(f_idx) >= 1L)
    f0 <- parsed_lock$inputs$cmip6_files[[f_idx[[1L]]]]
    expect_identical(f0$variable_id, "tas")
    expect_identical(f0$version, "20200101")
    expect_identical(f0$tracking_id, "hdl:21.14100/repro-tas-2060")
    expect_identical(f0$checksum, repro__sha256_file(fix$nc_future[[1L]]))
    expect_identical(f0$checksum_type, "SHA256")
    expect_true(!is.null(f0$native_calendar) && nzchar(f0$native_calendar))
    expect_true(length(f0$access_candidates) >= 1L && !is.null(f0$used_replica))

    ver <- shift_verify(lock_file)
    expect_true(isTRUE(attr(ver, "all_valid")) && all(ver$status == "ok"))

    nb0 <- parsed_lock$inputs$spatial_neighborhoods[[1L]]
    expect_identical(nb0$site_id, "sgp_city")
    expect_identical(nb0$extraction_method, "bilinear")
    expect_true(
        length(nb0$corners) >= 1L &&
            !is.null(nb0$native_calendar) &&
            nzchar(nb0$native_calendar)
    )

    tr0 <- parsed_lock$resolved_execution$transforms[[1L]]
    expect_true(
        nzchar(tr0$name) &&
            nzchar(tr0$backend) &&
            !is.null(tr0$recipe_version) &&
            is.list(tr0$options)
    )

    expect_length(parsed_lock$outputs, 1L)
    o0 <- parsed_lock$outputs[[1L]]
    expect_identical(o0$pipeline, "future_epw")
    expect_identical(o0$artifact_type, "epw")
    expect_identical(o0$baseline_epw_sha256, fix$base_sha)
    expect_identical(o0$acquisition_status, "complete")
    expect_true(
        o0$usability_status %in%
            c("usable", "usable_with_warnings") &&
            isTRUE(o0$qa$readback_verified)
    )
    expect_true(file.exists(file.path(export_dir, o0$path_hint)))

    norm_tmp <- normalizePath(tmp, winslash = "/", mustWork = FALSE)
    expect_false(grepl(
        norm_tmp,
        paste(readLines(spec_file, warn = FALSE), collapse = "\n"),
        fixed = TRUE
    ))
    expect_false(grepl(
        norm_tmp,
        paste(readLines(lock_file, warn = FALSE), collapse = "\n"),
        fixed = TRUE
    ))

    expect_error(
        shift_lock(
            run,
            path = file.path(export_dir, "bad-lock.json"),
            external_references = list(list(
                id = "bad",
                kind = "cds",
                description = "12345:12345678-1234-1234-1234-123456789abc"
            ))
        ),
        "credential or secret"
    )
    expect_false(file.exists(file.path(export_dir, "bad-lock.json")))

    lock_by_id <- shift_lock(
        run@ids$run_id,
        store = store_path,
        external_references = ext_refs
    )
    expect_identical(lock_by_id$spec_sha256, lock$spec_sha256)
    expect_identical(
        lock_by_id$outputs[[1L]]$product_id,
        lock$outputs[[1L]]$product_id
    )

    # ShiftOutputs export from staged workflow with sibling replica cataloged
    # via public EsgStore$add_files() (zero raw SQL table writes).
    primary_doc <- repro_test__cmip6_file_docs(
        fix$nc_future[[1L]],
        year = 2060L,
        data_node = "node-a.example.org"
    )
    replica_doc <- repro_test__cmip6_file_docs(
        fix$nc_future[[1L]],
        year = 2060L,
        data_node = "node-b.example.org",
        replica = TRUE,
        opendap_url = "https://node-b.example.org/thredds/dodsC/cmip6/tas_2060.nc",
        download_url = "https://node-b.example.org/thredds/fileServer/cmip6/tas_2060.nc",
        master_suffix = ".replica-b"
    )
    shift_test__mock_collect(primary_doc, new.env(parent = emptyenv()))

    staged_store <- file.path(tmp, "store-staged")
    staged_files <- shift_collect(
        shift_request(
            project = "CMIP6",
            scenarios = "ssp585",
            variables = "tas",
            frequency = "day"
        ),
        store = staged_store,
        ui = shift_ui("none")
    )
    st_rep <- EsgStore$new(staged_store, create = FALSE)
    on.exit(try(st_rep$close(), silent = TRUE), add = TRUE)
    st_rep$add_files(esgf_test__file_result(replica_doc))
    st_rep$close()

    staged_clim <- shift_extract(
        staged_files,
        sites = shift_site(
            id = "sgp_staged",
            lon = 103.98,
            lat = 1.37,
            label = "sgp_staged",
            epw = fix$base_epw
        ),
        periods = epw_morph_periods(`2060s` = 2060L),
        time = c("2060-01-01T00:00:00Z", "2060-12-31T23:59:59Z"),
        extraction_method = "nearest",
        ui = shift_ui("none")
    )
    staged_morphed <- suppressWarnings(shift_morph(
        staged_clim,
        transform = daily_transform("epwshiftr", variables = "temperature"),
        reference = staged_clim,
        strict = FALSE,
        ui = shift_ui("none")
    ))
    staged_epws <- shift_write(
        staged_morphed,
        dir = "outputs/future-epw",
        export_dir = file.path(tmp, "export-staged"),
        ui = shift_ui("none")
    )
    staged_lock <- shift_lock(staged_epws)
    expect_s3_class(staged_lock, "shift_lock")
    expect_true(schema__validate_lock(unclass(staged_lock), mode = "test"))
    expect_length(staged_lock$outputs, 1L)
    expect_length(staged_lock$inputs$cmip6_files, 1L)
    expect_true(
        length(staged_lock$inputs$cmip6_files[[1L]]$access_candidates) >= 3L
    )
    cand_nodes <- vapply(
        staged_lock$inputs$cmip6_files[[1L]]$access_candidates,
        function(x) state__coalesce(x$data_node, ""),
        character(1L)
    )
    expect_true("node-b.example.org" %in% cand_nodes)
    expect_identical(
        staged_lock$inputs$cmip6_files[[1L]]$used_replica$protocol,
        "local"
    )
})

test_that("write_lock = TRUE reuses completed ShiftRun without changing spec_hash and emits spec/lock", {
    skip_on_cran()
    local_test_cache()

    tmp <- withr::local_tempdir()
    fix <- repro_test__future_fixture(tmp)
    shift_test__mock_collect_filtered(fix$docs, new.env(parent = emptyenv()))

    store_path <- file.path(tmp, "store-reuse")
    export_dir <- file.path(tmp, "export-reuse")
    plan_no_lock <- repro_test__future_plan(
        fix,
        store_path,
        export_dir,
        control = shift_control(strict = FALSE, write_lock = FALSE)
    )
    plan_with_lock <- repro_test__future_plan(
        fix,
        store_path,
        export_dir,
        control = shift_control(strict = FALSE, write_lock = TRUE)
    )

    expect_identical(
        state__hash(shift_persist__spec_json(shift_persist__plan_spec(
            plan_no_lock
        ))),
        state__hash(shift_persist__spec_json(shift_persist__plan_spec(
            plan_with_lock
        )))
    )
    run1 <- suppressWarnings(shift_run(plan_no_lock, ui = shift_ui("none")))
    expect_false(
        file.exists(file.path(export_dir, "lock.json")) ||
            file.exists(file.path(export_dir, "spec.json"))
    )

    run2 <- suppressWarnings(shift_run(plan_with_lock, ui = shift_ui("none")))
    expect_identical(run2@ids$run_id, run1@ids$run_id)
    expect_true(
        file.exists(file.path(export_dir, "spec.json")) &&
            file.exists(file.path(export_dir, "lock.json"))
    )
    expect_true(schema__validate_lock(
        jsonlite::fromJSON(
            file.path(export_dir, "lock.json"),
            simplifyVector = FALSE
        ),
        mode = "test"
    ))
})

test_that("cross-directory runs produce deterministic spec_sha256 and product_id", {
    skip_on_cran()
    local_test_cache()

    tmp <- withr::local_tempdir()
    fix <- repro_test__future_fixture(tmp)
    shift_test__mock_collect_filtered(fix$docs, new.env(parent = emptyenv()))

    make_run <- function(tag) {
        epw_p <- file.path(tmp, paste0("dir-", tag), "baseline.epw")
        dir.create(dirname(epw_p), recursive = TRUE)
        file.copy(get_cache_epw(), epw_p, overwrite = TRUE)
        plan <- repro_test__future_plan(
            fix,
            store = file.path(tmp, paste0("store-", tag)),
            export_dir = file.path(tmp, paste0("out-", tag)),
            site = shift_site(
                id = "sgp_det",
                lon = 103.98,
                lat = 1.37,
                epw = epw_p
            )
        )
        suppressWarnings(shift_run(plan, ui = shift_ui("none")))
    }
    lock_a <- shift_lock(make_run("a"))
    lock_b <- shift_lock(make_run("b"))
    expect_identical(lock_a$spec_sha256, lock_b$spec_sha256)
    expect_identical(
        lock_a$outputs[[1L]]$product_id,
        lock_b$outputs[[1L]]$product_id
    )
    expect_identical(lock_a$outputs[[1L]]$sha256, lock_b$outputs[[1L]]$sha256)
})

test_that("ShiftBatch with built-in aggregate exports unified product_id-keyed selection matching standalone aggregate_epw", {
    skip_on_cran()
    local_test_cache()

    tmp <- withr::local_tempdir()
    withr::local_options(
        epwshiftr.workers.cmip6 = 1L,
        epwshiftr.workers = 1L,
        epwshiftr.dir_cache = file.path(tmp, "cache")
    )
    fix <- repro_test__future_fixture(
        tmp,
        future_years = 2050:2051,
        hist_year = 2019L,
        site_id = "sgp_batch"
    )
    shift_test__mock_collect_filtered(fix$docs, new.env(parent = emptyenv()))
    test_local_dependencies(list(
        availability = test_cmip6_availability,
        shift_resolve__cmip6_period_coverage = test_cmip6_period_coverage
    ))

    tr <- daily_transform("epwshiftr", variables = "temperature")
    agg_spec <- epw_aggregate("tmy")

    dry_batch <- shift_epw_future(
        sites = fix$site,
        climate = fix$climate,
        periods = 2050:2051,
        transform = tr,
        reference = shift_reference(2019L),
        dir = file.path(tmp, "out-dry"),
        store = file.path(tmp, "store-dry"),
        control = shift_control(strict = FALSE, dry_run = TRUE),
        aggregate = agg_spec,
        ui = shift_ui("none")
    )
    expect_identical(shift_spec(dry_batch)$aggregate$method, "tmy")
    expect_error(shift_lock(dry_batch), "dry-run")

    # Populate shared subset_blocks via public shift_extract() so shift_epw_future()
    # runs synchronously offline without mocking source__apply().
    out_root <- file.path(tmp, "out-batch")
    store_root <- file.path(tmp, "store-batch")
    shift_extract(
        fix$climate,
        sites = shift_site(id = "sgp_batch", lon = 103.98, lat = 1.37),
        years = list(historical = 2019L, ssp585 = 2050:2051),
        variables = "tas",
        extraction_method = "bilinear",
        acquisition = "http",
        store = store_root,
        ui = shift_ui("none")
    )
    run_batch <- function(write_lock) {
        suppressWarnings(shift_epw_future(
            sites = fix$site,
            climate = fix$climate,
            periods = 2050:2051,
            transform = tr,
            reference = shift_reference(2019L),
            dir = out_root,
            store = store_root,
            control = shift_control(strict = FALSE, write_lock = write_lock),
            aggregate = agg_spec,
            ui = shift_ui("none")
        ))
    }
    batch1 <- run_batch(FALSE)
    expect_identical(shift_status(batch1, refresh = FALSE), "completed")
    expect_false(file.exists(file.path(out_root, "lock.json")))

    batch2 <- run_batch(TRUE)
    expect_identical(batch2@ids$batch_id, batch1@ids$batch_id)
    expect_true(
        file.exists(file.path(out_root, "spec.json")) &&
            file.exists(file.path(out_root, "lock.json"))
    )

    parsed_spec <- jsonlite::fromJSON(
        file.path(out_root, "spec.json"),
        simplifyVector = FALSE
    )
    parsed_lock <- jsonlite::fromJSON(
        file.path(out_root, "lock.json"),
        simplifyVector = FALSE
    )
    expect_true(
        schema__validate_spec(parsed_spec, mode = "test") &&
            schema__validate_lock(parsed_lock, mode = "test")
    )
    expect_identical(parsed_spec$aggregate$method, "tmy")

    out_pipelines <- vapply(
        parsed_lock$outputs,
        `[[`,
        character(1L),
        "pipeline"
    )
    expect_true(all(c("future_epw", "aggregate_epw") %in% out_pipelines))

    # Wave A (#64/#68): unified product_id-keyed selection shape
    agg_pid <- parsed_lock$outputs[[which(out_pipelines == "aggregate_epw")[[
        1L
    ]]]]$product_id
    agg_exec <- parsed_lock$resolved_execution$aggregate
    expect_identical(agg_exec$method, "tmy")
    expect_identical(names(agg_exec$selected_years), agg_pid)
    expect_identical(names(agg_exec$selected_years[[agg_pid]]), month.abb)
    expect_true(all(unlist(agg_exec$selected_years[[agg_pid]]) %in% 2050:2051))
    expect_identical(names(agg_exec$selected_months), agg_pid)
    expect_length(agg_exec$selected_months[[agg_pid]], 12L)
    expect_identical(
        vapply(agg_exec$selected_months[[agg_pid]], `[[`, integer(1L), "month"),
        seq_len(12L)
    )

    # Structural equivalence with standalone shift_epw_aggregate() on same annual EPWs
    fut_outs <- parsed_lock$outputs[out_pipelines == "future_epw"]
    standalone_tbl <- data.frame(
        site = rep("sgp_batch", length(fut_outs)),
        year = vapply(
            fut_outs,
            function(o) as.integer(o$dimensions$period),
            integer(1L)
        ),
        epw = vapply(
            fut_outs,
            function(o) file.path(out_root, o$path_hint),
            character(1L)
        ),
        stringsAsFactors = FALSE
    )
    standalone_lock <- shift_lock(suppressWarnings(shift_epw_aggregate(
        standalone_tbl,
        method = agg_spec,
        dir = file.path(tmp, "out-standalone-agg")
    )))
    st_pid <- standalone_lock$outputs[[1L]]$product_id
    st_exec <- standalone_lock$resolved_execution$aggregate
    expect_identical(names(st_exec$selected_years), st_pid)
    expect_identical(names(st_exec$selected_months), st_pid)
    expect_identical(
        names(st_exec$selected_years[[st_pid]]),
        names(agg_exec$selected_years[[agg_pid]])
    )
    expect_identical(
        unname(unlist(st_exec$selected_years[[st_pid]])),
        unname(unlist(agg_exec$selected_years[[agg_pid]]))
    )
    expect_identical(
        length(st_exec$selected_months[[st_pid]]),
        length(agg_exec$selected_months[[agg_pid]])
    )
    expect_identical(
        names(st_exec$selected_months[[st_pid]][[1L]]),
        names(agg_exec$selected_months[[agg_pid]][[1L]])
    )

    for (o in parsed_lock$outputs) {
        expect_true(file.exists(file.path(out_root, o$path_hint)))
    }
    ver_batch <- shift_verify(file.path(out_root, "lock.json"))
    expect_true(
        isTRUE(attr(ver_batch, "all_valid")) && all(ver_batch$status == "ok")
    )

    batch_reloaded <- shift_get(batch2@ids$batch_id, store = store_root)
    expect_true(S7::S7_inherits(
        batch_reloaded@meta$aggregate_spec,
        EpwAggregateSpec
    ))
    expect_identical(
        shift_lock(batch2@ids$batch_id, store = store_root)$spec_sha256,
        parsed_lock$spec_sha256
    )
})

test_that("climate_aggregate() populates Spec/Lock cleanly without leaking internal sentinel keys", {
    skip_on_cran()
    local_test_cache()

    tmp <- withr::local_tempdir()
    fix <- repro_test__future_fixture(
        tmp,
        future_years = 2050:2051,
        hist_year = 2019L,
        site_id = "sgp_cagg"
    )
    shift_test__mock_collect_filtered(fix$docs, new.env(parent = emptyenv()))

    export_dir <- file.path(tmp, "export-cagg")
    plan <- repro_test__future_plan(
        fix,
        store = file.path(tmp, "store-cagg"),
        export_dir = export_dir,
        periods = list(`2050s` = 2050:2051),
        transform = daily_transform(
            "epwshiftr",
            variables = "temperature",
            climate_aggregate = climate_aggregate("quantile", probs = 0.75)
        ),
        control = shift_control(strict = FALSE, write_lock = TRUE)
    )

    plan_spec <- shift_spec(plan)
    expect_identical(plan_spec$control$climate_aggregate$method, "quantile")
    expect_equal(plan_spec$control$climate_aggregate$probs, 0.75)
    expect_false(
        ".__epwshiftr_climate_aggregate__" %in%
            names(plan_spec$transforms[[1L]]$options)
    )

    run <- suppressWarnings(shift_run(plan, ui = shift_ui("none")))
    expect_identical(shift_status(run, refresh = FALSE), "completed")

    spec_file <- file.path(export_dir, "spec.json")
    lock_file <- file.path(export_dir, "lock.json")
    expect_false(grepl(
        "__epwshiftr_",
        paste(readLines(spec_file, warn = FALSE), collapse = "\n"),
        fixed = TRUE
    ))
    expect_false(grepl(
        "__epwshiftr_",
        paste(readLines(lock_file, warn = FALSE), collapse = "\n"),
        fixed = TRUE
    ))

    parsed_spec <- jsonlite::fromJSON(spec_file, simplifyVector = FALSE)
    parsed_lock <- jsonlite::fromJSON(lock_file, simplifyVector = FALSE)
    expect_true(
        schema__validate_spec(parsed_spec, mode = "test") &&
            schema__validate_lock(parsed_lock, mode = "test")
    )
    expect_identical(parsed_spec$control$climate_aggregate$method, "quantile")
    expect_equal(parsed_spec$control$climate_aggregate$probs, 0.75)
    expect_identical(
        parsed_lock$resolved_execution$climate_aggregate$method,
        "quantile"
    )
    expect_equal(parsed_lock$resolved_execution$climate_aggregate$probs, 0.75)

    for (tr in parsed_spec$transforms) {
        expect_false(any(grepl(
            "__epwshiftr_",
            names(tr$options),
            fixed = TRUE
        )))
    }
    for (tr in parsed_lock$resolved_execution$transforms) {
        expect_false(any(grepl(
            "__epwshiftr_",
            names(tr$options),
            fixed = TRUE
        )))
    }

    ver <- shift_verify(lock_file)
    expect_true(isTRUE(attr(ver, "all_valid")) && all(ver$status == "ok"))
})

test_that("shift_run_store__normalize_run_rows does not mutate caller data.table in-place", {
    caller_dt <- data.table::data.table(
        run_id = "run_demo",
        status = "completed"
    )
    orig_cols <- data.table::copy(names(caller_dt))
    normalized <- shift_run_store__normalize_run_rows(caller_dt)
    expect_identical(names(caller_dt), orig_cols)
    expect_false(
        "environment_json" %in%
            names(caller_dt) ||
            "write_lock" %in% names(caller_dt)
    )
    expect_true(all(c("environment_json", "write_lock") %in% names(normalized)))
    expect_true(
        is.character(normalized$environment_json) &&
            is.na(normalized$environment_json[[1L]])
    )
    expect_true(
        is.logical(normalized$write_lock) && is.na(normalized$write_lock[[1L]])
    )

    empty_dt <- data.table::data.table()
    norm_empty <- shift_run_store__normalize_run_rows(empty_dt)
    expect_identical(ncol(empty_dt), 0L)
    expect_identical(nrow(norm_empty), 0L)
    expect_true(
        is.character(norm_empty$environment_json) &&
            is.logical(norm_empty$write_lock)
    )
})

test_that("future_epw via subset_blocks preserves replica access_candidates and used_replica with zero remote queries", {
    skip_on_cran()
    local_test_cache()

    tmp <- withr::local_tempdir()
    withr::local_options(
        epwshiftr.workers.cmip6 = 1L,
        epwshiftr.workers = 1L,
        epwshiftr.dir_cache = file.path(tmp, "cache")
    )
    fix <- repro_test__future_fixture(tmp, site_id = "Singapore-tmy")

    make_backup <- function(p, yr, exp_id) {
        repro_test__cmip6_file_docs(
            p,
            year = yr,
            experiment_id = exp_id,
            data_node = "node-b.example.org",
            replica = TRUE,
            opendap_url = paste0(
                "https://node-b.example.org/thredds/dodsC/cmip6/",
                basename(p)
            ),
            download_url = paste0(
                "https://node-b.example.org/thredds/fileServer/cmip6/",
                basename(p)
            )
        )
    }
    docs_with_replicas <- data.table::rbindlist(
        list(
            fix$docs,
            make_backup(fix$nc_future[[1L]], 2060L, "ssp585"),
            make_backup(fix$nc_hist, 2019L, "historical")
        ),
        use.names = TRUE,
        fill = TRUE
    )
    shift_test__mock_collect_filtered(
        docs_with_replicas,
        new.env(parent = emptyenv())
    )

    shared_store <- file.path(tmp, "shared-store")
    gcm <- shift_extract(
        fix$climate,
        sites = shift_site(id = "Singapore", lon = 103.98, lat = 1.37),
        years = list(historical = 2019L, ssp585 = 2060L),
        variables = "tas",
        extraction_method = "bilinear",
        acquisition = "http",
        store = shared_store,
        ui = shift_ui("none")
    )
    expect_identical(gcm@meta$storage, "subset_blocks")

    testthat::local_mocked_bindings(
        query__collect = function(...) {
            stop(
                "Remote ESGF query should not run when subset_blocks covers demand."
            )
        },
        .package = "epwshiftr"
    )
    out_dir <- file.path(tmp, "out-sub")
    batch_sub <- suppressWarnings(shift_epw_future(
        sites = fix$site,
        climate = fix$climate,
        periods = list(`2060s` = 2060L),
        transform = daily_transform("epwshiftr", variables = "temperature"),
        reference = shift_reference(2019L),
        dir = out_dir,
        store = shared_store,
        control = shift_control(
            strict = FALSE,
            extraction_method = "bilinear",
            write_lock = TRUE
        ),
        ui = shift_ui("none")
    ))
    expect_identical(shift_status(batch_sub, refresh = FALSE), "completed")
    parsed_lock <- jsonlite::fromJSON(
        file.path(out_dir, "lock.json"),
        simplifyVector = FALSE
    )
    expect_true(
        schema__validate_lock(parsed_lock, mode = "test") &&
            length(parsed_lock$inputs$cmip6_files) >= 2L
    )

    for (cf in parsed_lock$inputs$cmip6_files) {
        expect_false(is.null(cf$used_replica))
        expect_true(
            isTRUE(cf$used_replica$used) &&
                !is.null(cf$tracking_id) &&
                nzchar(cf$tracking_id) &&
                nzchar(cf$checksum)
        )
        cand_nodes <- vapply(
            cf$access_candidates,
            function(cnd) state__coalesce(cnd$data_node, ""),
            character(1L)
        )
        expect_true(
            "node-a.example.org" %in%
                cand_nodes &&
                "node-b.example.org" %in% cand_nodes
        )
        expect_false("subset_blocks" %in% cand_nodes)
    }
    repro_test__assert_no_abs_paths(parsed_lock, "subset_future_lock")
    expect_false(grepl(
        normalizePath(tmp, winslash = "/", mustWork = FALSE),
        paste(
            readLines(file.path(out_dir, "lock.json"), warn = FALSE),
            collapse = "\n"
        ),
        fixed = TRUE
    ))
})

test_that("future_epw with ERA5 calibration keeps ERA5 out of cmip6_files and reads real inputs$reanalysis", {
    skip_on_cran()
    local_test_cache()

    tmp <- withr::local_tempdir()
    withr::local_options(
        epwshiftr.workers.cmip6 = 1L,
        epwshiftr.workers = 1L,
        epwshiftr.dir_cache = file.path(tmp, "cache")
    )
    fix <- repro_test__future_fixture(
        tmp,
        future_years = 2060L,
        hist_year = 2019L,
        n_hist_years = 2L,
        site_id = "Singapore-tmy"
    )
    shift_test__mock_collect_filtered(fix$docs, new.env(parent = emptyenv()))
    test_local_dependencies(list(
        availability = test_cmip6_availability,
        shift_resolve__cmip6_period_coverage = test_cmip6_period_coverage
    ))

    shared_store <- file.path(tmp, "shared-era5-store")
    sgp_site <- shift_site(id = "Singapore", lon = 103.98, lat = 1.37)
    tyo_site <- shift_site(id = "Tokyo", lon = 139.77, lat = 35.68)
    times <- seq(
        as.POSIXct("2019-01-01 00:00:00", tz = "UTC"),
        as.POSIXct("2020-12-31 23:00:00", tz = "UTC"),
        by = "hour"
    )
    sgp_gs <- data.table::data.table(
        source_index = 1L:4L,
        role = c("sw", "se", "nw", "ne"),
        grid_lon = c(103.75, 104.0, 103.75, 104.0),
        grid_lat = c(1.25, 1.25, 1.5, 1.5),
        grid_dist_km = c(28.1, 13.5, 29.2, 14.8),
        weight = c(0.1, 0.4, 0.1, 0.4)
    )
    make_asset <- function(id, var, skey, sha, bytes) {
        data.frame(
            asset_id = id,
            product = "single_levels",
            access = "cds",
            variable_id = var,
            site_key = skey,
            year_start = 2019L,
            year_end = 2020L,
            request_hash = paste0("req_", id),
            path = sprintf("raw/era5/single_levels/cds/%s.nc", id),
            sha256 = sha,
            bytes = bytes,
            created_at = state__now_utc(),
            stringsAsFactors = FALSE
        )
    }
    ingest_synth <- function(
        site,
        var,
        units,
        base_val,
        glat,
        glon,
        gdist,
        sha,
        assets,
        gs = NULL
    ) {
        reanalysis_store__ingest_series(
            store = shared_store,
            site = site,
            variable_id = var,
            years = 2019:2020,
            field_data = data.table::data.table(
                utc_time = times,
                value = base_val + 2 * sin(seq_along(times) / 24),
                grid_lat = glat,
                grid_lon = glon,
                grid_dist_km = gdist
            ),
            units = units,
            product = "single_levels",
            access = "cds",
            extraction_method = "nearest",
            grid_sources = gs,
            asset_rows = assets,
            asset_sha256 = sha,
            overwrite = TRUE
        )
    }
    sha_sgp_tas <- repro_test__sha("1")
    sha_sgp_psl <- repro_test__sha("2")
    sha_tyo_tas <- repro_test__sha("3")
    sha_sgp_geo <- repro_test__sha("4")

    ingest_synth(
        sgp_site,
        "tas",
        "K",
        300.15,
        1.25,
        104.0,
        13.5,
        sha_sgp_tas,
        rbind(
            make_asset("ast_sgp_tas", "tas", "sgp", sha_sgp_tas, 1024),
            make_asset("ast_sgp_geo", "geopotential", "sgp", sha_sgp_geo, 512)
        ),
        sgp_gs
    )
    ingest_synth(
        sgp_site,
        "psl",
        "Pa",
        101325,
        1.25,
        104.0,
        13.5,
        sha_sgp_psl,
        make_asset("ast_sgp_psl", "psl", "sgp", sha_sgp_psl, 2048),
        sgp_gs
    )
    ingest_synth(
        tyo_site,
        "tas",
        "K",
        290.15,
        35.75,
        139.75,
        8.0,
        sha_tyo_tas,
        make_asset("ast_tyo_tas", "tas", "tyo", sha_tyo_tas, 4096)
    )
    repro_test__seed_geopotential(
        shared_store,
        lat = 1.25,
        lon = 104.0,
        elevation_m = 16.0,
        asset_sha256 = sha_sgp_geo,
        snap = FALSE
    )

    shift_extract(
        fix$climate,
        sites = sgp_site,
        years = list(historical = 2019:2020, ssp585 = 2060L),
        variables = "tas",
        extraction_method = "bilinear",
        acquisition = "http",
        store = shared_store,
        ui = shift_ui("none")
    )

    out_dir <- file.path(tmp, "out-era5-cal")
    batch_cal <- suppressWarnings(shift_epw_future(
        sites = fix$site,
        climate = fix$climate,
        periods = list(`2060s` = 2060L),
        transform = daily_transform("qm_morphing"),
        reference = shift_reference(2019:2020),
        calibration = shift_era5(2019:2020),
        dir = out_dir,
        store = shared_store,
        control = shift_control(strict = FALSE, write_lock = TRUE),
        ui = shift_ui("none")
    ))
    expect_identical(shift_status(batch_cal, refresh = FALSE), "completed")
    parsed_lock <- jsonlite::fromJSON(
        file.path(out_dir, "lock.json"),
        simplifyVector = FALSE
    )
    expect_true(
        schema__validate_lock(parsed_lock, mode = "test") &&
            length(parsed_lock$inputs$cmip6_files) >= 2L
    )

    cmip_sources <- vapply(
        parsed_lock$inputs$cmip6_files,
        function(x) state__coalesce(x$source_id, ""),
        character(1L)
    )
    cmip_exps <- vapply(
        parsed_lock$inputs$cmip6_files,
        function(x) state__coalesce(x$experiment_id, ""),
        character(1L)
    )
    expect_false(
        "ERA5" %in%
            toupper(cmip_sources) ||
            "observation" %in% tolower(cmip_exps)
    )
    expect_true(all(cmip_sources == "EC-Earth3"))
    nb_sources <- vapply(
        parsed_lock$inputs$spatial_neighborhoods,
        function(x) state__coalesce(x$source_key, ""),
        character(1L)
    )
    expect_false(any(grepl("^ERA5", nb_sources, ignore.case = TRUE)))

    re_in <- parsed_lock$inputs$reanalysis
    expect_false(is.null(re_in))
    expect_identical(re_in$product, "single_levels")
    expect_identical(re_in$access, "cds")
    expect_identical(re_in$elevation_source, "era5_geopotential")
    expect_equal(re_in$elevation_m, 16.0)
    expect_identical(re_in$geopotential_asset_sha256, sha_sgp_geo)
    expect_length(re_in$spatial$corners, 4L)
    expect_length(re_in$sites, 1L)
    expect_identical(re_in$sites[[1L]]$site_id, "Singapore")
    expect_false(is.null(re_in$sites[[1L]]$spatial))

    asset_shas <- vapply(re_in$assets, `[[`, character(1L), "sha256")
    expect_true(sha_sgp_tas %in% asset_shas && sha_sgp_geo %in% asset_shas)
    expect_false(sha_tyo_tas %in% asset_shas || sha_sgp_psl %in% asset_shas)
})

test_that("shift_control(write_lock = TRUE) emits spec/lock on shift_resume() and background completion without changing spec_hash", {
    skip_on_cran()
    local_test_cache()

    tmp <- withr::local_tempdir()
    fix <- repro_test__future_fixture(tmp)

    # 1. Resumed ShiftRun (shift_resume()) writes spec.json + lock.json
    store_res <- file.path(tmp, "store-resume")
    export_res <- file.path(tmp, "export-resume")
    plan_res_no_lock <- repro_test__future_plan(
        fix,
        store_res,
        export_res,
        control = shift_control(strict = FALSE, write_lock = FALSE)
    )
    plan_res <- repro_test__future_plan(
        fix,
        store_res,
        export_res,
        control = shift_control(strict = FALSE, write_lock = TRUE)
    )
    expect_identical(
        state__hash(shift_persist__spec_json(shift_persist__plan_spec(
            plan_res_no_lock
        ))),
        state__hash(shift_persist__spec_json(shift_persist__plan_spec(
            plan_res
        )))
    )

    testthat::with_mocked_bindings(
        query__collect = function(...) stop("transient catalog error"),
        .package = "epwshiftr",
        expect_error(
            shift_run(plan_res, ui = shift_ui("none")),
            class = "epwshiftr_shift_error"
        )
    )
    expect_false(file.exists(file.path(export_res, "lock.json")))
    st_res <- EsgStore$new(store_res, create = FALSE)
    on.exit(try(st_res$close(), silent = TRUE), add = TRUE)
    runs_tbl <- shift_run_store__runs(st_res)
    expect_identical(nrow(runs_tbl), 1L)
    expect_identical(runs_tbl$status[[1L]], "failed")
    expect_true(isTRUE(runs_tbl$write_lock[[1L]]))
    failed_id <- runs_tbl$run_id[[1L]]
    st_res$close()

    shift_test__mock_collect_filtered(fix$docs, new.env(parent = emptyenv()))
    resumed <- suppressWarnings(shift_resume(
        failed_id,
        store = store_res,
        ui = shift_ui("none")
    ))
    expect_identical(shift_status(resumed, refresh = FALSE), "completed")
    expect_true(
        file.exists(file.path(export_res, "spec.json")) &&
            file.exists(file.path(export_res, "lock.json"))
    )
    expect_true(schema__validate_lock(
        jsonlite::fromJSON(
            file.path(export_res, "lock.json"),
            simplifyVector = FALSE
        ),
        mode = "test"
    ))

    # 2. Background ShiftRun completion (shift_job__job_main()) writes spec/lock
    store_bg <- file.path(tmp, "store-bg")
    export_bg <- file.path(tmp, "export-bg")
    plan_bg <- repro_test__future_plan(
        fix,
        store_bg,
        export_bg,
        control = shift_control(strict = FALSE, write_lock = TRUE)
    )
    launched <- new.env(parent = emptyenv())
    test_local_dependencies(list(
        shift_job__launch_job = function(store_path, run_id, job_id, log_path) {
            launched$store_path <- store_path
            launched$run_id <- run_id
            launched$job_id <- job_id
            invisible(0L)
        }
    ))
    bg_handle <- shift_run(plan_bg, background = TRUE, ui = shift_ui("none"))
    expect_identical(shift_status(bg_handle, refresh = FALSE), "queued")
    expect_false(file.exists(file.path(export_bg, "lock.json")))

    suppressWarnings(shift_job__job_main(
        launched$store_path,
        launched$run_id,
        launched$job_id
    ))
    expect_true(
        file.exists(file.path(export_bg, "spec.json")) &&
            file.exists(file.path(export_bg, "lock.json"))
    )
    expect_true(schema__validate_lock(
        jsonlite::fromJSON(
            file.path(export_bg, "lock.json"),
            simplifyVector = FALSE
        ),
        mode = "test"
    ))
    expect_identical(
        shift_status(
            shift_get(launched$run_id, store = store_bg),
            refresh = FALSE
        ),
        "completed"
    )
})

test_that("multi_year QDM preserves export_path for all years across ShiftRun/ShiftBatch/reload/lock/verify and store-only outputs", {
    skip_on_cran()
    local_test_cache()

    tmp <- withr::local_tempdir("repro-multi-year-")
    withr::local_options(
        epwshiftr.workers.cmip6 = 1L,
        epwshiftr.workers = 1L,
        epwshiftr.dir_cache = file.path(tmp, "cache")
    )
    fix <- repro_test__future_fixture(
        tmp,
        future_years = 2050:2052,
        hist_year = 2018L,
        n_hist_years = 2L,
        site_id = "sgp_my",
        frequency = "day"
    )
    shift_test__mock_collect_filtered(fix$docs, new.env(parent = emptyenv()))
    test_local_dependencies(list(
        availability = test_cmip6_availability,
        shift_resolve__cmip6_period_coverage = test_cmip6_period_coverage
    ))
    store_root <- file.path(tmp, "store")
    out_root <- file.path(tmp, "out-multi-year")

    tr <- daily_transform("qdm", output = "multi_year")
    sgp_site <- shift_site(id = "sgp_my", lon = 103.98, lat = 1.37)
    cal_times <- seq(
        as.POSIXct("2018-01-01 00:00:00", tz = "UTC"),
        as.POSIXct("2019-12-31 23:00:00", tz = "UTC"),
        by = "1 hour"
    )
    reanalysis_store__ingest_series(
        store = store_root,
        site = sgp_site,
        variable_id = "tas",
        years = 2018:2019,
        field_data = data.table::data.table(
            utc_time = cal_times,
            value = 300.15 + 2 * sin(seq_along(cal_times) / 24),
            grid_lat = 1.25,
            grid_lon = 104.0,
            grid_dist_km = 13.5
        ),
        units = "K",
        product = "single_levels",
        access = "cds",
        extraction_method = "bilinear",
        asset_sha256 = repro_test__sha("5"),
        overwrite = TRUE
    )
    shift_extract(
        fix$climate,
        sites = sgp_site,
        years = list(historical = 2018:2019, ssp585 = 2050:2052),
        variables = "tas",
        extraction_method = "bilinear",
        acquisition = "http",
        store = store_root,
        ui = shift_ui("none")
    )
    # Pass a nonexistent relative `dir` so persisted output_dir normalization
    # is exercised across working-directory changes before shift_get()/shift_lock().
    batch <- withr::with_dir(
        tmp,
        suppressWarnings(shift_epw_future(
            sites = fix$site,
            climate = fix$climate,
            periods = epw_morph_periods(`2050-2052` = 2050:2052),
            transform = tr,
            reference = shift_reference(2018:2019),
            calibration = shift_era5(2018:2019),
            dir = "out-multi-year",
            store = store_root,
            control = shift_control(
                strict = FALSE,
                write_lock = TRUE,
                output_layout = "nested"
            ),
            ui = shift_ui("none")
        ))
    )

    expect_identical(shift_status(batch, refresh = FALSE), "completed")

    child_run <- batch@meta$children[[1L]]
    child_store <- child_run@store_path
    reloaded_run <- shift_get(child_run@ids$run_id, store = child_store)
    reloaded_batch <- shift_get(batch@ids$batch_id, store = store_root)
    reloaded_stage <- shift_inspect__result(reloaded_run)

    out_batch <- shift_outputs(batch, refresh = FALSE)
    out_run <- shift_outputs(child_run, refresh = FALSE)
    out_run_reloaded <- shift_outputs(reloaded_run, refresh = FALSE)
    out_batch_reloaded <- shift_outputs(reloaded_batch, refresh = FALSE)
    out_stage <- shift_outputs(reloaded_stage, refresh = FALSE)

    expect_identical(nrow(out_batch), 3L)
    expect_identical(nrow(out_run), 3L)
    expect_identical(nrow(out_run_reloaded), 3L)
    expect_identical(nrow(out_batch_reloaded), 3L)
    expect_identical(nrow(out_stage), 3L)

    # Every annual member (not just year 1) must keep its non-NA export_path
    # and exact paired (weather_year, output_id, product_id, export_path)
    # identity across all entrypoints.
    order_outputs <- function(tbl) {
        dt <- data.table::as.data.table(data.table::copy(tbl))
        data.table::setorderv(dt, c("weather_year", "output_id"))
        dt
    }
    ref_out <- order_outputs(out_batch)
    for (tbl in list(
        out_batch,
        out_run,
        out_run_reloaded,
        out_batch_reloaded,
        out_stage
    )) {
        cur <- order_outputs(tbl)
        expect_true("export_path" %in% names(cur))
        expect_false(anyNA(cur$export_path))
        expect_true(all(nzchar(cur$export_path)))
        expect_true(all(file.exists(cur$export_path)))
        expect_identical(cur$output_id, ref_out$output_id)
        expect_identical(cur$product_id, ref_out$product_id)
        expect_identical(cur$export_path, ref_out$export_path)
    }

    # Re-running the identical multi-year workflow reuses the completed batch
    # and preserves every annual member's export_path.
    reused_batch <- suppressWarnings(shift_epw_future(
        sites = fix$site,
        climate = fix$climate,
        periods = epw_morph_periods(`2050-2052` = 2050:2052),
        transform = tr,
        reference = shift_reference(2018:2019),
        calibration = shift_era5(2018:2019),
        dir = out_root,
        store = store_root,
        control = shift_control(
            strict = FALSE,
            write_lock = FALSE,
            output_layout = "nested"
        ),
        ui = shift_ui("none")
    ))
    reused_out <- order_outputs(shift_outputs(reused_batch, refresh = FALSE))
    expect_identical(reused_out$product_id, ref_out$product_id)
    expect_identical(reused_out$export_path, ref_out$export_path)

    # Lock file must emit nested year_YYYY/YYYY/<file>.epw path_hint for all 3
    # annual EPWs and pass strict verification both in-place and after moving.
    lock_path <- file.path(out_root, "lock.json")
    expect_true(file.exists(lock_path))
    parsed_lock <- jsonlite::fromJSON(lock_path, simplifyVector = FALSE)
    expect_true(schema__validate_lock(parsed_lock, mode = "test"))
    expect_length(parsed_lock$outputs, 3L)
    lock_years <- vapply(
        parsed_lock$outputs,
        function(o) as.integer(o$dimensions$weather_year),
        integer(1L)
    )
    lock_ord <- order(lock_years)
    hints <- vapply(parsed_lock$outputs, `[[`, character(1L), "path_hint")[
        lock_ord
    ]
    lock_pids <- vapply(parsed_lock$outputs, `[[`, character(1L), "product_id")[
        lock_ord
    ]
    expect_identical(lock_pids, ref_out$product_id)
    expect_true(all(grepl("/year_205[0-2]/205[0-2]/", hints)))
    expect_identical(
        store_normalize_path(file.path(out_root, hints)),
        store_normalize_path(ref_out$export_path)
    )

    ver_inplace <- shift_verify(lock_path, strict = TRUE)
    expect_true(isTRUE(attr(ver_inplace, "all_valid")))
    expect_identical(nrow(ver_inplace), 3L)
    expect_true(all(ver_inplace$status == "ok"))
    expect_identical(
        sort(ver_inplace$product_id),
        sort(ref_out$product_id)
    )
    expect_identical(
        ver_inplace$path[match(ref_out$product_id, ver_inplace$product_id)],
        store_normalize_path(ref_out$export_path)
    )

    # Passing `store` for a delivered future_epw lock must NOT override dirname(lock).
    ver_with_store <- shift_verify(
        lock_path,
        store = child_store,
        strict = TRUE
    )
    expect_true(isTRUE(attr(ver_with_store, "all_valid")))

    # Relocate the entire output directory and verify with `dir = relocated_dir`.
    reloc_root <- file.path(tmp, "relocated-multi-year")
    dir.create(reloc_root, recursive = TRUE)
    for (h in hints) {
        src_f <- file.path(out_root, h)
        dst_f <- file.path(reloc_root, h)
        dir.create(dirname(dst_f), recursive = TRUE, showWarnings = FALSE)
        expect_true(file.copy(src_f, dst_f))
    }
    ver_reloc <- shift_verify(lock_path, dir = reloc_root, strict = TRUE)
    expect_true(isTRUE(attr(ver_reloc, "all_valid")))
    expect_identical(nrow(ver_reloc), 3L)
    expect_true(all(ver_reloc$status == "ok"))

    # shift_lock() from reloaded ShiftRun/ShiftBatch must also preserve paired
    # nested path_hint for all 3 annual EPWs.
    lock_from_reloaded <- shift_lock(reloaded_batch)
    rel_ord <- order(vapply(
        lock_from_reloaded$outputs,
        function(o) as.integer(o$dimensions$weather_year),
        integer(1L)
    ))
    reloaded_hints <- vapply(
        lock_from_reloaded$outputs,
        `[[`,
        character(1L),
        "path_hint"
    )[rel_ord]
    expect_identical(reloaded_hints, hints)

    # Store-only ShiftOutputs (export_path = NULL) must preserve store-relative
    # nested path_hint and verify cleanly against child_store.
    so_outputs <- data.table::copy(out_stage)
    data.table::set(so_outputs, j = "export_path", value = NULL)
    store_only_stage <- shift_stage__new(
        ShiftOutputs,
        "outputs",
        store_path = child_store,
        ids = reloaded_stage@ids,
        meta = list(
            format = "epw",
            outputs = so_outputs,
            paths = out_stage$path,
            export_dir = NULL
        )
    )
    store_only_lock <- shift_lock(store_only_stage, store = child_store)
    so_hints <- vapply(
        store_only_lock$outputs,
        `[[`,
        character(1L),
        "path_hint"
    )
    expect_true(all(startsWith(so_hints, "outputs/future-epw/")))
    expect_true(all(grepl("/year_205[0-2]/205[0-2]/", so_hints)))
    ver_store_only <- shift_verify(
        store_only_lock,
        dir = child_store,
        strict = TRUE
    )
    expect_true(isTRUE(attr(ver_store_only, "all_valid")))
    expect_identical(nrow(ver_store_only), 3L)

    # Legacy store compatibility: 0-row/0-column normalization stays 0-row and
    # logical all-NA exports_json (from JSON snapshots) coerces to character.
    empty_cases <- shift_run_store__normalize_case_rows(data.table::data.table())
    expect_identical(nrow(empty_cases), 0L)
    expect_true(
        "exports_json" %in%
            names(empty_cases) &&
            is.character(empty_cases$exports_json)
    )
    logical_cases <- shift_run_store__normalize_case_rows(
        data.table::data.table(case_id = "c1", exports_json = NA)
    )
    expect_true(is.character(logical_cases$exports_json))

    store_obj <- EsgStore$new(child_store, create = FALSE)
    on.exit(try(store_obj$close(), silent = TRUE), add = TRUE)
    expect_true(shift_run__run_artifacts_complete(
        store_obj,
        child_run@ids$run_id
    ))

    # Removing year 2's exported EPW must fail shift_check() and
    # shift_run__run_artifacts_complete() for both modern and legacy stores.
    year2_idx <- which(ref_out$weather_year == 2051L)[[1L]]
    year2_path <- ref_out$export_path[[year2_idx]]
    year2_backup <- file.path(tmp, "year2-backup.epw")
    expect_true(file.copy(year2_path, year2_backup))
    unlink(year2_path)
    expect_false(shift_run__run_artifacts_complete(
        store_obj,
        child_run@ids$run_id
    ))
    expect_error(
        shift_check(reloaded_run, strict = TRUE),
        "export|missing|not exist|EPW"
    )

    # Clear exports_json (simulating a pre-migration legacy store): missing
    # year 2 must STILL fail reuse completeness; restoring year 2 must recover
    # all 3 paired export_paths and nested lock path_hints.
    ddb_exec(
        store__conn(store_obj),
        "UPDATE shift_run_case SET exports_json = NULL"
    )
    expect_false(shift_run__run_artifacts_complete(
        store_obj,
        child_run@ids$run_id
    ))
    expect_true(file.copy(year2_backup, year2_path))
    expect_true(shift_run__run_artifacts_complete(
        store_obj,
        child_run@ids$run_id
    ))
    store_obj$close()

    legacy_run <- shift_get(child_run@ids$run_id, store = child_store)
    legacy_out <- order_outputs(shift_outputs(legacy_run, refresh = FALSE))
    expect_identical(nrow(legacy_out), 3L)
    expect_false(anyNA(legacy_out$export_path))
    expect_identical(legacy_out$product_id, ref_out$product_id)
    expect_identical(legacy_out$export_path, ref_out$export_path)
    legacy_lock <- shift_lock(legacy_run)
    legacy_hints <- vapply(
        legacy_lock$outputs,
        `[[`,
        character(1L),
        "path_hint"
    )
    expect_true(all(grepl("/year_205[0-2]/205[0-2]/", legacy_hints)))

    # Removing a catalog row from a legacy multi-year case must fail reuse
    # completeness via member_count validation.
    store_obj2 <- EsgStore$new(child_store, create = FALSE)
    on.exit(try(store_obj2$close(), silent = TRUE), add = TRUE)
    ddb_exec(
        store__conn(store_obj2),
        "DELETE FROM epw_output WHERE weather_year = 2051"
    )
    expect_false(shift_run__run_artifacts_complete(
        store_obj2,
        child_run@ids$run_id
    ))
    store_obj2$close()
})

# vim: fdm=marker :
