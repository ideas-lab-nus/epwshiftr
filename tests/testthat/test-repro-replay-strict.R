# End-to-end offline tests for `shift_replay()` in `strict` and `verify` modes,
# covering all 4 native pipelines, cross-directory baseline/input rebinding,
# cross-node CMIP6 replica failover (local + webfakes HTTP & DAP2), OPeNDAP
# boundary enforcement, expanded option & stochastic seed preservation, and
# structured failure diagnostics.

test_that("shift_replay(mode = 'verify') delegates cleanly to shift_verify() and validates optional spec", {
    tmp <- withr::local_tempdir("replay-verify-")
    epw_path <- file.path(tmp, "outputs", "sgp_2060.epw")
    dir.create(dirname(epw_path), recursive = TRUE)
    file.copy(get_cache_epw(), epw_path, overwrite = TRUE)

    spec <- repro_test__spec("future_epw")
    lock <- repro_test__lock(
        "future_epw",
        outputs = list(repro_test__output_for_file(
            path = epw_path,
            path_hint = "outputs/sgp_2060.epw",
            product_id = "future_epw--sgp--EC-Earth3--ssp585--2060s--morph--0123456789ab",
            site_id = "sgp"
        ))
    )
    lock$spec_sha256 <- repro__canonical_sha256(spec)
    lock_path <- file.path(tmp, "lock.json")
    repro__write_json_atomic(lock, lock_path, overwrite = TRUE)
    spec_path <- file.path(tmp, "spec.json")
    repro__write_json_atomic(spec, spec_path, overwrite = TRUE)

    # Without spec
    vr <- shift_replay(lock = lock_path, mode = "verify")
    expect_s3_class(vr, "shift_verify_result")
    expect_true(isTRUE(attr(vr, "all_valid")))
    expect_identical(vr$status, "ok")

    # With matching spec
    vr2 <- shift_replay(spec = spec_path, lock = lock_path, mode = "verify")
    expect_s3_class(vr2, "shift_verify_result")
    expect_true(isTRUE(attr(vr2, "all_valid")))

    # With mismatched spec -> abort
    bad_spec <- spec
    bad_spec$periods <- list(`2080s` = list(2070L, 2099L))
    expect_error(
        shift_replay(spec = bad_spec, lock = lock_path, mode = "verify"),
        class = "epwshiftr_replay_spec_mismatch"
    )
})

test_that("shift_replay(mode = 'strict') replays future_epw bit-exact across directories with baseline rebinding and sibling store", {
    tmp <- withr::local_tempdir("replay-strict-future-")
    fix <- repro_test__future_fixture(
        tmp,
        future_years = 2060L,
        hist_year = 2019L
    )
    repro_test__mock_esgf(fix$docs)

    orig_out <- file.path(tmp, "orig-out")
    orig_store <- file.path(tmp, "orig-store")
    batch <- suppressWarnings(shift_epw_future(
        sites = fix$site,
        climate = fix$climate,
        periods = list(`2060s` = 2060L),
        transform = daily_transform("epwshiftr", variables = "temperature"),
        dir = orig_out,
        reference = shift_reference(2019L),
        store = orig_store,
        control = shift_control(strict = FALSE, download = "never"),
        ui = shift_ui("none")
    ))

    spec_path <- file.path(orig_out, "spec.json")
    lock_path <- file.path(orig_out, "lock.json")
    spec <- shift_spec(batch, path = spec_path)
    lock <- shift_lock(
        batch,
        path = lock_path,
        spec = spec,
        output_dir = orig_out
    )

    # Relocate baseline EPW into a completely separate directory on another path
    reloc_base_dir <- file.path(tmp, "relocated-baselines", "nested")
    dir.create(reloc_base_dir, recursive = TRUE)
    reloc_epw <- file.path(reloc_base_dir, "renamed_singapore.epw")
    file.copy(fix$base_epw, reloc_epw, overwrite = TRUE)

    # 1. Rebind via directory scan (matches by exact SHA-256 even when renamed!)
    replay_dir1 <- file.path(tmp, "replay-dir-1")
    res1 <- suppressWarnings(shift_replay(
        spec = spec_path,
        lock = lock_path,
        mode = "strict",
        dir = replay_dir1,
        baselines = file.path(tmp, "relocated-baselines"),
        ui = shift_ui("none")
    ))
    expect_s3_class(res1, "shift_replay_result")
    expect_identical(attr(res1, "mode"), "strict")
    expect_identical(attr(res1, "pipeline"), "future_epw")
    expect_true(isTRUE(attr(res1, "all_bit_exact")))
    expect_true(isTRUE(attr(res1, "all_equivalent")))
    expect_gt(length(lock$outputs), 0L)
    expect_equal(nrow(res1), length(lock$outputs))
    expect_gt(nrow(res1), 0L)
    expect_true(all(res1$classification == "bit_exact"))
    expect_true(all(res1$max_abs_diff == 0))
    expect_true(all(res1$product_id == res1$original_product_id))
    # Default sibling store must exist outside replay_dir1 (never nested!)
    expect_true(dir.exists(paste0(store_normalize_path(replay_dir1), "-store")))
    expect_false(dir.exists(file.path(replay_dir1, "store")))
    expect_output(print(res1), "Workflow Replay")

    # 2. Rebind via named character vector and data.frame(site_id, path)
    replay_dir2 <- file.path(tmp, "replay-dir-2")
    res2 <- suppressWarnings(shift_replay(
        spec = spec,
        lock = lock_path,
        mode = "strict",
        dir = replay_dir2,
        baselines = c(sgp = reloc_epw),
        ui = shift_ui("none")
    ))
    expect_true(isTRUE(attr(res2, "all_bit_exact")))

    replay_dir3 <- file.path(tmp, "replay-dir-3")
    res3 <- suppressWarnings(shift_replay(
        spec = spec,
        lock = lock_path,
        mode = "strict",
        dir = replay_dir3,
        baselines = data.frame(
            site_id = "sgp",
            path = reloc_epw,
            stringsAsFactors = FALSE
        ),
        ui = shift_ui("none")
    ))
    expect_true(isTRUE(attr(res3, "all_bit_exact")))

    # 3. Spec SHA-256 mismatch aborts in strict mode
    mod_spec <- spec
    mod_spec$periods <- list(`2060s` = list(2060L, 2061L))
    expect_error(
        shift_replay(
            spec = mod_spec,
            lock = lock_path,
            mode = "strict",
            dir = file.path(tmp, "replay-bad-spec"),
            baselines = c(sgp = reloc_epw),
            ui = shift_ui("none")
        ),
        class = "epwshiftr_replay_spec_mismatch"
    )

    # 4. Missing baseline EPW aborts with classed error; relative caller paths
    #    remain verbatim rather than expanding via getwd().
    expect_error(
        shift_replay(
            spec = spec_path,
            lock = lock_path,
            mode = "strict",
            dir = file.path(tmp, "replay-missing-base"),
            baselines = file.path(tmp, "nonexistent-baselines"),
            ui = shift_ui("none")
        ),
        class = "epwshiftr_replay_baseline_missing"
    )
    err_rel_base <- expect_error(
        shift_replay(
            spec = spec_path,
            lock = lock_path,
            mode = "strict",
            dir = file.path(tmp, "replay-missing-base-rel"),
            baselines = "relative-missing-baselines",
            ui = shift_ui("none")
        ),
        class = "epwshiftr_replay_baseline_missing"
    )
    expect_true(grepl(
        "relative-missing-baselines",
        conditionMessage(err_rel_base),
        fixed = TRUE
    ))
    expect_false(grepl(
        store_normalize_path(getwd()),
        conditionMessage(err_rel_base),
        fixed = TRUE
    ))

    # 5. Tampered baseline EPW (SHA-256 mismatch) aborts immediately with masked path
    tampered_epw <- file.path(tmp, "tampered.epw")
    repro_test__write_annual_epw(tampered_epw, year = 2019L, offset = 1.0)
    err_base <- expect_error(
        shift_replay(
            spec = spec_path,
            lock = lock_path,
            mode = "strict",
            dir = file.path(tmp, "replay-mismatch-base"),
            baselines = c(sgp = tampered_epw),
            ui = shift_ui("none")
        ),
        class = "epwshiftr_replay_baseline_mismatch"
    )
    err_base_msg <- conditionMessage(err_base)
    expect_true(grepl("<tempdir>/", err_base_msg, fixed = TRUE))
    expect_false(grepl(
        store_normalize_path(tempdir()),
        err_base_msg,
        fixed = TRUE
    ))
    expect_identical(err_base$path, store_normalize_path(tampered_epw))
})

test_that("strict replay handles cross-node CMIP6 replica failover, ignores newer v2, and aborts on retracted/missing/no-OPeNDAP", {
    tmp <- withr::local_tempdir("replay-strict-pin-")
    fix <- repro_test__future_fixture(
        tmp,
        future_years = 2060L,
        hist_year = 2019L
    )

    orig_out <- file.path(tmp, "orig-out")
    orig_store <- file.path(tmp, "orig-store")
    batch <- local({
        repro_test__mock_esgf(fix$docs)
        suppressWarnings(shift_epw_future(
            sites = fix$site,
            climate = fix$climate,
            periods = list(`2060s` = 2060L),
            transform = daily_transform("epwshiftr", variables = "temperature"),
            dir = orig_out,
            reference = shift_reference(2019L),
            store = orig_store,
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

    # Build a new catalog where:
    # - original `node-a.example.org` is GONE,
    # - `node-b.example.org` hosts a non-latest (`latest = FALSE`) replica of the
    #   EXACT locked v20200101 files (matching tracking_id, checksum, size), AND
    # - `node-c.example.org` hosts a newer v20250101 (`latest = TRUE`) version!
    nc_v2_fut <- file.path(tmp, "nc-v2", basename(fix$nc_future[[1L]]))
    dir.create(dirname(nc_v2_fut), recursive = TRUE)
    write_local_cmip6_netcdf_fixture(
        nc_v2_fut,
        2060L,
        "tas",
        frequency = "day"
    )
    local({
        nc <- RNetCDF::open.nc(nc_v2_fut, write = TRUE)
        on.exit(RNetCDF::close.nc(nc), add = TRUE)
        RNetCDF::var.put.nc(nc, "tas", RNetCDF::var.get.nc(nc, "tas") + 5.0)
    })
    rep_fut <- repro_test__cmip6_file_docs(
        fix$nc_future[[1L]],
        year = 2060L,
        data_node = "node-b.example.org",
        replica = TRUE,
        version = 20200101L
    )
    data.table::set(rep_fut, j = "latest", value = FALSE)
    rep_hist <- repro_test__cmip6_file_docs(
        fix$nc_hist,
        year = 2019L,
        experiment_id = "historical",
        data_node = "node-b.example.org",
        replica = TRUE,
        version = 20200101L
    )
    data.table::set(rep_hist, j = "latest", value = FALSE)
    v2_fut <- repro_test__cmip6_file_docs(
        nc_v2_fut,
        year = 2060L,
        data_node = "node-c.example.org",
        tracking_id = "hdl:21.14100/newer-v2-tas-2060",
        version = 20250101L
    )
    failover_docs <- data.table::rbindlist(
        list(v2_fut, rep_fut, rep_hist),
        use.names = TRUE,
        fill = TRUE
    )

    local({
        calls <- repro_test__mock_esgf(failover_docs)
        res_failover <- suppressWarnings(shift_replay(
            spec = spec_path,
            lock = lock_path,
            mode = "strict",
            dir = file.path(tmp, "replay-failover"),
            baselines = c(sgp = fix$base_epw),
            ui = shift_ui("none")
        ))
        expect_gt(nrow(res_failover), 0L)
        expect_true(isTRUE(attr(res_failover, "all_bit_exact")))
        expect_identical(res_failover$classification, "bit_exact")
        # Confirm strict replay disabled `latest = TRUE` on ESGF queries
        expect_false(any(vapply(
            calls$queries,
            function(q) isTRUE(q$latest),
            logical(1L)
        )))
    })

    # Retracted locked file -> structured error with reason == "retracted"
    retracted_docs <- data.table::copy(fix$docs)
    data.table::set(
        retracted_docs,
        i = 1L,
        j = "retracted",
        value = TRUE
    )
    err_ret <- tryCatch(
        local({
            repro_test__mock_esgf(retracted_docs)
            shift_replay(
                spec = spec_path,
                lock = lock_path,
                mode = "strict",
                dir = file.path(tmp, "replay-retracted"),
                baselines = c(sgp = fix$base_epw),
                ui = shift_ui("none")
            )
            NULL
        }),
        epwshiftr_replay_pinned_file_unavailable = function(e) e
    )
    expect_s3_class(err_ret, "epwshiftr_replay_pinned_file_unavailable")
    expect_true(data.table::is.data.table(err_ret$missing_files))
    expect_true("retracted" %in% err_ret$missing_files$reason)

    # HTTP-only replica when locked to OPeNDAP -> no silent HTTP fallback!
    http_only_fut <- repro_test__cmip6_file_docs(
        fix$nc_future[[1L]],
        year = 2060L,
        data_node = "node-http.example.org",
        include_opendap = FALSE,
        include_download = TRUE,
        version = 20200101L
    )
    http_only_docs <- data.table::rbindlist(
        list(http_only_fut, rep_hist),
        use.names = TRUE,
        fill = TRUE
    )
    err_no_od <- tryCatch(
        local({
            repro_test__mock_esgf(http_only_docs)
            shift_replay(
                spec = spec_path,
                lock = lock_path,
                mode = "strict",
                dir = file.path(tmp, "replay-no-opendap"),
                baselines = c(sgp = fix$base_epw),
                ui = shift_ui("none")
            )
            NULL
        }),
        epwshiftr_replay_pinned_file_unavailable = function(e) e
    )
    expect_s3_class(err_no_od, "epwshiftr_replay_pinned_file_unavailable")
    expect_true("no_opendap_replica" %in% err_no_od$missing_files$reason)

    # Direct unit verification of all 5 diagnostic reasons on pin_cmip6_catalog()
    locked_one <- Filter(
        function(f) identical(f$experiment_id, "ssp585"),
        lock$inputs$cmip6_files
    )[1L]
    # missing_from_catalog
    expect_error(
        repro_replay__pin_cmip6_catalog(fix$docs[0L], locked_one),
        class = "epwshiftr_replay_pinned_file_unavailable"
    )
    # version_not_found
    err_ver <- tryCatch(
        repro_replay__pin_cmip6_catalog(v2_fut, locked_one),
        epwshiftr_replay_pinned_file_unavailable = function(e) e
    )
    expect_identical(err_ver$missing_files$reason, "version_not_found")
    # checksum_mismatch
    bad_cs <- data.table::copy(rep_fut)
    data.table::set(bad_cs, j = "checksum", value = repro_test__sha("9"))
    err_cs <- tryCatch(
        repro_replay__pin_cmip6_catalog(bad_cs, locked_one),
        epwshiftr_replay_pinned_file_unavailable = function(e) e
    )
    expect_identical(err_cs$missing_files$reason, "checksum_mismatch")
})

test_that("strict replay covers extract_cmip6 with cross-node replica failover via webfakes HTTP and DAP2 servers", {
    skip_if_not_installed("webfakes")
    tmp <- withr::local_tempdir("replay-strict-extract-cmip6-")
    withr::local_options(epwshiftr.cmip6.workers = 1L)

    # --- A. In-process webfakes HTTP server failover (always runs without mirai) ---
    nc_path <- file.path(
        tmp,
        "tas_Amon_EC-Earth3_ssp585_r1i1p1f1_gr_205001-205012.nc"
    )
    write_local_cmip6_netcdf_fixture(
        nc_path,
        year = 2050L,
        variable_id = "tas",
        calendar = "noleap",
        frequency = "mon"
    )
    nc_bytes <- readBin(nc_path, what = "raw", n = file.info(nc_path)$size)
    nc_sha <- repro__sha256_file(nc_path)
    nc_size <- as.numeric(file.info(nc_path)$size)

    make_http_node <- function(bytes, fail = FALSE) {
        app <- webfakes::new_app()
        app$locals$bytes <- bytes
        app$locals$fail <- isTRUE(fail)
        app$locals$hits <- 0L
        app$get("/nc", function(req, res, locals) {
            locals$hits <- locals$hits + 1L
            if (isTRUE(locals$fail)) {
                return(res$set_status(503L)$send("node offline"))
            }
            res$set_status(200L)$set_header(
                "Content-Type",
                "application/octet-stream"
            )$set_header("Content-Length", length(locals$bytes))$send(
                locals$bytes
            )
        })
        app$get("/hits", function(req, res, locals) {
            res$send_json(list(hits = locals$hits))
        })
        app
    }
    environment(make_http_node) <- baseenv()

    srv_a <- webfakes::new_app_process(make_http_node(nc_bytes, fail = FALSE))
    withr::defer(srv_a$stop())
    srv_b <- webfakes::new_app_process(make_http_node(nc_bytes, fail = FALSE))
    withr::defer(srv_b$stop())

    track_http <- "hdl:21.14100/webfakes-http-failover-01"
    doc_http_a <- repro_test__cmip6_file_docs(
        nc_path,
        year = 2050L,
        frequency = "mon",
        data_node = "node-a.local",
        tracking_id = track_http,
        version = 20200310L,
        opendap_url = NULL,
        download_url = paste0(srv_a$url(), "/nc"),
        include_opendap = FALSE,
        include_download = TRUE,
        replica = FALSE
    )
    data.table::set(doc_http_a, j = "checksum", value = nc_sha)
    data.table::set(doc_http_a, j = "size", value = nc_size)

    doc_http_b <- repro_test__cmip6_file_docs(
        nc_path,
        year = 2050L,
        frequency = "mon",
        data_node = "node-b.local",
        tracking_id = track_http,
        version = 20200310L,
        opendap_url = NULL,
        download_url = paste0(srv_b$url(), "/nc"),
        include_opendap = FALSE,
        include_download = TRUE,
        replica = TRUE
    )
    data.table::set(doc_http_b, j = "checksum", value = nc_sha)
    data.table::set(doc_http_b, j = "size", value = nc_size)

    orig_store <- file.path(tmp, "orig-http-store")
    site <- shift_site("Singapore", lon = 103.98, lat = 1.37)
    clim <- withr::with_envvar(
        c(http_proxy = "", https_proxy = "", HTTP_PROXY = "", HTTPS_PROXY = ""),
        local({
            repro_test__mock_esgf(doc_http_a)
            shift_extract(
                shift_cmip6(
                    model = "EC-Earth3",
                    scenarios = "ssp585",
                    member = "r1i1p1f1",
                    grid = "gr",
                    frequency = "mon",
                    index_nodes = "https://example.org"
                ),
                sites = site,
                years = list(ssp585 = 2050L),
                variables = "tas",
                extraction_method = "bilinear",
                acquisition = "http",
                store = orig_store,
                ui = shift_ui("none")
            )
        })
    )
    spec_path <- file.path(orig_store, "spec.json")
    lock_path <- file.path(orig_store, "lock.json")
    spec <- shift_spec(clim, path = spec_path)
    lock <- shift_lock(clim, path = lock_path, spec = spec)

    # Stop node A and present only replica node B (same tracking_id & checksum)
    srv_a$stop()
    replay_store <- file.path(tmp, "replay-http-store")
    res_http <- withr::with_envvar(
        c(http_proxy = "", https_proxy = "", HTTP_PROXY = "", HTTPS_PROXY = ""),
        local({
            repro_test__mock_esgf(doc_http_b)
            shift_replay(
                spec = spec_path,
                lock = lock_path,
                mode = "strict",
                store = replay_store,
                ui = shift_ui("none")
            )
        })
    )
    expect_s3_class(res_http, "shift_replay_result")
    expect_identical(attr(res_http, "pipeline"), "extract_cmip6")
    expect_true(isTRUE(attr(res_http, "all_equivalent")))
    expect_true(all(
        res_http$classification %in% c("bit_exact", "numerically_equivalent")
    ))
    hits_con <- url(paste0(srv_b$url(), "/hits"))
    hits_b <- jsonlite::fromJSON(paste(
        readLines(hits_con, warn = FALSE),
        collapse = ""
    ))
    close(hits_con)
    expect_gte(as.integer(hits_b$hits), 1L)

    # --- B. Live webfakes DAP2 OPeNDAP multi-node failover (when installed) ---
    has_installed_pkg <- !is.null(tryCatch(
        shift_execution__library_paths(),
        error = function(e) NULL
    ))
    if (isTRUE(has_installed_pkg)) {
        proc_a <- webfakes::new_app_process(subset_test__dap_app(
            fail_first = FALSE,
            calendar = "360_day"
        ))
        withr::defer(proc_a$stop())
        proc_b <- webfakes::new_app_process(subset_test__dap_app(
            fail_first = FALSE,
            calendar = "360_day"
        ))
        withr::defer(proc_b$stop())

        fname <- "tas_day_EC-Earth3_ssp585_r1i1p1f1_gr_20600101-20600108.nc"
        track_dap <- "hdl:21.14100/webfakes-dap-failover-01"
        csum_dap <- repro_test__sha("4")
        make_dap_doc <- function(srv_url, node, replica = FALSE) {
            d <- repro_test__cmip6_file_docs(
                nc_path = file.path(tmp, fname),
                year = 2060L,
                variable_id = "tas",
                experiment_id = "ssp585",
                frequency = "day",
                data_node = node,
                tracking_id = track_dap,
                version = 20200310L,
                opendap_url = paste0(srv_url, "/thredds/dodsC/", fname),
                download_url = NULL,
                include_opendap = TRUE,
                include_download = FALSE,
                replica = replica
            )
            data.table::set(d, j = "checksum", value = csum_dap)
            data.table::set(d, j = "size", value = 123456)
            d
        }
        doc_dap_a <- make_dap_doc(proc_a$url(), "dap-a.local", replica = FALSE)
        doc_dap_b <- make_dap_doc(proc_b$url(), "dap-b.local", replica = TRUE)

        dap_orig_store <- file.path(tmp, "orig-dap-store")
        site_dap <- shift_site("city_dap", lon = 10.25, lat = 0.25)
        clim_dap <- withr::with_envvar(
            c(
                http_proxy = "",
                https_proxy = "",
                HTTP_PROXY = "",
                HTTPS_PROXY = ""
            ),
            local({
                repro_test__mock_esgf(doc_dap_a)
                shift_extract(
                    shift_cmip6(
                        model = "EC-Earth3",
                        scenarios = "ssp585",
                        member = "r1i1p1f1",
                        grid = "gr",
                        frequency = "day",
                        index_nodes = "https://example.org"
                    ),
                    sites = site_dap,
                    years = list(ssp585 = 2060L),
                    variables = "tas",
                    extraction_method = "bilinear",
                    acquisition = "opendap",
                    store = dap_orig_store,
                    ui = shift_ui("none")
                )
            })
        )
        dap_spec_path <- file.path(dap_orig_store, "spec.json")
        dap_lock_path <- file.path(dap_orig_store, "lock.json")
        dap_spec <- shift_spec(clim_dap, path = dap_spec_path)
        shift_lock(clim_dap, path = dap_lock_path, spec = dap_spec)

        # Fail node A via /fail; both nodes in catalog -> failover to node B!
        con_fail <- url(paste0(proc_a$url(), "/fail"))
        readLines(con_fail, warn = FALSE)
        close(con_fail)
        both_dap <- data.table::rbindlist(
            list(doc_dap_a, doc_dap_b),
            use.names = TRUE,
            fill = TRUE
        )
        res_dap <- withr::with_envvar(
            c(
                http_proxy = "",
                https_proxy = "",
                HTTP_PROXY = "",
                HTTPS_PROXY = ""
            ),
            local({
                repro_test__mock_esgf(both_dap)
                shift_replay(
                    spec = dap_spec_path,
                    lock = dap_lock_path,
                    mode = "strict",
                    store = file.path(tmp, "replay-dap-store"),
                    ui = shift_ui("none")
                )
            })
        )
        expect_true(isTRUE(attr(res_dap, "all_equivalent")))
        req_con <- url(paste0(proc_b$url(), "/requests"))
        reqs_b <- jsonlite::fromJSON(
            paste(readLines(req_con, warn = FALSE), collapse = "")
        )
        close(req_con)
        expect_true(length(reqs_b) > 0L)
    }
})

test_that("strict replay covers extract_era5, reanalysis_epw, and aggregate_epw bit-exact with input SHA-256 enforcement", {
    tmp <- withr::local_tempdir("replay-strict-pipelines-")

    # --- 1. extract_era5 ---
    nc_era <- repro_test__write_era5_epw_nc(
        file.path(tmp, "era5_2001.nc"),
        year = 2001L,
        timezone = 8
    )
    site_gz <- shift_site(
        "Guangzhou",
        lon = 113.30,
        lat = 23.10,
        metadata = list(timezone = 8, elevation = 41, country = "CHN")
    )
    era_store_orig <- file.path(tmp, "era-orig-store")
    for (v in REANALYSIS_STORE_DEFAULT_VARIABLES) {
        repro_test__ingest_era5_var(
            era_store_orig,
            nc_era,
            site_gz,
            v,
            2001L,
            paste0("req-", v),
            tmp
        )
    }
    clim_era <- shift_extract(
        shift_era5(
            years = 2001L,
            product = "single_levels",
            variables = "tas",
            frequency = "hour",
            access = "cds"
        ),
        sites = site_gz,
        extraction_method = "bilinear",
        store = era_store_orig
    )
    era_spec_path <- file.path(era_store_orig, "spec.json")
    era_lock_path <- file.path(era_store_orig, "lock.json")
    era_spec <- shift_spec(clim_era, path = era_spec_path)
    era_lock <- shift_lock(clim_era, path = era_lock_path, spec = era_spec)

    res_era_nc <- shift_replay(
        spec = era_spec_path,
        lock = era_lock_path,
        mode = "strict",
        store = file.path(tmp, "era-replay-store-nc"),
        inputs = nc_era,
        ui = shift_ui("none")
    )
    expect_s3_class(res_era_nc, "shift_replay_result")
    expect_identical(attr(res_era_nc, "pipeline"), "extract_era5")
    expect_true(isTRUE(attr(res_era_nc, "all_equivalent")))

    # Tampered ERA5 NetCDF aborts in strict mode
    nc_era_bad <- repro_test__write_era5_epw_nc(
        file.path(tmp, "era5_2001_warm.nc"),
        year = 2001L,
        timezone = 8,
        tas_k = 299.15
    )
    expect_error(
        shift_replay(
            spec = era_spec_path,
            lock = era_lock_path,
            mode = "strict",
            store = file.path(tmp, "era-replay-store-bad"),
            inputs = nc_era_bad,
            ui = shift_ui("none")
        ),
        class = "epwshiftr_replay_input_mismatch"
    )

    # --- 2. reanalysis_epw ---
    re_dir_orig <- file.path(tmp, "re-epw-orig")
    re_res <- shift_epw_reanalysis(
        shift_era5(2001L),
        site_gz,
        dir = re_dir_orig,
        data = nc_era,
        extraction_method = "bilinear"
    )
    re_spec_path <- file.path(re_dir_orig, "spec.json")
    re_lock_path <- file.path(re_dir_orig, "lock.json")
    re_spec <- shift_spec(re_res, path = re_spec_path)
    re_lock <- shift_lock(re_res, path = re_lock_path, spec = re_spec)

    res_re <- shift_replay(
        spec = re_spec_path,
        lock = re_lock_path,
        mode = "strict",
        dir = file.path(tmp, "re-epw-replay"),
        inputs = nc_era,
        ui = shift_ui("none")
    )
    expect_s3_class(res_re, "shift_replay_result")
    expect_identical(attr(res_re, "pipeline"), "reanalysis_epw")
    expect_true(isTRUE(attr(res_re, "all_bit_exact")))
    expect_identical(res_re$classification, "bit_exact")
    expect_identical(res_re$product_id, res_re$original_product_id)

    expect_error(
        shift_replay(
            spec = re_spec_path,
            lock = re_lock_path,
            mode = "strict",
            dir = file.path(tmp, "re-epw-replay-bad"),
            inputs = nc_era_bad,
            ui = shift_ui("none")
        ),
        class = "epwshiftr_replay_input_mismatch"
    )

    # --- 3. aggregate_epw ---
    ann_dir <- file.path(tmp, "annual-orig")
    dir.create(ann_dir, recursive = TRUE)
    epw_files <- vapply(
        2015:2017,
        function(yr) {
            repro_test__write_annual_epw(
                file.path(ann_dir, sprintf("Guangzhou_%d.epw", yr)),
                yr,
                offset = (yr - 2016) * 0.7
            )
        },
        character(1L)
    )
    agg_dir_orig <- file.path(tmp, "agg-orig")
    agg_res <- suppressWarnings(shift_epw_aggregate(
        epw_files,
        method = epw_aggregate("tmy"),
        dir = agg_dir_orig,
        sites = "Guangzhou",
        ui = shift_ui("none")
    ))
    agg_spec_path <- file.path(agg_dir_orig, "spec.json")
    agg_lock_path <- file.path(agg_dir_orig, "lock.json")
    agg_spec <- shift_spec(agg_res, path = agg_spec_path)
    agg_lock <- shift_lock(agg_res, path = agg_lock_path, spec = agg_spec)

    # Relocate annual EPWs into a new directory
    ann_reloc <- file.path(tmp, "annual-reloc")
    dir.create(ann_reloc, recursive = TRUE)
    for (p in epw_files) {
        file.copy(p, file.path(ann_reloc, basename(p)))
    }
    res_agg <- suppressWarnings(shift_replay(
        spec = agg_spec_path,
        lock = agg_lock_path,
        mode = "strict",
        dir = file.path(tmp, "agg-replay"),
        inputs = ann_reloc,
        ui = shift_ui("none")
    ))
    expect_s3_class(res_agg, "shift_replay_result")
    expect_identical(attr(res_agg, "pipeline"), "aggregate_epw")
    expect_true(isTRUE(attr(res_agg, "all_bit_exact")))
    expect_identical(res_agg$classification, "bit_exact")

    # Tamper one annual EPW -> strict aborts with input_mismatch
    repro_test__write_annual_epw(
        file.path(ann_reloc, "Guangzhou_2016.epw"),
        2016L,
        offset = 3.5
    )
    err_agg <- expect_error(
        shift_replay(
            spec = agg_spec_path,
            lock = agg_lock_path,
            mode = "strict",
            dir = file.path(tmp, "agg-replay-bad"),
            inputs = ann_reloc,
            ui = shift_ui("none")
        ),
        class = "epwshiftr_replay_input_mismatch"
    )
    expect_true(grepl("<tempdir>/", conditionMessage(err_agg), fixed = TRUE))
})

test_that("strict transform reconstruction preserves expanded options, stochastic_seeds, and checks recipe_version", {
    tr_spec <- daily_transform("qm", random_seed = 4242L)
    rec_resolved <- recipe__resolve(tr_spec@recipe)

    spec_stub <- list(
        transforms = list(list(
            scale = "daily",
            method = "qm",
            reconstruction = tr_spec@reconstruction,
            name = tr_spec@recipe,
            options = NULL
        ))
    )
    # Lock records expanded options + stochastic_seeds (without random_seed in options)
    opts_no_seed <- repro_future__json_clean(unclass(tr_spec@options))
    opts_no_seed$random_seed <- NULL
    lock_stub <- list(
        resolved_execution = list(
            transforms = list(list(
                name = tr_spec@recipe,
                backend = rec_resolved$spec@backend,
                profile = rec_resolved$profile,
                recipe_version = as.character(rec_resolved$spec@version),
                options = opts_no_seed,
                methods = NULL,
                stochastic_seeds = list(4242L),
                config_hash = "abc"
            ))
        )
    )

    rebuilt <- repro_replay__transforms_from_spec_lock(
        spec_stub,
        lock_stub,
        mode = "strict"
    )
    expect_true(S7::S7_inherits(rebuilt, WeatherTransformSpec))
    expect_identical(
        as.integer(rebuilt@options$signal_overrides$tas$random_seed),
        4242L
    )

    # Recipe version mismatch aborts in strict mode
    lock_bad_ver <- lock_stub
    lock_bad_ver$resolved_execution$transforms[[1L]]$recipe_version <- "999"
    expect_error(
        repro_replay__transforms_from_spec_lock(
            spec_stub,
            lock_bad_ver,
            mode = "strict"
        ),
        class = "epwshiftr_replay_recipe_version_mismatch"
    )
})

test_that("strict replay enforces local reanalysis assets on missing NetCDF, store SHA-256 verification, and future_epw ERA5 calibration", {
    tmp <- withr::local_tempdir("replay-strict-reanalysis-assets-")

    site_gz <- shift_site(
        "Guangzhou",
        lon = 113.30,
        lat = 23.10,
        metadata = list(timezone = 8, elevation = 41, country = "CHN")
    )
    nc_ok <- repro_test__write_era5_epw_nc(
        file.path(tmp, "era5_2001_ok.nc"),
        year = 2001L,
        timezone = 8,
        tas_k = 295.15
    )
    nc_bad <- repro_test__write_era5_epw_nc(
        file.path(tmp, "era5_2001_bad.nc"),
        year = 2001L,
        timezone = 8,
        tas_k = 299.15
    )

    # 1. Missing local reanalysis NetCDF with inputs = NULL and access = "local_netcdf"
    #    must abort loudly (never silently fall back to remote CDS/ARCO).
    re_orig_dir <- file.path(tmp, "re-local-orig")
    re_res <- shift_epw_reanalysis(
        shift_era5(2001L),
        site_gz,
        dir = re_orig_dir,
        data = nc_ok,
        extraction_method = "bilinear"
    )
    re_spec_path <- file.path(re_orig_dir, "spec.json")
    re_lock_path <- file.path(re_orig_dir, "lock.json")
    re_spec <- shift_spec(re_res, path = re_spec_path)
    re_lock <- shift_lock(re_res, path = re_lock_path, spec = re_spec)
    expect_identical(re_lock$inputs$reanalysis$access, "local_netcdf")

    expect_error(
        shift_replay(
            spec = re_spec_path,
            lock = re_lock_path,
            mode = "strict",
            dir = file.path(tmp, "re-missing-local-nc"),
            inputs = NULL,
            ui = shift_ui("none")
        ),
        class = "epwshiftr_replay_input_missing"
    )

    # Also verify local_bundle with inputs = NULL aborts in strict mode.
    bundle_lock <- unserialize(serialize(re_lock, NULL))
    bundle_lock$inputs$reanalysis$access <- "local_bundle"
    expect_error(
        repro_replay__rebind_reanalysis_inputs(
            spec = re_spec,
            lock = bundle_lock,
            inputs = NULL,
            mode = "strict"
        ),
        class = "epwshiftr_replay_input_missing"
    )

    # 2. Local reanalysis store verification in strict mode:
    #    Build a self-contained reanalysis store whose raw NetCDF lives inside
    #    <store>/reanalysis/raw/ (matching real CDS store layout).
    store_ok <- file.path(tmp, "store-ok")
    raw_ok <- file.path(store_ok, "reanalysis", "raw", "era5_2001.nc")
    dir.create(dirname(raw_ok), recursive = TRUE)
    file.copy(nc_ok, raw_ok, overwrite = TRUE)
    re_root_ok <- file.path(store_ok, "reanalysis")
    for (v in REANALYSIS_STORE_DEFAULT_VARIABLES) {
        repro_test__ingest_era5_var(
            store_ok,
            raw_ok,
            site_gz,
            v,
            2001L,
            paste0("ok-", v),
            re_root_ok
        )
    }

    clim_era <- shift_extract(
        shift_era5(
            years = 2001L,
            product = "single_levels",
            variables = "tas",
            frequency = "hour",
            access = "cds"
        ),
        sites = site_gz,
        extraction_method = "bilinear",
        store = store_ok
    )
    era_spec_path <- file.path(store_ok, "spec.json")
    era_lock_path <- file.path(store_ok, "lock.json")
    era_spec <- shift_spec(clim_era, path = era_spec_path)
    era_lock <- shift_lock(clim_era, path = era_lock_path, spec = era_spec)

    # Valid store passes strict verification and replays cleanly.
    res_store_ok <- shift_replay(
        spec = era_spec_path,
        lock = era_lock_path,
        mode = "strict",
        store = file.path(tmp, "store-replay-ok"),
        inputs = store_ok,
        ui = shift_ui("none")
    )
    expect_true(isTRUE(attr(res_store_ok, "all_equivalent")))

    # Store containing a different ERA5 asset SHA-256 aborts with input_mismatch.
    store_wrong <- file.path(tmp, "store-wrong")
    raw_wrong <- file.path(store_wrong, "reanalysis", "raw", "era5_2001.nc")
    dir.create(dirname(raw_wrong), recursive = TRUE)
    file.copy(nc_bad, raw_wrong, overwrite = TRUE)
    re_root_wrong <- file.path(store_wrong, "reanalysis")
    for (v in REANALYSIS_STORE_DEFAULT_VARIABLES) {
        repro_test__ingest_era5_var(
            store_wrong,
            raw_wrong,
            site_gz,
            v,
            2001L,
            paste0("wrong-", v),
            re_root_wrong
        )
    }
    expect_error(
        shift_replay(
            spec = era_spec_path,
            lock = era_lock_path,
            mode = "strict",
            store = file.path(tmp, "store-replay-wrong"),
            inputs = store_wrong,
            ui = shift_ui("none")
        ),
        class = "epwshiftr_replay_input_mismatch"
    )

    # Store whose recorded asset SHA-256 matches in DuckDB, but whose raw file
    # on disk was tampered -> aborts with input_mismatch.
    store_tampered <- file.path(tmp, "store-tampered")
    dir.create(store_tampered, recursive = TRUE)
    repro_replay__copy_reanalysis_subdir(store_ok, store_tampered)
    file.copy(
        nc_bad,
        file.path(store_tampered, "reanalysis", "raw", "era5_2001.nc"),
        overwrite = TRUE
    )
    err_re_tamper <- expect_error(
        shift_replay(
            spec = era_spec_path,
            lock = era_lock_path,
            mode = "strict",
            store = file.path(tmp, "store-replay-tampered"),
            inputs = store_tampered,
            ui = shift_ui("none")
        ),
        class = "epwshiftr_replay_input_mismatch"
    )
    expect_true(grepl(
        "<tempdir>/",
        conditionMessage(err_re_tamper),
        fixed = TRUE
    ))

    # Store whose raw asset file was deleted on disk -> aborts with input_missing.
    unlink(file.path(store_tampered, "reanalysis", "raw", "era5_2001.nc"))
    err_re_del <- expect_error(
        shift_replay(
            spec = era_spec_path,
            lock = era_lock_path,
            mode = "strict",
            store = file.path(tmp, "store-replay-deleted"),
            inputs = store_tampered,
            ui = shift_ui("none")
        ),
        class = "epwshiftr_replay_input_missing"
    )
    expect_true(grepl("<tempdir>/", conditionMessage(err_re_del), fixed = TRUE))

    # 3. future_epw with ERA5 calibration enforces strict reanalysis asset checks.
    tr_real <- daily_transform("epwshiftr", variables = "temperature")
    tr_resolved <- recipe__resolve(tr_real@recipe)
    fut_spec <- repro_test__spec("future_epw")
    fut_spec$sites[[1L]]$epw_hint <- "sgp.epw"
    fut_spec$transforms <- list(list(
        scale = "daily",
        method = "epwshiftr",
        name = tr_real@recipe,
        options = list(variables = list("temperature"))
    ))
    fut_spec$calibration <- list(
        mode = "reanalysis",
        dataset = "era5",
        product = "single_levels",
        access = "cds",
        periods = list(observed = list(2001L, 2001L))
    )
    fut_spec$sources$reanalysis <- list(
        dataset = "era5",
        product = "single_levels",
        access = "cds"
    )
    fut_base_epw <- file.path(tmp, "sgp.epw")
    file.copy(get_cache_epw(), fut_base_epw, overwrite = TRUE)

    fut_lock <- repro_test__lock("future_epw")
    fut_lock$spec_sha256 <- repro__canonical_sha256(fut_spec)
    fut_lock$inputs$baseline_epws <- list(list(
        site_id = fut_spec$sites[[1L]]$id,
        path_hint = "sgp.epw",
        file_size = as.integer(file.size(fut_base_epw)),
        sha256 = repro__sha256_file(fut_base_epw)
    ))
    fut_lock$resolved_execution$transforms <- list(list(
        name = tr_real@recipe,
        backend = tr_resolved$spec@backend,
        profile = tr_resolved$profile,
        recipe_version = as.character(tr_resolved$spec@version),
        options = repro_future__json_clean(unclass(tr_real@options)),
        config_hash = "abc"
    ))
    fut_lock$inputs$reanalysis <- era_lock$inputs$reanalysis

    expect_error(
        shift_replay(
            spec = fut_spec,
            lock = fut_lock,
            mode = "strict",
            dir = file.path(tmp, "fut-cal-bad-store"),
            baselines = stats::setNames(fut_base_epw, fut_spec$sites[[1L]]$id),
            inputs = store_wrong,
            ui = shift_ui("none")
        ),
        class = "epwshiftr_replay_input_mismatch"
    )

    fut_lock_local <- unserialize(serialize(fut_lock, NULL))
    fut_lock_local$inputs$reanalysis$access <- "local_netcdf"
    expect_error(
        shift_replay(
            spec = fut_spec,
            lock = fut_lock_local,
            mode = "strict",
            dir = file.path(tmp, "fut-cal-missing-local"),
            baselines = stats::setNames(fut_base_epw, fut_spec$sites[[1L]]$id),
            inputs = NULL,
            ui = shift_ui("none")
        ),
        class = "epwshiftr_replay_input_missing"
    )

    # 4. Baseline rebinding supports lock = NULL, base_dir, and strict = FALSE
    #    for CLI Spec delegation.
    unbound <- repro_replay__rebind_baselines(
        spec = fut_spec,
        lock = NULL,
        baselines = NULL,
        mode = "upgrade",
        base_dir = file.path(tmp, "empty-dir"),
        strict = FALSE
    )
    expect_identical(names(unbound), fut_spec$sites[[1L]]$id)
    expect_true(is.na(unbound[[1L]]))

    bound_rel <- repro_replay__rebind_baselines(
        spec = fut_spec,
        lock = NULL,
        baselines = NULL,
        mode = "upgrade",
        base_dir = tmp,
        strict = TRUE
    )
    expect_identical(bound_rel[[1L]], store_normalize_path(fut_base_epw))
    expect_identical(
        unname(attr(bound_rel, "sha256")),
        repro__sha256_file(fut_base_epw)
    )
})

test_that("CMIP6 strict pinning normalizes ESGF file-revision version='1' against .vYYYYMMDD dataset_id", {
    locked <- list(list(
        file_key = "master:CMIP6.ScenarioMIP.MIROC.MIROC6.ssp585.r1i1p1f1.Amon.tas.gn.tas_Amon_MIROC6_ssp585_r1i1p1f1_gn_201501-210012.nc",
        dataset_id = "CMIP6.ScenarioMIP.MIROC.MIROC6.ssp585.r1i1p1f1.Amon.tas.gn.v20190627|esgf-data02.diasjp.net",
        instance_id = "CMIP6.ScenarioMIP.MIROC.MIROC6.ssp585.r1i1p1f1.Amon.tas.gn.v20190627.tas_Amon_MIROC6_ssp585_r1i1p1f1_gn_201501-210012.nc",
        master_id = "CMIP6.ScenarioMIP.MIROC.MIROC6.ssp585.r1i1p1f1.Amon.tas.gn.tas_Amon_MIROC6_ssp585_r1i1p1f1_gn_201501-210012.nc",
        filename = "tas_Amon_MIROC6_ssp585_r1i1p1f1_gn_201501-210012.nc",
        version = "20190627",
        tracking_id = "hdl:21.14100/test-track-1",
        checksum = "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa",
        checksum_type = "SHA256",
        size = 50000000,
        variable_id = "tas",
        table_id = "Amon",
        source_id = "MIROC6",
        experiment_id = "ssp585",
        variant_label = "r1i1p1f1",
        grid_label = "gn"
    ))

    # Replica catalog returned by CEDA/LLNL/IPSL reports file revision version="1"
    # while embedding the dataset version .v20190627 in dataset_id/instance_id.
    docs_rev1 <- data.table::data.table(
        variable_id = "tas",
        table_id = "Amon",
        source_id = "MIROC6",
        experiment_id = "ssp585",
        variant_label = "r1i1p1f1",
        grid_label = "gn",
        dataset_id = "CMIP6.ScenarioMIP.MIROC.MIROC6.ssp585.r1i1p1f1.Amon.tas.gn.v20190627|aims3.llnl.gov",
        instance_id = "CMIP6.ScenarioMIP.MIROC.MIROC6.ssp585.r1i1p1f1.Amon.tas.gn.v20190627.tas_Amon_MIROC6_ssp585_r1i1p1f1_gn_201501-210012.nc",
        master_id = "CMIP6.ScenarioMIP.MIROC.MIROC6.ssp585.r1i1p1f1.Amon.tas.gn.tas_Amon_MIROC6_ssp585_r1i1p1f1_gn_201501-210012.nc",
        title = "tas_Amon_MIROC6_ssp585_r1i1p1f1_gn_201501-210012.nc",
        version = "1",
        tracking_id = "hdl:21.14100/test-track-1",
        checksum = "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa",
        checksum_type = "SHA256",
        size = 50000000,
        retracted = FALSE,
        deprecated = FALSE
    )

    pinned <- repro_replay__pin_cmip6_catalog(docs_rev1, locked)
    expect_identical(pinned$keep_idx, 1L)

    # Symmetric case: locked record itself had version="1" while catalog has "20190627"
    locked_rev1 <- locked
    locked_rev1[[1L]]$version <- "1"
    docs_date <- data.table::copy(docs_rev1)
    docs_date[, version := "20190627"]
    pinned_sym <- repro_replay__pin_cmip6_catalog(docs_date, locked_rev1)
    expect_identical(pinned_sym$keep_idx, 1L)

    # Different dataset version .v20200101 is still rejected as version_not_found
    docs_other <- data.table::copy(docs_rev1)
    docs_other[,
        dataset_id := "CMIP6.ScenarioMIP.MIROC.MIROC6.ssp585.r1i1p1f1.Amon.tas.gn.v20200101|aims3.llnl.gov"
    ]
    docs_other[,
        instance_id := "CMIP6.ScenarioMIP.MIROC.MIROC6.ssp585.r1i1p1f1.Amon.tas.gn.v20200101.tas_Amon_MIROC6_ssp585_r1i1p1f1_gn_201501-210012.nc"
    ]
    expect_error(
        repro_replay__pin_cmip6_catalog(docs_other, locked),
        class = "epwshiftr_replay_pinned_file_unavailable"
    )
})

# vim: fdm=marker :
