test_that("product_id__extract and product_id__reanalysis_epw are deterministic, path-independent, and schema-compliant", {
    pid_regex <- "^[A-Za-z0-9._-]+(--[A-Za-z0-9._-]+)*--[0-9a-f]{8,64}$"
    make_cmip <- function(tracking_id) {
        product_id__extract(
            pipeline = "extract_cmip6",
            site_id = "Guangzhou",
            variable_id = "tas",
            source_id = "EC-Earth3",
            experiment_id = "ssp245",
            variant_label = "r1i1p1f1",
            grid_label = "gr",
            table_id = "Amon",
            frequency = "mon",
            extraction_method = "bilinear",
            storage = "subset_blocks",
            version = "v20200310",
            tracking_id = tracking_id,
            checksum = repro_test__sha("a"),
            checksum_type = "SHA256",
            calendar = "noleap",
            slice = list(
                ind_lat = 1L,
                ind_lon = 1L,
                lat_count = 2L,
                lon_count = 2L,
                time_start_index = 1L,
                time_count = 12L
            )
        )
    }
    p1 <- make_cmip("hdl:21.14100/test-track-1")
    expect_true(grepl(pid_regex, p1) && startsWith(p1, "extract_cmip6--"))
    expect_identical(p1, make_cmip("hdl:21.14100/test-track-1"))
    expect_false(identical(p1, make_cmip("hdl:21.14100/test-track-2")))

    p_era <- product_id__extract(
        pipeline = "extract_era5",
        site_id = "Guangzhou",
        variable_id = "tas",
        product = "single_levels",
        frequency = "1hr",
        extraction_method = "nearest",
        year = 2001L,
        asset_sha256 = repro_test__sha("b")
    )
    expect_true(grepl(pid_regex, p_era) && startsWith(p_era, "extract_era5--"))

    make_re <- function(
        method = "bilinear",
        assets = c(repro_test__sha("c"), repro_test__sha("d")),
        input_sha256 = NULL
    ) {
        product_id__reanalysis_epw(
            site_id = "Guangzhou",
            year = 2001L,
            product = "single_levels",
            extraction_method = method,
            elevation_source = "explicit",
            elevation = 41,
            timezone = 8,
            latitude = 23.13,
            longitude = 113.26,
            grid_lat = 23.13,
            grid_lon = 113.26,
            asset_sha256 = assets,
            input_sha256 = input_sha256
        )
    }
    p_re1 <- make_re(input_sha256 = "dir-a-hash")
    expect_true(
        grepl(pid_regex, p_re1) && startsWith(p_re1, "reanalysis_epw--")
    )
    expect_identical(
        p_re1,
        make_re(
            assets = c(repro_test__sha("d"), repro_test__sha("c")),
            input_sha256 = "dir-b-hash"
        )
    )
    expect_false(identical(p_re1, make_re(method = "nearest")))
})

test_that("CMIP6 subset_blocks extraction persists provenance, exports valid Spec+Lock, and passes shift_verify()", {
    root <- withr::local_tempdir("repro-cmip6-subset-")
    nc_path <- file.path(
        root,
        "tas_Amon_EC-Earth3_ssp585_r1i1p1f1_gr_205001-205012.nc"
    )
    write_local_cmip6_netcdf_fixture(
        nc_path,
        year = 2050L,
        variable_id = "tas",
        calendar = "noleap",
        frequency = "mon"
    )
    nc_sha <- state__checksum_file(nc_path, "sha256")
    track_id <- "hdl:21.14100/repro-cmip6-subset-test-001"
    doc <- repro_test__cmip6_file_docs(
        nc_path,
        year = 2050L,
        frequency = "mon",
        data_node = "example.org",
        tracking_id = track_id,
        version = 20200310L
    )
    shift_test__mock_collect(doc, new.env(parent = emptyenv()))

    store_dir <- file.path(root, "store")
    site <- shift_site("Singapore", lon = 103.98, lat = 1.37)
    withr::local_options(epwshiftr.workers.cmip6 = 1L)
    clim <- shift_extract(
        shift_cmip6(
            model = "EC-Earth3",
            scenarios = "ssp585",
            member = "r1i1p1f1",
            grid = "gr",
            frequency = "mon"
        ),
        sites = site,
        years = list(ssp585 = 2050L),
        variables = "tas",
        extraction_method = "bilinear",
        acquisition = "http",
        store = store_dir,
        ui = shift_ui("none")
    )
    expect_identical(clim@meta$storage, "subset_blocks")

    conn <- ddb_connect(
        file.path(store_dir, "manifest.duckdb"),
        read_only = TRUE
    )
    on.exit(
        if (ddb_is_valid(conn)) try(ddb_disconnect(conn), silent = TRUE),
        add = TRUE
    )
    srcs <- subset_store__read_sources(conn)
    expect_equal(nrow(srcs), 1L)
    expect_identical(srcs$dataset_id[[1L]], doc$dataset_id[[1L]])
    expect_identical(srcs$instance_id[[1L]], doc$instance_id[[1L]])
    expect_identical(srcs$tracking_id[[1L]], track_id)
    expect_identical(srcs$calendar[[1L]], "noleap")
    ddb_disconnect(conn)

    target_store <- EsgStore$new(file.path(root, "target-store"))
    on.exit(try(target_store$close(), silent = TRUE), add = TRUE)
    mat <- subset_adapter__materialize_to_store(
        source_store = store_dir,
        target_store = target_store,
        site = site,
        experiments = "ssp585",
        variables = "tas",
        years = 2050L,
        spatial_method = "bilinear"
    )
    expect_true(isTRUE(mat$complete))
    fc_mat <- ddb_read_table(store__conn(target_store), "file_catalog")
    expect_identical(fc_mat$tracking_id[[1L]], track_id)
    expect_identical(fc_mat$dataset_id[[1L]], doc$dataset_id[[1L]])
    expect_identical(fc_mat$instance_id[[1L]], doc$instance_id[[1L]])
    expect_false(identical(fc_mat$data_node[[1L]], "subset_blocks"))
    expect_true(
        !is.na(fc_mat$url_opendap[[1L]]) && nzchar(fc_mat$url_opendap[[1L]])
    )
    ep_mat <- ddb_read_table(store__conn(target_store), "extraction_plan")
    if ("calendar" %in% names(ep_mat)) {
        expect_identical(ep_mat$calendar[[1L]], "noleap")
    }
    target_store$close()

    spec_path <- file.path(root, "cmip6-spec.json")
    lock_path <- file.path(root, "cmip6-lock.json")
    spec <- shift_spec(clim, path = spec_path)
    lock <- shift_lock(clim, path = lock_path, spec = spec)
    expect_s3_class(spec, "shift_spec")
    expect_s3_class(lock, "shift_lock")
    expect_identical(spec$pipeline, "extract_cmip6")
    expect_identical(lock$pipeline, "extract_cmip6")
    expect_identical(lock$spec_sha256, repro__canonical_sha256(spec))
    repro_test__assert_no_abs_paths(spec, "cmip6_spec")
    repro_test__assert_no_abs_paths(lock, "cmip6_lock")

    expect_length(lock$inputs$cmip6_files, 1L)
    f_lock <- lock$inputs$cmip6_files[[1L]]
    expect_identical(f_lock$dataset_id, doc$dataset_id[[1L]])
    expect_identical(f_lock$tracking_id, track_id)
    expect_identical(f_lock$checksum, nc_sha)
    expect_identical(f_lock$checksum_type, "SHA256")
    expect_identical(f_lock$native_calendar, "noleap")
    expect_true(
        length(f_lock$access_candidates) >= 1L && !is.null(f_lock$used_replica)
    )

    nb <- lock$inputs$spatial_neighborhoods[[1L]]
    expect_identical(nb$site_id, "Singapore")
    expect_identical(nb$extraction_method, "bilinear")
    expect_identical(nb$native_calendar, "noleap")
    expect_length(nb$corners, 4L)
    expect_equal(
        sum(vapply(nb$corners, `[[`, numeric(1L), "weight")),
        1,
        tolerance = 1e-8
    )

    out1 <- lock$outputs[[1L]]
    expect_true(startsWith(out1$product_id, "extract_cmip6--"))
    expect_identical(out1$artifact_type, "parquet")
    expect_identical(out1$acquisition_status, "complete")
    expect_identical(out1$usability_status, "not_evaluated")
    expect_null(out1$qa)

    vr <- shift_verify(lock_path, dir = store_dir)
    expect_true(
        isTRUE(attr(vr, "all_valid")) &&
            all(vr$status == "ok") &&
            all(vr$readback_ok)
    )
    vr_store <- shift_verify(lock_path, store = store_dir, strict = TRUE)
    expect_true(
        isTRUE(attr(vr_store, "all_valid")) && all(vr_store$status == "ok")
    )
    vr_miss <- shift_verify(lock_path)
    expect_identical(vr_miss$status, "missing")
    expect_match(vr_miss$message, "store-relative")
})

test_that("Staged CMIP6 extraction_plan ShiftClimate exports valid Spec+Lock and passes shift_verify()", {
    root <- withr::local_tempdir("repro-cmip6-staged-")
    nc_path <- file.path(root, local_cmip6_nc_file(2050L, "tas"))
    write_local_cmip6_netcdf_fixture(nc_path, year = 2050L, variable_id = "tas")
    doc <- repro_test__cmip6_file_docs(
        nc_path,
        year = 2050L,
        data_node = "example.org",
        tracking_id = "hdl:21.14100/staged-track-1",
        version = 20200310L
    )
    shift_test__mock_collect(doc, new.env(parent = emptyenv()))

    store_dir <- file.path(root, "store")
    staged_files <- shift_collect(
        shift_request(
            project = "CMIP6",
            scenarios = "ssp585",
            variables = "tas",
            frequency = "day"
        ),
        store = store_dir,
        ui = shift_ui("none")
    )
    clim_staged <- shift_extract(
        staged_files,
        sites = shift_site("Singapore", lon = 103.98, lat = 1.37),
        periods = epw_morph_periods(`2050` = 2050L),
        time = c("2050-01-01T00:00:00Z", "2050-12-31T23:59:59Z"),
        extraction_method = "idw",
        ui = shift_ui("none")
    )

    spec <- shift_spec(clim_staged)
    lock <- shift_lock(clim_staged, spec = spec)
    expect_identical(spec$pipeline, "extract_cmip6")
    expect_identical(lock$pipeline, "extract_cmip6")
    expect_identical(spec$control$extraction_method, "idw")
    repro_test__assert_no_abs_paths(spec, "staged_spec")
    repro_test__assert_no_abs_paths(lock, "staged_lock")

    expect_length(lock$inputs$cmip6_files, 1L)
    expect_identical(
        lock$inputs$cmip6_files[[1L]]$tracking_id,
        "hdl:21.14100/staged-track-1"
    )
    expect_identical(
        lock$inputs$spatial_neighborhoods[[1L]]$extraction_method,
        "idw"
    )
    expect_true(length(lock$inputs$spatial_neighborhoods[[1L]]$corners) >= 4L)
    expect_length(lock$outputs, 1L)
    expect_identical(lock$outputs[[1L]]$artifact_type, "parquet")
    expect_identical(lock$outputs[[1L]]$acquisition_status, "complete")
    expect_identical(lock$outputs[[1L]]$usability_status, "not_evaluated")

    staged_lock_path <- file.path(root, "locks", "cmip6-staged-lock.json")
    shift_lock(clim_staged, path = staged_lock_path, spec = spec)
    vr <- shift_verify(lock, dir = store_dir)
    expect_true(isTRUE(attr(vr, "all_valid")) && all(vr$status == "ok"))
    vr_store <- shift_verify(staged_lock_path, store = store_dir, strict = TRUE)
    expect_true(
        isTRUE(attr(vr_store, "all_valid")) && all(vr_store$status == "ok")
    )
    vr_miss <- shift_verify(staged_lock_path)
    expect_identical(vr_miss$status, "missing")
    expect_match(vr_miss$message, "store-relative")
})

test_that("ERA5 reanalysis store persists grid_sources_json and extract_era5 exports valid Spec+Lock", {
    root <- withr::local_tempdir("repro-era5-extract-")
    store_dir <- file.path(root, "store")
    nc_path <- repro_test__write_era5_epw_nc(
        file.path(root, "era5_2001.nc"),
        year = 2001L,
        timezone = 8
    )
    site <- shift_site(
        "Guangzhou",
        lon = 113.30,
        lat = 23.10,
        metadata = list(timezone = 8, elevation = 41)
    )

    for (v in REANALYSIS_STORE_DEFAULT_VARIABLES) {
        rd <- repro_test__ingest_era5_var(
            store_dir,
            nc_path,
            site,
            v,
            2001L,
            paste0("req-", v),
            root
        )
        expect_equal(nrow(rd$grid_sources), 4L)
    }

    bundle <- reanalysis_store__read_epw_bundle(
        store_dir,
        site,
        2001L,
        "single_levels",
        "bilinear",
        "cds"
    )
    expect_true(
        is.data.frame(bundle$provenance$spatial$sources) &&
            nrow(bundle$provenance$spatial$sources) == 4L
    )
    expect_equal(
        sum(bundle$provenance$spatial$sources$weight),
        1,
        tolerance = 1e-8
    )

    clim_era <- shift_extract(
        shift_era5(
            years = 2001L,
            product = "single_levels",
            variables = "tas",
            frequency = "hour",
            access = "cds"
        ),
        sites = site,
        extraction_method = "bilinear",
        store = store_dir
    )
    spec <- shift_spec(clim_era)
    lock <- shift_lock(clim_era, spec = spec)
    expect_identical(spec$pipeline, "extract_era5")
    expect_identical(lock$pipeline, "extract_era5")
    expect_identical(spec$sources$reanalysis$dataset, "era5")
    expect_identical(spec$sources$reanalysis$product, "single_levels")
    expect_identical(spec$control$extraction_method, "bilinear")
    repro_test__assert_no_abs_paths(spec, "era5_extract_spec")
    repro_test__assert_no_abs_paths(lock, "era5_extract_lock")

    expect_identical(lock$inputs$reanalysis$product, "single_levels")
    expect_identical(lock$inputs$reanalysis$access, "cds")
    expect_true(length(lock$inputs$reanalysis$assets) >= 1L)
    expect_length(lock$inputs$spatial_neighborhoods[[1L]]$corners, 4L)
    expect_identical(lock$outputs[[1L]]$artifact_type, "parquet")
    expect_identical(lock$outputs[[1L]]$acquisition_status, "complete")
    expect_identical(lock$outputs[[1L]]$usability_status, "not_evaluated")
    expect_null(lock$outputs[[1L]]$qa)

    era_lock_dir <- file.path(root, "locks")
    era_lock_path <- file.path(era_lock_dir, "era5-extract-lock.json")
    era_lock_ext_dir <- shift_lock(
        clim_era,
        path = era_lock_path,
        spec = spec,
        output_dir = era_lock_dir
    )
    expect_true(startsWith(
        era_lock_ext_dir$outputs[[1L]]$path_hint,
        "extracts/"
    ))
    vr <- shift_verify(lock, dir = store_dir)
    expect_true(isTRUE(attr(vr, "all_valid")) && all(vr$status == "ok"))
    vr_store <- shift_verify(era_lock_path, store = store_dir, strict = TRUE)
    expect_true(
        isTRUE(attr(vr_store, "all_valid")) && all(vr_store$status == "ok")
    )
    vr_miss <- shift_verify(era_lock_path)
    expect_identical(vr_miss$status, "missing")
    expect_match(vr_miss$message, "store-relative")
})

test_that("shift_epw_reanalysis() persists QA/product_id/geopotential, exports valid Spec+Lock from table and dir, and passes shift_verify()", {
    root <- withr::local_tempdir("repro-era5-epw-")
    nc1 <- file.path(root, "nc-a", "era5_2001.nc")
    nc2 <- file.path(root, "nc-b", "era5_2001.nc")
    dir.create(dirname(nc1), recursive = TRUE)
    dir.create(dirname(nc2), recursive = TRUE)
    repro_test__write_era5_epw_nc(nc1, year = 2001L, timezone = 8)
    file.copy(nc1, nc2)

    site <- shift_site(
        "Guangzhou",
        lon = 113.30,
        lat = 23.10,
        metadata = list(timezone = 8, elevation = 41, country = "CHN")
    )
    out_dir1 <- file.path(root, "run-a")
    res1 <- shift_epw_reanalysis(
        shift_era5(2001L),
        site,
        dir = out_dir1,
        data = nc1,
        extraction_method = "bilinear"
    )
    res2 <- shift_epw_reanalysis(
        shift_era5(2001L),
        site,
        dir = file.path(root, "run-b"),
        data = nc2,
        extraction_method = "bilinear"
    )
    expect_null(attr(res1, "epwshiftr_pipeline", exact = TRUE))
    expect_null(attr(res1, "epwshiftr_dir", exact = TRUE))

    rec1 <- jsonlite::read_json(res1$receipt[[1L]], simplifyVector = FALSE)
    rec2 <- jsonlite::read_json(res2$receipt[[1L]], simplifyVector = FALSE)
    expect_identical(rec1$provenance$access, "local_netcdf")
    expect_true(startsWith(rec1$product_id, "reanalysis_epw--"))
    expect_identical(rec1$product_id, rec2$product_id)
    expect_identical(rec1$qa_status, "ok")
    expect_true(
        isTRUE(rec1$readback_verified) &&
            is.character(rec1$qa_json) &&
            nzchar(rec1$qa_json)
    )

    spec_tbl <- shift_spec(res1)
    lock_tbl <- shift_lock(res1, spec = spec_tbl)
    spec_dir <- shift_spec(out_dir1)
    lock_dir <- shift_lock(
        out_dir1,
        path = file.path(out_dir1, "lock.json"),
        spec_path = file.path(out_dir1, "spec.json")
    )
    expect_identical(spec_tbl$pipeline, "reanalysis_epw")
    expect_identical(
        repro__canonical_sha256(spec_tbl),
        repro__canonical_sha256(spec_dir)
    )
    expect_identical(lock_tbl$spec_sha256, lock_dir$spec_sha256)

    for (variant in list(
        res1[1L],
        as.data.frame(res1),
        data.table::copy(res1)
    )) {
        sv <- shift_spec(variant)
        lv <- shift_lock(variant, spec = sv)
        expect_identical(
            repro__canonical_sha256(sv),
            repro__canonical_sha256(spec_tbl)
        )
        expect_identical(lv$spec_sha256, lock_tbl$spec_sha256)
        expect_identical(
            lv$outputs[[1L]]$product_id,
            lock_tbl$outputs[[1L]]$product_id
        )
    }
    expect_identical(lock_tbl$inputs$reanalysis$access, "local_netcdf")
    expect_identical(lock_tbl$inputs$reanalysis$elevation_source, "explicit")
    expect_equal(lock_tbl$inputs$reanalysis$elevation_m, 41)
    expect_identical(
        lock_tbl$inputs$reanalysis$assets[[1L]]$filename_hint,
        "era5_2001.nc"
    )
    expect_length(lock_tbl$inputs$spatial_neighborhoods[[1L]]$corners, 4L)
    expect_identical(lock_tbl$outputs[[1L]]$product_id, rec1$product_id)
    expect_identical(lock_tbl$outputs[[1L]]$acquisition_status, "complete")
    expect_identical(lock_tbl$outputs[[1L]]$usability_status, "usable")
    expect_identical(lock_tbl$outputs[[1L]]$qa$status, "pass")
    expect_true(isTRUE(lock_tbl$outputs[[1L]]$qa$readback_verified))
    repro_test__assert_no_abs_paths(spec_tbl, "reanalysis_spec")
    repro_test__assert_no_abs_paths(lock_tbl, "reanalysis_lock")

    vr <- shift_verify(file.path(out_dir1, "lock.json"))
    expect_true(isTRUE(attr(vr, "all_valid")) && all(vr$status == "ok"))

    # local_bundle + below-freezing humidity warning -> usable_with_warnings
    begin <- as.POSIXct("2001-01-01", tz = "UTC") - 8 * 3600
    end <- as.POSIXct("2002-01-01", tz = "UTC") - 8 * 3600
    cold_bundle <- list(
        data = data.table::data.table(
            utc_time = seq(begin + 3600, end, by = 3600),
            tas = 263.15,
            tdps = 258.15,
            ps = 101325,
            uas = 2,
            vas = 1,
            rsds = 0,
            fdir = 0,
            rlds = 1080000,
            clt = 0.5,
            pr = 0.001
        ),
        units = c(
            tas = "K",
            tdps = "K",
            ps = "Pa",
            uas = "m s-1",
            vas = "m s-1",
            rsds = "J m-2",
            fdir = "J m-2",
            rlds = "J m-2",
            clt = "1",
            pr = "m"
        ),
        grid = list(latitude = 23.25, longitude = 113.25),
        interval_seconds = 3600,
        provenance = list(source = "cold-bundle-test")
    )
    cold_dir <- file.path(root, "run-cold")
    lock_cold <- shift_lock(shift_epw_reanalysis(
        shift_era5(2001L),
        site,
        dir = cold_dir,
        data = cold_bundle
    ))
    expect_identical(lock_cold$inputs$reanalysis$access, "local_bundle")
    expect_identical(lock_cold$outputs[[1L]]$acquisition_status, "complete")
    expect_identical(
        lock_cold$outputs[[1L]]$usability_status,
        "usable_with_warnings"
    )

    # Offline era5_geopotential provenance propagation
    geo_store <- file.path(root, "geo-store")
    geo_sha <- repro_test__sha("f")
    repro_test__seed_geopotential(geo_store, 23.10, 113.30, 50, geo_sha)
    res_geo <- shift_epw_reanalysis(
        shift_era5(2001L),
        shift_site(
            "GuangzhouGeo",
            lon = 113.30,
            lat = 23.10,
            metadata = list(timezone = 8)
        ),
        dir = file.path(root, "run-geo"),
        data = nc1,
        store = geo_store,
        elevation_source = "era5_geopotential"
    )
    expect_identical(
        jsonlite::read_json(
            res_geo$receipt[[1L]],
            simplifyVector = FALSE
        )$provenance$geopotential$asset_sha256,
        geo_sha
    )
    lock_geo <- shift_lock(res_geo)
    expect_identical(
        lock_geo$inputs$reanalysis$elevation_source,
        "era5_geopotential"
    )
    expect_identical(
        lock_geo$inputs$reanalysis$geopotential_asset_sha256,
        geo_sha
    )
    expect_equal(lock_geo$inputs$reanalysis$elevation_m, 50)

    # Receipt without QA fields (and absent EPW) must NOT fabricate QA pass
    no_qa_rec <- rec1
    no_qa_rec$qa_status <- no_qa_rec$readback_verified <- no_qa_rec$qa_json <- NULL
    era_epw__json(no_qa_rec, res1$receipt[[1L]])
    unlink(res1$epw[[1L]])
    lock_absent <- shift_lock(out_dir1)
    expect_null(lock_absent$outputs[[1L]]$qa)
    expect_identical(
        lock_absent$outputs[[1L]]$usability_status,
        "not_evaluated"
    )

    no_qa_rec$status <- "failed"
    era_epw__json(no_qa_rec, res1$receipt[[1L]])
    lock_failed <- shift_lock(out_dir1)
    expect_null(lock_failed$outputs[[1L]]$qa)
    expect_identical(lock_failed$outputs[[1L]]$acquisition_status, "failed")
    expect_identical(lock_failed$outputs[[1L]]$usability_status, "unusable")

    ext_ref <- list(list(id = "obs-1", kind = "station_archive"))
    lock_ref <- shift_lock(
        cold_dir,
        spec = shift_spec(cold_dir, external_references = ext_ref)
    )
    expect_length(lock_ref$external_references, 1L)
    expect_identical(lock_ref$external_references[[1L]]$id, "obs-1")
})

test_that("shift_epw_aggregate() exports unified product_id-keyed selection for 1 and N outputs, tmy/select_year/custom, and passes shift_verify()", {
    root <- withr::local_tempdir("repro-agg-epw-")
    in_dir <- file.path(root, "annual-epws")
    dir.create(in_dir, recursive = TRUE)
    years <- 2015:2018
    epw_files <- vapply(
        years,
        function(yr) {
            repro_test__write_annual_epw(
                file.path(in_dir, sprintf("Guangzhou_%d.epw", yr)),
                yr,
                offset = (yr - 2016.5) * 0.8
            )
        },
        character(1L)
    )

    # 1. Single-output TMY (< 10 years -> few_input_years warning -> usable_with_warnings)
    tmy_dir <- file.path(root, "agg-tmy")
    res_tmy <- suppressWarnings(shift_epw_aggregate(
        epw_files,
        method = epw_aggregate("tmy"),
        dir = tmy_dir,
        sites = "Guangzhou"
    ))
    expect_null(attr(res_tmy, "epwshiftr_pipeline", exact = TRUE))
    expect_null(attr(res_tmy, "epwshiftr_dir", exact = TRUE))

    rec_tmy <- jsonlite::read_json(
        res_tmy$receipt[[1L]],
        simplifyVector = FALSE
    )
    expect_true(is.list(rec_tmy$site) && is.null(rec_tmy$site_location))
    expect_identical(rec_tmy$site$id, "Guangzhou")
    expect_identical(rec_tmy$site$city, "Guangzhou")
    expect_equal(rec_tmy$site$latitude, 23.13)
    expect_equal(rec_tmy$site$longitude, 113.26)

    spec_tbl <- shift_spec(res_tmy)
    lock_tbl <- shift_lock(res_tmy, spec = spec_tbl)
    spec_dir <- shift_spec(tmy_dir)
    lock_dir <- shift_lock(
        tmy_dir,
        path = file.path(tmy_dir, "lock.json"),
        spec_path = file.path(tmy_dir, "spec.json")
    )
    expect_identical(spec_tbl$pipeline, "aggregate_epw")
    expect_identical(
        repro__canonical_sha256(spec_tbl),
        repro__canonical_sha256(spec_dir)
    )
    expect_identical(lock_tbl$spec_sha256, lock_dir$spec_sha256)

    for (variant in list(
        res_tmy[1L],
        as.data.frame(res_tmy),
        data.table::copy(res_tmy)
    )) {
        sv <- shift_spec(variant)
        lv <- shift_lock(variant, spec = sv)
        expect_identical(
            repro__canonical_sha256(sv),
            repro__canonical_sha256(spec_tbl)
        )
        expect_identical(lv$spec_sha256, lock_tbl$spec_sha256)
        expect_identical(
            lv$outputs[[1L]]$product_id,
            lock_tbl$outputs[[1L]]$product_id
        )
    }
    expect_length(lock_tbl$inputs$input_epws, 4L)
    expect_identical(
        lock_tbl$inputs$input_epws[[1L]]$filename_hint,
        "Guangzhou_2015.epw"
    )

    # Wave A (#64/#65): unified product_id-keyed selection shape for 1-output runs
    agg_pid <- lock_tbl$outputs[[1L]]$product_id
    agg_exec <- lock_tbl$resolved_execution$aggregate
    expect_identical(agg_exec$method, "tmy")
    expect_identical(names(agg_exec$selected_years), agg_pid)
    expect_identical(names(agg_exec$selected_years[[agg_pid]]), month.abb)
    expect_true(all(unlist(agg_exec$selected_years[[agg_pid]]) %in% years))
    expect_identical(names(agg_exec$selected_months), agg_pid)
    expect_length(agg_exec$selected_months[[agg_pid]], 12L)
    expect_identical(
        vapply(agg_exec$selected_months[[agg_pid]], `[[`, integer(1L), "month"),
        seq_len(12L)
    )

    expect_identical(lock_tbl$outputs[[1L]]$acquisition_status, "complete")
    expect_identical(
        lock_tbl$outputs[[1L]]$usability_status,
        "usable_with_warnings"
    )
    repro_test__assert_no_abs_paths(spec_tbl, "agg_tmy_spec")
    repro_test__assert_no_abs_paths(lock_tbl, "agg_tmy_lock")
    vr_tmy <- shift_verify(file.path(tmy_dir, "lock.json"))
    expect_true(isTRUE(attr(vr_tmy, "all_valid")) && all(vr_tmy$status == "ok"))

    # 2. Multi-output TMY (2 sites) uses identical product_id-keyed selection shape
    sh_dir <- file.path(root, "annual-shanghai")
    dir.create(sh_dir, recursive = TRUE)
    sh_files <- vapply(
        years,
        function(yr) {
            repro_test__write_annual_epw(
                file.path(sh_dir, sprintf("Shanghai_%d.epw", yr)),
                yr,
                city = "Shanghai",
                lat = 31.23,
                lon = 121.47,
                elev = 12,
                offset = (yr - 2016.5) * 0.6
            )
        },
        character(1L)
    )
    multi_dir <- file.path(root, "agg-multi")
    multi_tbl <- data.frame(
        site = c(
            rep("Guangzhou", length(epw_files)),
            rep("Shanghai", length(sh_files))
        ),
        year = c(years, years),
        epw = c(epw_files, sh_files),
        stringsAsFactors = FALSE
    )
    res_multi <- suppressWarnings(shift_epw_aggregate(
        multi_tbl,
        method = epw_aggregate("tmy"),
        dir = multi_dir
    ))
    expect_equal(nrow(res_multi), 2L)
    lock_multi <- shift_lock(
        res_multi,
        path = file.path(multi_dir, "lock.json")
    )
    multi_pids <- sort(vapply(
        lock_multi$outputs,
        `[[`,
        character(1L),
        "product_id"
    ))
    multi_exec <- lock_multi$resolved_execution$aggregate
    expect_identical(names(multi_exec$selected_years), multi_pids)
    expect_identical(names(multi_exec$selected_months), multi_pids)
    for (pid in multi_pids) {
        expect_identical(names(multi_exec$selected_years[[pid]]), month.abb)
        expect_true(all(unlist(multi_exec$selected_years[[pid]]) %in% years))
        expect_length(multi_exec$selected_months[[pid]], 12L)
        expect_identical(
            vapply(
                multi_exec$selected_months[[pid]],
                `[[`,
                integer(1L),
                "month"
            ),
            seq_len(12L)
        )
    }
    vr_multi <- shift_verify(file.path(multi_dir, "lock.json"))
    expect_true(
        isTRUE(attr(vr_multi, "all_valid")) && all(vr_multi$status == "ok")
    )

    # 3. select_year (usable) & 4. custom function (fn_hash + tamper + absent QA)
    sel_dir <- file.path(root, "agg-select-year")
    res_sel <- shift_epw_aggregate(
        epw_files,
        method = epw_aggregate(
            "select_year",
            metric = "mean_dry_bulb",
            quantile = 0.5
        ),
        dir = sel_dir,
        sites = "Guangzhou"
    )
    lock_sel <- shift_lock(res_sel, path = file.path(sel_dir, "lock.json"))
    expect_identical(
        lock_sel$resolved_execution$aggregate$method,
        "select_year"
    )
    expect_identical(lock_sel$outputs[[1L]]$usability_status, "usable")
    expect_true(isTRUE(attr(
        shift_verify(file.path(sel_dir, "lock.json")),
        "all_valid"
    )))

    custom_dir <- file.path(root, "agg-custom")
    custom_fn <- function(years_dt, meta) {
        data.frame(
            month = seq_len(12L),
            source_year = rep.int(as.integer(meta$input_years[[1L]]), 12L),
            stringsAsFactors = FALSE
        )
    }
    res_custom <- shift_epw_aggregate(
        epw_files,
        method = epw_aggregate("custom", id = "first_year", fn = custom_fn),
        dir = custom_dir,
        sites = "Guangzhou"
    )
    lock_custom <- shift_lock(
        res_custom,
        path = file.path(custom_dir, "lock.json")
    )
    expect_identical(lock_custom$resolved_execution$aggregate$method, "custom")
    expect_identical(lock_custom$resolved_execution$aggregate$id, "first_year")
    expect_true(
        is.character(lock_custom$resolved_execution$aggregate$fn_hash) &&
            nzchar(lock_custom$resolved_execution$aggregate$fn_hash)
    )
    repro_test__assert_no_abs_paths(lock_custom, "agg_custom_lock")
    expect_true(isTRUE(attr(
        shift_verify(file.path(custom_dir, "lock.json")),
        "all_valid"
    )))

    writeLines("tampered", res_custom$epw[[1L]])
    vr_bad <- shift_verify(file.path(custom_dir, "lock.json"))
    expect_false(isTRUE(attr(vr_bad, "all_valid")))
    expect_true(vr_bad$status[[1L]] %in% c("size_mismatch", "sha256_mismatch"))

    rec_custom <- jsonlite::read_json(
        res_custom$receipt[[1L]],
        simplifyVector = FALSE
    )
    rec_custom$qa_status <- rec_custom$readback_verified <- rec_custom$qa_json <- NULL
    state__write_json_atomic(
        rec_custom,
        res_custom$receipt[[1L]],
        auto_unbox = TRUE,
        pretty = TRUE,
        null = "null"
    )
    unlink(res_custom$epw[[1L]])
    lock_agg_absent <- shift_lock(
        custom_dir,
        spec = shift_spec(
            custom_dir,
            external_references = list(list(
                id = "agg-ext-1",
                kind = "study_registry"
            ))
        )
    )
    expect_null(lock_agg_absent$outputs[[1L]]$qa)
    expect_identical(
        lock_agg_absent$outputs[[1L]]$usability_status,
        "not_evaluated"
    )
    expect_identical(lock_agg_absent$external_references[[1L]]$id, "agg-ext-1")
})

test_that("Old-DB / 0-row schema safety holds for subset_sources and reanalysis_series migrations", {
    root <- withr::local_tempdir("repro-old-db-")
    conn <- ddb_connect(file.path(root, "old-subset.duckdb"), read_only = FALSE)
    on.exit(
        if (ddb_is_valid(conn)) try(ddb_disconnect(conn), silent = TRUE),
        add = TRUE
    )
    ddb_exec(
        conn,
        "CREATE TABLE subset_sources (source_key VARCHAR PRIMARY KEY, logical_id VARCHAR, source_id VARCHAR, experiment_id VARCHAR, variant_label VARCHAR, grid_label VARCHAR, table_id VARCHAR, frequency VARCHAR, variable_id VARCHAR, activity_id VARCHAR, institution_id VARCHAR, version VARCHAR, filename VARCHAR, datetime_start VARCHAR, datetime_end VARCHAR, url_download VARCHAR, acquisition_method VARCHAR)"
    )
    empty_s <- subset_store__read_sources(conn)
    expect_equal(nrow(empty_s), 0L)
    expect_true(all(
        c("dataset_id", "instance_id", "tracking_id", "calendar") %in%
            names(empty_s)
    ))

    ddb_exec(
        conn,
        "INSERT INTO subset_sources (source_key, source_id, variable_id) VALUES ('sk1', 'EC-Earth3', 'tas')"
    )
    old_row <- subset_store__read_sources(conn, "sk1")
    expect_true(
        nrow(old_row) == 1L &&
            is.na(old_row$tracking_id[[1L]]) &&
            is.na(old_row$calendar[[1L]])
    )

    subset_store__ensure_table(conn, "subset_sources")
    subset_store__record_sources(
        conn,
        data.table::data.table(
            source_key = "sk1",
            tracking_id = "hdl:21.14100/migrated",
            calendar = "360_day"
        )
    )
    migrated <- subset_store__read_sources(conn, "sk1")
    expect_identical(migrated$tracking_id[[1L]], "hdl:21.14100/migrated")
    expect_identical(migrated$calendar[[1L]], "360_day")
    expect_identical(migrated$source_id[[1L]], "EC-Earth3")
    ddb_disconnect(conn)

    re_dir <- file.path(root, "old-re")
    dir.create(file.path(re_dir, "reanalysis"), recursive = TRUE)
    rconn <- ddb_connect(reanalysis_store__db_path(re_dir), read_only = FALSE)
    on.exit(
        if (ddb_is_valid(rconn)) try(ddb_disconnect(rconn), silent = TRUE),
        add = TRUE
    )
    ddb_exec(
        rconn,
        "CREATE TABLE reanalysis_meta (key VARCHAR PRIMARY KEY, value VARCHAR, updated_at TIMESTAMP)"
    )
    ddb_exec(
        rconn,
        "INSERT INTO reanalysis_meta VALUES ('schema_version', '1', CURRENT_TIMESTAMP)"
    )
    ddb_exec(
        rconn,
        "CREATE TABLE reanalysis_series (series_id VARCHAR PRIMARY KEY, site_id VARCHAR, lon DOUBLE, lat DOUBLE, product VARCHAR, access VARCHAR, extraction_method VARCHAR, variable_id VARCHAR, year INTEGER, utc_start TIMESTAMP, utc_end TIMESTAMP, units VARCHAR, grid_lat DOUBLE, grid_lon DOUBLE, grid_dist_km DOUBLE, parquet_path VARCHAR, asset_sha256 VARCHAR, created_at TIMESTAMP)"
    )
    reanalysis_store__init_schema(rconn)
    expect_true(
        "grid_sources_json" %in%
            names(ddb_query(
                rconn,
                "SELECT * FROM reanalysis_series WHERE FALSE"
            ))
    )
    ddb_disconnect(rconn)
})

test_that("subset_adapter__materialize_to_store() propagates real remote OPeNDAP data_node and url_opendap", {
    root <- withr::local_tempdir("repro-subset-mat-replica-")
    nc_path <- file.path(
        root,
        "tas_Amon_EC-Earth3_ssp585_r1i1p1f1_gr_205001-205012.nc"
    )
    write_local_cmip6_netcdf_fixture(
        nc_path,
        year = 2050L,
        variable_id = "tas",
        calendar = "noleap",
        frequency = "mon"
    )
    track_id <- "hdl:21.14100/subset-mat-replica-001"
    remote_dap <- paste0(
        "https://esgf-node.llnl.gov/thredds/dodsC/cmip6/",
        basename(nc_path)
    )
    doc <- repro_test__cmip6_file_docs(
        nc_path,
        year = 2050L,
        frequency = "mon",
        data_node = "esgf-node.llnl.gov",
        tracking_id = track_id,
        version = 20200310L
    )
    shift_test__mock_collect(doc, new.env(parent = emptyenv()))

    store_dir <- file.path(root, "src-store")
    site <- shift_site("Singapore", lon = 103.98, lat = 1.37)
    withr::local_options(epwshiftr.workers.cmip6 = 1L)
    shift_extract(
        shift_cmip6(
            model = "EC-Earth3",
            scenarios = "ssp585",
            member = "r1i1p1f1",
            grid = "gr",
            frequency = "mon"
        ),
        sites = site,
        years = list(ssp585 = 2050L),
        variables = "tas",
        extraction_method = "bilinear",
        acquisition = "http",
        store = store_dir,
        ui = shift_ui("none")
    )

    src_conn <- ddb_connect(
        file.path(store_dir, "manifest.duckdb"),
        read_only = FALSE
    )
    on.exit(
        if (ddb_is_valid(src_conn)) {
            try(ddb_disconnect(src_conn), silent = TRUE)
        },
        add = TRUE
    )
    ddb_exec(
        src_conn,
        "UPDATE subset_sources SET acquisition_method = 'opendap'"
    )
    ddb_exec(
        src_conn,
        sprintf(
            "UPDATE subset_blocks SET url = %s, data_node = 'esgf-node.llnl.gov'",
            ddb_literal(src_conn, remote_dap)
        )
    )
    ddb_exec(
        src_conn,
        sprintf(
            "UPDATE subset_candidates SET url = %s, data_node = 'esgf-node.llnl.gov'",
            ddb_literal(src_conn, remote_dap)
        )
    )
    ddb_disconnect(src_conn)

    target_store <- EsgStore$new(file.path(root, "target-store"))
    on.exit(try(target_store$close(), silent = TRUE), add = TRUE)
    mat <- subset_adapter__materialize_to_store(
        source_store = store_dir,
        target_store = target_store,
        site = site,
        experiments = "ssp585",
        variables = "tas",
        years = 2050L,
        spatial_method = "bilinear"
    )
    expect_true(isTRUE(mat$complete) && length(mat$matched_keys) == 1L)
    fc_mat <- ddb_read_table(store__conn(target_store), "file_catalog")
    expect_identical(fc_mat$data_node[[1L]], "esgf-node.llnl.gov")
    expect_identical(fc_mat$url_opendap[[1L]], remote_dap)
    expect_identical(fc_mat$tracking_id[[1L]], track_id)
    expect_identical(fc_mat$dataset_id[[1L]], doc$dataset_id[[1L]])
    expect_identical(
        ddb_read_table(store__conn(target_store), "extraction_plan")$calendar[[
            1L
        ]],
        "noleap"
    )
    target_store$close()
})

test_that("Multi-site reanalysis_epw Lock preserves per-site elevation, geopotential, and spatial provenance in inputs$reanalysis$sites", {
    root <- withr::local_tempdir("repro-era5-multisite-")
    nc_a <- repro_test__write_era5_epw_nc(
        file.path(root, "era5_siteA_2001.nc"),
        2001L,
        8,
        latitude = c(23.0, 23.25),
        longitude = c(113.25, 113.5)
    )
    nc_b <- repro_test__write_era5_epw_nc(
        file.path(root, "era5_siteB_2001.nc"),
        2001L,
        8,
        latitude = c(31.0, 31.25),
        longitude = c(121.25, 121.5)
    )

    geo_store <- file.path(root, "geo-store")
    geo_sha_b <- repro_test__sha("e")
    repro_test__seed_geopotential(geo_store, 31.10, 121.30, 120, geo_sha_b)

    res <- shift_epw_reanalysis(
        shift_era5(2001L),
        sites = list(
            shift_site(
                "Guangzhou",
                lon = 113.30,
                lat = 23.10,
                metadata = list(timezone = 8, elevation = 41, country = "CHN")
            ),
            shift_site(
                "Shanghai",
                lon = 121.30,
                lat = 31.10,
                metadata = list(timezone = 8, country = "CHN")
            )
        ),
        dir = file.path(root, "run-multi"),
        data = list(Guangzhou = nc_a, Shanghai = nc_b),
        extraction_method = "bilinear",
        store = geo_store,
        elevation_source = "era5_geopotential"
    )
    expect_true(nrow(res) == 2L && all(res$status == "complete"))
    spec <- shift_spec(res)
    lock <- shift_lock(res, spec = spec)
    repro_test__assert_no_abs_paths(spec, "multisite_spec")
    repro_test__assert_no_abs_paths(lock, "multisite_lock")

    expect_null(spec$control$elevation_source)
    expect_null(lock$inputs$reanalysis$elevation_source)
    expect_null(lock$inputs$reanalysis$elevation_m)
    expect_null(lock$inputs$reanalysis$geopotential_asset_sha256)
    expect_null(lock$inputs$reanalysis$spatial)

    re_sites <- lock$inputs$reanalysis$sites
    site_ids <- vapply(re_sites, `[[`, character(1L), "site_id")
    expect_setequal(site_ids, c("Guangzhou", "Shanghai"))
    entry_a <- re_sites[[match("Guangzhou", site_ids)]]
    entry_b <- re_sites[[match("Shanghai", site_ids)]]
    expect_identical(entry_a$elevation_source, "explicit")
    expect_equal(entry_a$elevation_m, 41)
    expect_null(entry_a$geopotential_asset_sha256)
    expect_equal(
        c(entry_a$spatial$grid$latitude, entry_a$spatial$grid$longitude),
        c(23.10, 113.30)
    )

    expect_identical(entry_b$elevation_source, "era5_geopotential")
    expect_equal(entry_b$elevation_m, 120)
    expect_identical(entry_b$geopotential_asset_sha256, geo_sha_b)
    expect_equal(
        c(entry_b$spatial$grid$latitude, entry_b$spatial$grid$longitude),
        c(31.10, 121.30)
    )
})

test_that("Staged extract_cmip6 includes sibling esg_file replicas and resolves used_replica from source_lineage", {
    root <- withr::local_tempdir("repro-cmip6-staged-replicas-")
    nc_path <- file.path(root, local_cmip6_nc_file(2050L, "tas"))
    write_local_cmip6_netcdf_fixture(nc_path, year = 2050L, variable_id = "tas")

    url_node_b <- paste0(
        "https://node-b.example.org/thredds/dodsC/",
        basename(nc_path)
    )
    primary_doc <- repro_test__cmip6_file_docs(
        nc_path,
        year = 2050L,
        data_node = "node-a.example.org",
        tracking_id = "hdl:21.14100/staged-replica-track-1",
        version = 20200310L
    )
    sibling_doc <- repro_test__cmip6_file_docs(
        nc_path,
        year = 2050L,
        data_node = "node-b.example.org",
        tracking_id = "hdl:21.14100/staged-replica-track-1",
        version = 20200310L,
        replica = TRUE,
        opendap_url = url_node_b,
        include_download = FALSE,
        master_suffix = ".replica-b"
    )
    shift_test__mock_collect(primary_doc, new.env(parent = emptyenv()))

    store_dir <- file.path(root, "store")
    staged_files <- shift_collect(
        shift_request(
            project = "CMIP6",
            scenarios = "ssp585",
            variables = "tas",
            frequency = "day"
        ),
        store = store_dir,
        ui = shift_ui("none")
    )
    clim_staged <- shift_extract(
        staged_files,
        sites = shift_site("Singapore", lon = 103.98, lat = 1.37),
        periods = epw_morph_periods(`2050` = 2050L),
        time = c("2050-01-01T00:00:00Z", "2050-12-31T23:59:59Z"),
        extraction_method = "idw",
        ui = shift_ui("none")
    )

    st <- EsgStore$new(store_dir, create = FALSE)
    on.exit(try(st$close(), silent = TRUE), add = TRUE)
    st$add_files(esgf_test__file_result(sibling_doc))
    conn <- store__conn(st)
    ext_res <- store_catalog__read_in(
        conn,
        "extraction_result",
        "plan_id",
        clim_staged@ids$plan_id
    )
    expect_equal(nrow(ext_res), 1L)
    lineage_meta <- as.character(jsonlite::toJSON(
        list(
            plan_id = clim_staged@ids$plan_id[[1L]],
            year = 2050L,
            source_lineage = list(
                access_method = "opendap",
                target = url_node_b,
                data_node = "node-b.example.org"
            )
        ),
        auto_unbox = TRUE,
        null = "null"
    ))
    ddb_exec(
        conn,
        sprintf(
            "UPDATE artifact SET metadata_json = %s WHERE artifact_id = %s",
            ddb_literal(conn, lineage_meta),
            ddb_literal(conn, ext_res$artifact_id[[1L]])
        )
    )
    st$close()

    lock <- shift_lock(clim_staged)
    expect_length(lock$inputs$cmip6_files, 1L)
    f_lock <- lock$inputs$cmip6_files[[1L]]
    cand_nodes <- vapply(
        f_lock$access_candidates,
        function(r) state__coalesce(r$data_node, ""),
        character(1L)
    )
    expect_true(
        "node-a.example.org" %in%
            cand_nodes &&
            "node-b.example.org" %in% cand_nodes
    )
    expect_identical(f_lock$used_replica$data_node, "node-b.example.org")
    expect_identical(f_lock$used_replica$url, url_node_b)
    expect_identical(f_lock$used_replica$protocol, "opendap")
})

test_that("extract_era5 Lock does NOT leak unrelated cached reanalysis_assets from other sites or years", {
    root <- withr::local_tempdir("repro-era5-no-leak-")
    store_dir <- file.path(root, "store")
    write_tas <- function(name, year, base_k, lat, lon) {
        hours <- repro_test__era5_hours(year, 8)
        write_test_era_netcdf(
            path = file.path(root, name),
            variable = "t2m",
            values = array(
                base_k,
                dim = c(length(lon), length(lat), length(hours))
            ),
            time = hours,
            latitude = lat,
            longitude = lon,
            units = "K"
        )
    }
    nc_a_2001 <- write_tas(
        "era5_gz_2001.nc",
        2001L,
        295.15,
        c(23.0, 23.25),
        c(113.25, 113.5)
    )
    nc_a_2002 <- write_tas(
        "era5_gz_2002.nc",
        2002L,
        296.15,
        c(23.0, 23.25),
        c(113.25, 113.5)
    )
    nc_b_2001 <- write_tas(
        "era5_sh_2001.nc",
        2001L,
        291.15,
        c(31.0, 31.25),
        c(121.25, 121.5)
    )

    sha_a_2001 <- state__checksum_file(nc_a_2001, "sha256")
    sha_a_2002 <- state__checksum_file(nc_a_2002, "sha256")
    sha_b_2001 <- state__checksum_file(nc_b_2001, "sha256")
    expect_false(
        identical(sha_a_2001, sha_a_2002) || identical(sha_a_2001, sha_b_2001)
    )

    site_a <- shift_site(
        "Guangzhou",
        lon = 113.30,
        lat = 23.10,
        metadata = list(timezone = 8, elevation = 41)
    )
    site_b <- shift_site(
        "Shanghai",
        lon = 121.30,
        lat = 31.10,
        metadata = list(timezone = 8, elevation = 12)
    )
    repro_test__ingest_era5_var(
        store_dir,
        nc_a_2001,
        site_a,
        "tas",
        2001L,
        "req-gz-2001",
        root
    )
    repro_test__ingest_era5_var(
        store_dir,
        nc_a_2002,
        site_a,
        "tas",
        2002L,
        "req-gz-2002",
        root
    )
    repro_test__ingest_era5_var(
        store_dir,
        nc_b_2001,
        site_b,
        "tas",
        2001L,
        "req-sh-2001",
        root
    )

    clim_gz_2001 <- shift_extract(
        shift_era5(
            years = 2001L,
            product = "single_levels",
            variables = "tas",
            frequency = "hour",
            access = "cds"
        ),
        sites = site_a,
        extraction_method = "bilinear",
        store = store_dir
    )
    lock <- shift_lock(clim_gz_2001)
    repro_test__assert_no_abs_paths(lock, "era5_no_leak_lock")

    asset_shas <- vapply(
        lock$inputs$reanalysis$assets,
        `[[`,
        character(1L),
        "sha256"
    )
    expect_identical(asset_shas, sha_a_2001)
    expect_false(sha_a_2002 %in% asset_shas || sha_b_2001 %in% asset_shas)
})

# vim: fdm=marker :
