# Shared reproducible workflow fixtures for test-repro-*.R suites.
# Delegates physical NetCDF, ESGF, ERA5, and EPW creation to helper-*.R seams.

# repro_test__sha {{{
repro_test__sha <- function(ch = "a") strrep(ch, 64L)
# }}}

# repro_test__empty_obj {{{
repro_test__empty_obj <- function() stats::setNames(list(), character())
# }}}

# repro_test__json_roundtrip {{{
repro_test__json_roundtrip <- function(x) {
    txt <- jsonlite::toJSON(x, auto_unbox = TRUE, null = "null", na = "null")
    jsonlite::fromJSON(txt, simplifyVector = FALSE)
}
# }}}

# repro_test__site {{{
repro_test__site <- function(epw_hint = "baselines/chongqing.epw") {
    list(
        id = "chongqing",
        label = "Chongqing",
        lon = 106.55,
        lat = 29.56,
        timezone = 8,
        elevation = 259.1,
        elevation_source = "epw",
        city = "Chongqing",
        state = "CQ",
        country = "CHN",
        wmo_number = "575160",
        epw_hint = epw_hint,
        epw_sha256 = repro_test__sha("1"),
        metadata = list(climate_zone = "3A")
    )
}
# }}}

# repro_test__ext_refs {{{
repro_test__ext_refs <- function() {
    list(list(
        id = "obs_station_registry",
        kind = "station_archive",
        title = "City station observation archive",
        uri = "https://example.org/datasets/stations-v1",
        version = "1.0.0",
        sha256 = repro_test__sha("f"),
        description = "External non-executable reference.",
        metadata = list(source = "CMA")
    ))
}
# }}}

# repro_test__env {{{
repro_test__env <- function() {
    list(
        epwshiftr_version = "0.1.4.9001",
        source_commit = NULL,
        r_version = "4.4.0",
        platform = "aarch64-apple-darwin20",
        os = "darwin20",
        arch = "aarch64",
        dependencies = list(
            collapse = "2.1.0",
            RNetCDF = "2.9-2",
            duckdb = "1.1.3",
            data.table = "1.16.0"
        )
    )
}
# }}}

# repro_test__cmip6_file {{{
repro_test__cmip6_file <- function() {
    rep1 <- list(
        data_node = "esgf-data.ucar.edu",
        protocol = "opendap",
        url = "https://esgf-data.ucar.edu/thredds/dodsC/tas_day_BCC-CSM2-MR.nc",
        replica = FALSE,
        latest = TRUE,
        retracted = FALSE,
        priority = 1L,
        used = TRUE
    )
    list(
        file_key = "cmip6-file-01",
        dataset_id = "CMIP6.ScenarioMIP.BCC.BCC-CSM2-MR.ssp585.r1i1p1f1.day.tas.gn.v20190318",
        instance_id = "CMIP6.ScenarioMIP.BCC.BCC-CSM2-MR.ssp585.r1i1p1f1.day.tas.gn.v20190318.tas.nc",
        master_id = "CMIP6.ScenarioMIP.BCC.BCC-CSM2-MR.ssp585.r1i1p1f1.day.tas.gn.tas.nc",
        version = "20190318",
        filename = "tas_day_BCC-CSM2-MR_ssp585_r1i1p1f1_gn_20400101-20691231.nc",
        tracking_id = "hdl:21.14100/abc-123",
        checksum = repro_test__sha("2"),
        checksum_type = "SHA256",
        size = 1048576L,
        variable_id = "tas",
        table_id = "day",
        frequency = "day",
        source_id = "BCC-CSM2-MR",
        experiment_id = "ssp585",
        variant_label = "r1i1p1f1",
        grid_label = "gn",
        time_start = "2040-01-01",
        time_end = "2069-12-31",
        native_calendar = "365_day",
        access_candidates = list(rep1),
        used_replica = rep1
    )
}
# }}}

# repro_test__neighborhood {{{
repro_test__neighborhood <- function(site_id = "chongqing") {
    corners <- Map(
        function(role, lon, lat, elev, dist) {
            list(
                role = role,
                grid_lon = lon,
                grid_lat = lat,
                grid_elevation_m = elev,
                grid_dist_km = dist,
                weight = 0.25
            )
        },
        c("sw", "se", "nw", "ne"),
        c(106.25, 107.5, 106.25, 107.5),
        c(29.0, 29.0, 30.0, 30.0),
        c(250.0, 310.0, 280.0, 340.0),
        c(68.4, 112.0, 56.2, 104.5),
        USE.NAMES = FALSE
    )
    list(
        site_id = site_id,
        variable_id = "tas",
        source_key = "cmip6-file-01",
        extraction_method = "bilinear",
        target_lon = 106.55,
        target_lat = 29.56,
        native_calendar = "365_day",
        corners = corners
    )
}
# }}}

# repro_test__reanalysis_input {{{
repro_test__reanalysis_input <- function(access = "cds") {
    list(
        product = "single_levels",
        access = access,
        dataset_id = "reanalysis-era5-single-levels",
        extraction_method = "bilinear",
        elevation_source = "era5_geopotential",
        elevation_m = 261.4,
        geopotential_asset_sha256 = repro_test__sha("3"),
        spatial = list(grid_lon = 106.5, grid_lat = 29.5),
        assets = list(list(
            role = "hourly_single_levels",
            filename_hint = "reanalysis/era5_2020.nc",
            sha256 = repro_test__sha("4"),
            bytes = 4096L,
            request_hash = "reqhash01"
        ))
    )
}
# }}}

# repro_test__spec {{{
repro_test__spec <- function(pipeline) {
    base <- list(
        `$schema` = "https://ideas-lab-nus.github.io/epwshiftr/schemas/spec-1.0.0.json",
        schema_version = "1.0.0",
        pipeline = pipeline,
        sites = list(repro_test__site()),
        control = list(
            strict = TRUE,
            allow_partial = FALSE,
            extraction_method = "bilinear",
            output_layout = "nested",
            download = "auto"
        ),
        external_references = repro_test__ext_refs()
    )
    extra <- switch(
        pipeline,
        future_epw = list(
            sources = list(
                cmip6 = list(
                    provider = "cmip6",
                    model = list("BCC-CSM2-MR"),
                    scenarios = list("ssp585"),
                    member = list("r1i1p1f1"),
                    grid = "gn",
                    frequency = "day",
                    table = "day",
                    common = TRUE
                ),
                reanalysis = NULL
            ),
            periods = list(`2050s` = list(2040L, 2069L)),
            transforms = list(list(
                scale = "monthly",
                method = "morph",
                reconstruction = NULL,
                options = repro_test__empty_obj()
            )),
            reference = list(
                mode = "historical",
                periods = list(baseline = list(1995L, 2014L)),
                experiment = "historical"
            ),
            calibration = NULL,
            aggregate = list(method = "tmy", boundary_smoothing_hours = 6L)
        ),
        extract_cmip6 = list(
            sources = list(
                cmip6 = list(
                    provider = "cmip6",
                    model = list("BCC-CSM2-MR"),
                    scenarios = list("ssp245"),
                    variables = list("tas", "hurs"),
                    frequency = list("day"),
                    acquisition = "subset_blocks"
                )
            ),
            periods = list(2040L, 2041L),
            transforms = NULL,
            reference = NULL,
            calibration = NULL,
            aggregate = NULL
        ),
        extract_era5 = list(
            sources = list(
                reanalysis = list(
                    dataset = "era5",
                    product = "single_levels",
                    variables = list("tas", "hurs"),
                    frequency = "1hr",
                    access = "arco"
                )
            ),
            periods = list(2020L, 2021L),
            transforms = NULL,
            reference = NULL,
            calibration = NULL,
            aggregate = NULL
        ),
        reanalysis_epw = {
            base$control <- list(
                extraction_method = "bilinear",
                leap_day = "drop",
                start_day = "calendar",
                precipitation = "total_water_equivalent",
                elevation_source = "era5_geopotential"
            )
            list(
                sources = list(
                    reanalysis = list(
                        dataset = "era5",
                        product = "single_levels",
                        access = "cds"
                    )
                ),
                periods = list(2020L),
                transforms = NULL,
                reference = NULL,
                calibration = NULL,
                aggregate = NULL
            )
        },
        aggregate_epw = list(
            sources = list(
                input_epws = list(
                    list(
                        site_id = "chongqing",
                        year = 2020L,
                        path_hint = "annual/cq_2020.epw",
                        sha256 = repro_test__sha("5")
                    ),
                    list(
                        site_id = "chongqing",
                        year = 2021L,
                        path_hint = "annual/cq_2021.epw",
                        sha256 = repro_test__sha("6")
                    )
                )
            ),
            periods = NULL,
            transforms = NULL,
            reference = NULL,
            calibration = NULL,
            aggregate = list(
                method = "tmy3",
                weights = list(dry_bulb_temperature = 0.5),
                boundary_smoothing_hours = 6L
            )
        ),
        stop("Unknown test pipeline: ", pipeline, call. = FALSE)
    )
    c(base, extra)
}
# }}}

# repro_test__output_for_file {{{
repro_test__output_for_file <- function(
    path = NULL,
    path_hint,
    product_id,
    pipeline = "future_epw",
    artifact_type = "epw",
    site_id = "singapore",
    acquisition_status = "complete",
    usability_status = "usable",
    qa = list(
        status = "pass",
        readback_verified = TRUE,
        warning_count = 0L,
        abnormal_replaced = 0L,
        physical_issues = 0L,
        summary = list(row_count = 8760L)
    ),
    file_size = NULL,
    sha256 = NULL,
    case_id = NULL,
    dimensions = list(site_id = site_id),
    created_at = "2026-12-09T18:50:00Z"
) {
    if (is.null(file_size)) {
        file_size <- as.integer(file.info(path)$size)
    }
    if (is.null(sha256)) {
        sha256 <- state__checksum_file(path, "sha256")
    }
    list(
        product_id = product_id,
        pipeline = pipeline,
        artifact_type = artifact_type,
        case_id = case_id,
        site_id = site_id,
        dimensions = dimensions,
        baseline_epw_sha256 = if (identical(pipeline, "future_epw")) {
            repro_test__sha("b")
        } else {
            NULL
        },
        path_hint = path_hint,
        file_size = file_size,
        sha256 = sha256,
        created_at = created_at,
        acquisition_status = acquisition_status,
        usability_status = usability_status,
        qa = qa
    )
}
# }}}

# repro_test__lock {{{
repro_test__lock <- function(
    pipeline,
    outputs = NULL,
    external_references = repro_test__ext_refs()
) {
    agg_pid <- "aggregate_epw--chongqing--tmy3--0123456789ab"
    agg_block <- function(method, yrs) {
        list(
            method = method,
            id = NULL,
            fn_hash = NULL,
            selection_mode = "fs_stat",
            weights = list(dry_bulb_temperature = 0.5),
            requested_weights = list(dry_bulb_temperature = 0.5),
            boundary_smoothing_hours = 6L,
            options = repro_test__empty_obj(),
            selected_years = stats::setNames(
                list(list(Jan = yrs[[1L]], Feb = yrs[[2L]])),
                agg_pid
            ),
            selected_months = stats::setNames(
                list(list(
                    list(month = 1L, source_year = yrs[[1L]]),
                    list(month = 2L, source_year = yrs[[2L]])
                )),
                agg_pid
            )
        )
    }
    base <- list(
        `$schema` = "https://ideas-lab-nus.github.io/epwshiftr/schemas/lock-1.0.0.json",
        schema_version = "1.0.0",
        pipeline = pipeline,
        spec_sha256 = repro_test__sha("a"),
        spec_summary = list(pipeline = pipeline, site_count = 1L),
        created_at = "2026-12-09T18:50:00Z",
        environment = repro_test__env(),
        external_references = external_references
    )
    body <- switch(
        pipeline,
        future_epw = list(
            inputs = list(
                baseline_epws = list(list(
                    site_id = "chongqing",
                    label = "Chongqing",
                    city = "Chongqing",
                    state = "CQ",
                    country = "CHN",
                    lon = 106.55,
                    lat = 29.56,
                    timezone = 8,
                    elevation = 259.1,
                    wmo_number = "575160",
                    file_size = 1600000L,
                    sha256 = repro_test__sha("b"),
                    path_hint = "baselines/chongqing.epw"
                )),
                cmip6_files = list(repro_test__cmip6_file()),
                spatial_neighborhoods = list(repro_test__neighborhood()),
                reanalysis = NULL,
                input_epws = list()
            ),
            resolved_execution = list(
                transforms = list(list(
                    name = "morph",
                    backend = "original_morphing",
                    profile = "default",
                    recipe_version = "1.0.0",
                    options = list(interp = "linear"),
                    methods = list(tas = "shift_and_stretch"),
                    stochastic_seeds = NULL,
                    config_hash = "cfg123456"
                )),
                reference = list(mode = "historical"),
                calibration = NULL,
                climate_aggregate = NULL,
                aggregate = agg_block("tmy", c(2045L, 2052L)),
                reanalysis_options = NULL
            ),
            outputs = list(repro_test__output_for_file(
                path_hint = "outputs/chongqing_2050s.epw",
                product_id = "future_epw--chongqing--BCC-CSM2-MR--ssp585--2050s--morph--0123456789ab",
                pipeline = "future_epw",
                site_id = "chongqing",
                case_id = "case-01",
                file_size = 1605120L,
                sha256 = repro_test__sha("c"),
                created_at = "2026-12-09T18:50:00.125Z"
            ))
        ),
        extract_cmip6 = list(
            inputs = list(
                cmip6_files = list(repro_test__cmip6_file()),
                spatial_neighborhoods = list(repro_test__neighborhood())
            ),
            resolved_execution = list(transforms = list()),
            outputs = list(repro_test__output_for_file(
                path_hint = "blocks/tas_2040.parquet",
                product_id = "extract_cmip6--chongqing--BCC-CSM2-MR--ssp245--tas--0123456789ab",
                pipeline = "extract_cmip6",
                artifact_type = "parquet",
                site_id = "chongqing",
                usability_status = "not_evaluated",
                qa = NULL,
                file_size = 8192L,
                sha256 = repro_test__sha("d")
            ))
        ),
        extract_era5 = list(
            inputs = list(
                reanalysis = repro_test__reanalysis_input(),
                spatial_neighborhoods = list()
            ),
            resolved_execution = repro_test__empty_obj(),
            outputs = list(repro_test__output_for_file(
                path_hint = "reanalysis/tas_2020.parquet",
                product_id = "extract_era5--chongqing--single_levels--tas--2020--abcdef012345",
                pipeline = "extract_era5",
                artifact_type = "parquet",
                site_id = "chongqing",
                usability_status = "not_evaluated",
                qa = NULL,
                file_size = 16384L,
                sha256 = repro_test__sha("e")
            ))
        ),
        reanalysis_epw = list(
            inputs = list(reanalysis = repro_test__reanalysis_input()),
            resolved_execution = list(
                reanalysis_options = list(
                    leap_day = "drop",
                    start_day = "calendar",
                    precipitation = "total_water_equivalent",
                    extraction_method = "bilinear",
                    implementation_sha256 = repro_test__sha("7")
                )
            ),
            outputs = list(repro_test__output_for_file(
                path_hint = "epw/chongqing_2020.epw",
                product_id = "reanalysis_epw--chongqing--era5--2020--abcdef012345",
                pipeline = "reanalysis_epw",
                site_id = "chongqing",
                usability_status = "usable_with_warnings",
                qa = list(
                    status = "warn",
                    readback_verified = TRUE,
                    warning_count = 1L,
                    abnormal_replaced = 0L,
                    physical_issues = 1L,
                    summary = list(max_humidity_ratio_difference_kg_kg = 0.0002)
                ),
                file_size = 1580000L,
                sha256 = repro_test__sha("8")
            ))
        ),
        aggregate_epw = list(
            inputs = list(
                input_epws = list(
                    list(
                        site_id = "chongqing",
                        year = 2020L,
                        filename_hint = "annual/cq_2020.epw",
                        sha256 = repro_test__sha("5"),
                        file_size = 1580000L
                    ),
                    list(
                        site_id = "chongqing",
                        year = 2021L,
                        filename_hint = "annual/cq_2021.epw",
                        sha256 = repro_test__sha("6"),
                        file_size = 1580100L
                    )
                )
            ),
            resolved_execution = list(
                aggregate = agg_block("tmy3", c(2020L, 2021L))
            ),
            outputs = list(repro_test__output_for_file(
                path_hint = "agg/chongqing_tmy3.epw",
                product_id = agg_pid,
                pipeline = "aggregate_epw",
                site_id = "chongqing",
                file_size = 1582000L,
                sha256 = repro_test__sha("9")
            ))
        ),
        stop("Unknown test pipeline: ", pipeline, call. = FALSE)
    )
    if (!is.null(outputs)) {
        body$outputs <- outputs
    }
    c(base, body)
}
# }}}

# repro_test__write_lock {{{
repro_test__write_lock <- function(lock, path) {
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    jsonlite::write_json(
        lock,
        path = path,
        auto_unbox = TRUE,
        null = "null",
        pretty = TRUE
    )
    path
}
# }}}

# repro_test__write_parquet {{{
repro_test__write_parquet <- function(path, n = 24L) {
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    dt <- data.table::data.table(
        site_id = rep("singapore", n),
        variable_id = rep("tas", n),
        hour = seq_len(n),
        value = 25.0 + seq_len(n) * 0.1
    )
    conn <- ddb_connect(":memory:")
    on.exit(ddb_disconnect(conn, shutdown = TRUE), add = TRUE)
    duckdb::duckdb_register(conn, "verify_fixture_tbl", dt, overwrite = TRUE)
    ddb_exec(
        conn,
        sprintf(
            "COPY verify_fixture_tbl TO %s (FORMAT PARQUET)",
            ddb_literal(conn, store_normalize_path(path))
        )
    )
    path
}
# }}}

# repro_test__assert_no_abs_paths {{{
repro_test__assert_no_abs_paths <- function(x, label = "object") {
    walk <- function(node, path) {
        if (is.null(node)) {
            return(invisible(NULL))
        }
        if (is.list(node)) {
            nms <- names(node)
            for (i in seq_along(node)) {
                child <- if (!is.null(nms) && nzchar(nms[[i]])) {
                    paste0(path, "$", nms[[i]])
                } else {
                    paste0(path, "[[", i, "]]")
                }
                walk(node[[i]], child)
            }
            return(invisible(NULL))
        }
        if (is.character(node)) {
            for (v in node[!is.na(node) & nzchar(node)]) {
                if (!grepl("^https?://", v, ignore.case = TRUE)) {
                    testthat::expect_false(
                        grepl("^(/|\\\\\\\\|[A-Za-z]:[/\\\\])", v),
                        info = sprintf(
                            "Absolute path leaked at %s: %s",
                            path,
                            v
                        )
                    )
                }
            }
        }
    }
    walk(unclass(x), label)
    invisible(TRUE)
}
# }}}

# Thin wrapper over esgf_test__file_docs() attaching real checksums, file sizes,
# DRS IDs, and node/replica overrides for offline CMIP6 repro tests.
# repro_test__cmip6_file_docs {{{
repro_test__cmip6_file_docs <- function(
    nc_path,
    year = 2060L,
    variable_id = "tas",
    experiment_id = "ssp585",
    frequency = "day",
    data_node = "node-a.example.org",
    tracking_id = NULL,
    version = 20200101L,
    opendap_url = nc_path,
    download_url = nc_path,
    include_opendap = TRUE,
    include_download = TRUE,
    replica = FALSE,
    datetime_end = NULL,
    master_suffix = ""
) {
    table_id <- if (identical(frequency, "mon")) "Amon" else "day"
    activity_id <- if (identical(experiment_id, "historical")) {
        "CMIP"
    } else {
        "ScenarioMIP"
    }
    drs <- basename(nc_path)
    inst <- sprintf(
        "CMIP6.%s.EC-Earth-Consortium.EC-Earth3.%s.r1i1p1f1.%s.%s.gr.v%s",
        activity_id,
        experiment_id,
        table_id,
        variable_id,
        as.character(version)
    )
    docs <- esgf_test__file_docs(
        path = drs,
        opendap_url = opendap_url,
        download_url = download_url,
        variable_id = variable_id,
        include_opendap = include_opendap,
        include_download = include_download,
        datetime_start = sprintf("%d-01-01T00:00:00Z", as.integer(year)),
        datetime_end = if (is.null(datetime_end)) {
            sprintf("%d-12-31T23:59:59Z", as.integer(year))
        } else {
            datetime_end
        },
        frequency = frequency,
        table_id = table_id
    )
    updates <- list(
        id = sprintf("%s.%s|%s", inst, drs, data_node),
        dataset_id = sprintf("%s|%s", inst, data_node),
        instance_id = sprintf("%s.%s", inst, drs),
        master_id = sprintf(
            "CMIP6.%s.EC-Earth-Consortium.EC-Earth3.%s.r1i1p1f1.%s.%s.gr.%s%s",
            activity_id,
            experiment_id,
            table_id,
            variable_id,
            drs,
            master_suffix
        ),
        activity_id = activity_id,
        experiment_id = experiment_id,
        data_node = data_node,
        replica = isTRUE(replica),
        version = as.integer(version),
        tracking_id = if (is.null(tracking_id)) {
            sprintf("hdl:21.14100/repro-%s-%d", variable_id, as.integer(year))
        } else {
            tracking_id
        }
    )
    if (file.exists(nc_path)) {
        updates$checksum <- repro__sha256_file(nc_path)
        updates$size <- as.numeric(file.size(nc_path))
    }
    for (nm in names(updates)) {
        data.table::set(docs, j = nm, value = updates[[nm]])
    }
    docs
}
# }}}

# Reusable offline CMIP6 + Singapore baseline EPW fixture backed by cached
# get_cache_epw() and write_local_cmip6_netcdf_fixture().
# repro_test__future_fixture {{{
repro_test__future_fixture <- function(
    tmp,
    future_years = 2060L,
    hist_year = 2019L,
    n_hist_years = 1L,
    site_id = "sgp",
    label = NULL,
    frequency = "day"
) {
    base_epw <- file.path(tmp, "inputs", "SGP_Singapore.epw")
    dir.create(dirname(base_epw), recursive = TRUE, showWarnings = FALSE)
    file.copy(get_cache_epw(), base_epw, overwrite = TRUE)

    nc_dir <- file.path(tmp, "nc")
    dir.create(nc_dir, recursive = TRUE, showWarnings = FALSE)
    fut_years <- as.integer(future_years)
    nc_future <- vapply(
        fut_years,
        function(yr) {
            p <- file.path(nc_dir, local_cmip6_nc_file(yr, "tas"))
            write_local_cmip6_netcdf_fixture(
                p,
                yr,
                "tas",
                frequency = frequency
            )
            p
        },
        character(1L)
    )
    hist_end <- as.integer(hist_year) + as.integer(n_hist_years) - 1L
    nc_hist <- file.path(
        nc_dir,
        sprintf(
            "tas_%s_EC-Earth3_historical_r1i1p1f1_gr_%d0101-%d1231.nc",
            frequency,
            as.integer(hist_year),
            hist_end
        )
    )
    write_local_cmip6_netcdf_fixture(
        nc_hist,
        as.integer(hist_year),
        "tas",
        n_years = as.integer(n_hist_years),
        frequency = frequency
    )
    doc_parts <- c(
        Map(
            function(p, yr) {
                repro_test__cmip6_file_docs(p, year = yr, frequency = frequency)
            },
            nc_future,
            fut_years,
            USE.NAMES = FALSE
        ),
        list(repro_test__cmip6_file_docs(
            nc_hist,
            year = as.integer(hist_year),
            experiment_id = "historical",
            frequency = frequency,
            datetime_end = sprintf("%d-12-31T23:59:59Z", hist_end)
        ))
    )
    list(
        base_epw = base_epw,
        base_sha = repro__sha256_file(base_epw),
        nc_future = nc_future,
        nc_hist = nc_hist,
        docs = data.table::rbindlist(doc_parts, use.names = TRUE, fill = TRUE),
        site = shift_site(
            id = site_id,
            lon = 103.98,
            lat = 1.37,
            label = label,
            epw = base_epw
        ),
        req = shift_request(
            project = "CMIP6",
            model = "EC-Earth3",
            scenarios = "ssp585",
            member = "r1i1p1f1",
            variables = "tas",
            frequency = frequency
        ),
        climate = shift_cmip6(
            model = "EC-Earth3",
            scenarios = "ssp585",
            member = "r1i1p1f1",
            grid = "gr",
            frequency = frequency,
            index_nodes = "https://example.org"
        )
    )
}
# }}}

# Build a compact ShiftPlan from a repro_test__future_fixture().
# repro_test__future_plan {{{
repro_test__future_plan <- function(
    fix,
    store,
    export_dir,
    periods = list(`2060s` = 2060L),
    site = fix$site,
    transform = daily_transform("epwshiftr", variables = "temperature"),
    reference = shift_reference(2019L),
    control = shift_control(strict = FALSE)
) {
    shift_spec__plan(
        request = fix$req,
        site = site,
        periods = periods,
        store = store,
        transform = transform,
        reference = reference,
        control = control,
        epw = list(
            dir = "outputs/future-epw",
            separate = FALSE,
            export_dir = export_dir
        )
    )
}
# }}}

# repro_test__era5_hours {{{
repro_test__era5_hours <- function(year = 2001L, timezone = 8) {
    begin <- as.POSIXct(sprintf("%d-01-01", as.integer(year)), tz = "UTC") -
        (timezone + 24) * 3600
    end <- as.POSIXct(sprintf("%d-01-01", as.integer(year) + 1L), tz = "UTC") -
        (timezone - 24) * 3600
    as.numeric(difftime(
        seq(begin, end, by = 3600),
        as.POSIXct("2000-01-01 00:00:00", tz = "UTC"),
        units = "hours"
    ))
}
# }}}

# Delegate base ERA5 NetCDF creation to write_test_era_netcdf() (helper-era.R)
# and append the remaining 9 EPW variables.
# repro_test__write_era5_epw_nc {{{
repro_test__write_era5_epw_nc <- function(
    path,
    year = 2001L,
    timezone = 8,
    tas_k = 295.15,
    tdps_k = 289.15,
    latitude = c(23.0, 23.25),
    longitude = c(113.25, 113.5)
) {
    hours <- repro_test__era5_hours(year, timezone)
    dims <- c(length(longitude), length(latitude), length(hours))
    make_arr <- function(base, step = 0) {
        arr <- array(base, dim = dims)
        if (step != 0) {
            for (lo in seq_len(dims[[1L]])) {
                for (li in seq_len(dims[[2L]])) {
                    arr[lo, li, ] <- base + step * (lo + li - 2)
                }
            }
        }
        arr
    }
    write_test_era_netcdf(
        path = path,
        variable = "t2m",
        values = make_arr(tas_k, 0.2),
        time = hours,
        latitude = latitude,
        longitude = longitude,
        units = "K"
    )
    extra <- list(
        d2m = list(val = make_arr(tdps_k, 0.1), units = "K"),
        sp = list(val = make_arr(101325), units = "Pa"),
        u10 = list(val = make_arr(2.0), units = "m s-1"),
        v10 = list(val = make_arr(1.5), units = "m s-1"),
        ssrd = list(val = make_arr(0), units = "J m-2"),
        fdir = list(val = make_arr(0), units = "J m-2"),
        strd = list(val = make_arr(1080000), units = "J m-2"),
        tcc = list(val = make_arr(0.4), units = "1"),
        tp = list(val = make_arr(0.0005), units = "m")
    )
    nc <- RNetCDF::open.nc(path, write = TRUE)
    on.exit(RNetCDF::close.nc(nc), add = TRUE)
    for (vn in names(extra)) {
        RNetCDF::var.def.nc(
            nc,
            vn,
            "NC_DOUBLE",
            c("longitude", "latitude", "time")
        )
        RNetCDF::att.put.nc(nc, vn, "units", "NC_CHAR", extra[[vn]]$units)
        RNetCDF::var.put.nc(nc, vn, extra[[vn]]$val)
    }
    invisible(path)
}
# }}}

# repro_test__ingest_era5_var {{{
repro_test__ingest_era5_var <- function(
    store,
    nc_path,
    site,
    variable_id,
    year,
    tag,
    root,
    extraction_method = "bilinear"
) {
    sha <- state__checksum_file(nc_path, "sha256")
    rd <- reanalysis_store__read_raw_netcdf(
        nc_path,
        variable_id,
        site,
        extraction_method
    )
    asset_row <- data.frame(
        asset_id = reanalysis_store__asset_id(
            "single_levels",
            "cds",
            variable_id,
            tag
        ),
        product = "single_levels",
        access = "cds",
        variable_id = variable_id,
        site_key = reanalysis_store__site_key(site@lat, site@lon),
        year_start = as.integer(year),
        year_end = as.integer(year),
        request_hash = tag,
        path = store_rel_path(nc_path, root = root),
        sha256 = sha,
        bytes = as.numeric(file.size(nc_path)),
        created_at = state__now_utc(),
        stringsAsFactors = FALSE
    )
    reanalysis_store__ingest_series(
        store = store,
        site = site,
        variable_id = variable_id,
        years = as.integer(year),
        field_data = rd$data,
        units = rd$units,
        product = "single_levels",
        access = "cds",
        extraction_method = extraction_method,
        asset_rows = asset_row,
        asset_sha256 = sha,
        overwrite = TRUE,
        grid_sources = rd$grid_sources
    )
    invisible(rd)
}
# }}}

# repro_test__seed_geopotential {{{
repro_test__seed_geopotential <- function(
    store,
    lat,
    lon,
    elevation_m,
    asset_sha256,
    product = "single_levels",
    snap = TRUE
) {
    coords <- if (isTRUE(snap)) {
        reanalysis_store__snap_grid(lat, lon)
    } else {
        c(grid_lat = lat, grid_lon = lon)
    }
    gkey <- reanalysis_store__grid_key(
        coords[["grid_lat"]],
        coords[["grid_lon"]],
        product = product
    )
    reanalysis_store__with_db(
        store,
        read_only = FALSE,
        create = TRUE,
        lock = TRUE,
        fn = function(conn, r) {
            store_catalog__replace_rows_tx(
                conn,
                list(list(
                    table = "reanalysis_geopotential",
                    column = "grid_key",
                    keys = gkey,
                    rows = data.frame(
                        grid_key = gkey,
                        product = product,
                        grid_lat = coords[["grid_lat"]],
                        grid_lon = coords[["grid_lon"]],
                        geopotential_m2_s2 = elevation_m *
                            REANALYSIS_STORE_GRAVITY,
                        elevation_m = elevation_m,
                        asset_sha256 = asset_sha256,
                        created_at = state__now_utc(),
                        stringsAsFactors = FALSE
                    )
                ))
            )
        }
    )
    invisible(gkey)
}
# }}}

# Clone packaged Singapore EPW via get_cached_epw() and swap location/year/offset.
# repro_test__write_annual_epw {{{
repro_test__write_annual_epw <- function(
    path,
    year,
    city = "Guangzhou",
    lat = 23.13,
    lon = 113.26,
    tz = 8,
    elev = 41,
    offset = 0
) {
    epw <- get_cached_epw()
    epw$header(
        "LOCATION",
        c(
            city,
            "GD",
            "CHN",
            "TEST",
            "592870",
            sprintf("%.2f", lat),
            sprintf("%.2f", lon),
            sprintf("%.1f", tz),
            sprintf("%.1f", elev)
        )
    )
    dt <- epw$data()
    data.table::set(dt, j = "year", value = rep.int(as.integer(year), nrow(dt)))
    if (offset != 0) {
        tdb <- round(dt$dry_bulb_temperature + offset, 1)
        data.table::set(dt, j = "dry_bulb_temperature", value = tdb)
        data.table::set(
            dt,
            j = "dew_point_temperature",
            value = round(pmin(tdb, dt$dew_point_temperature + offset * 0.8), 1)
        )
        data.table::set(
            dt,
            j = "global_horizontal_radiation",
            value = round(pmax(
                0,
                dt$global_horizontal_radiation * (1 + 0.02 * offset)
            ))
        )
    }
    epw$set(dt)
    epw$save(path, overwrite = TRUE)
    invisible(path)
}
# }}}

# Multi-experiment ESGF catalog mock reusing `esgf_test__response()` that
# derives Dataset rows from `file_docs` and honors `latest = TRUE` when set in
# the query (proving `strict` disables `latest = TRUE` while `upgrade` keeps it).
# repro_test__mock_esgf {{{
repro_test__mock_esgf <- function(
    file_docs,
    calls = new.env(parent = emptyenv()),
    env = parent.frame()
) {
    calls$queries <- list()
    test_local_serial_source_apply(env = env)
    testthat::local_mocked_bindings(
        query__collect = function(
            index_node,
            params,
            required_fields = NULL,
            all = FALSE,
            limit = TRUE,
            constraints = TRUE,
            dict_check = FALSE,
            progress_callback = NULL
        ) {
            type <- query_param__value(params$type())
            latest_q <- shift_test__param_value(params, "latest")
            calls$queries[[length(calls$queries) + 1L]] <- list(
                type = type,
                latest = latest_q,
                data_node = shift_test__param_value(params, "data_node"),
                experiment_id = shift_test__param_value(params, "experiment_id")
            )
            dt <- data.table::copy(data.table::as.data.table(file_docs))
            if (isTRUE(latest_q) && "latest" %in% names(dt)) {
                dt <- dt[is.na(latest) | as.logical(latest)]
            }
            for (field in c(
                "experiment_id",
                "activity_id",
                "source_id",
                "variant_label",
                "grid_label",
                "frequency",
                "table_id",
                "variable_id",
                "data_node"
            )) {
                vals <- as.character(shift_test__param_value(params, field))
                vals <- vals[!is.na(vals) & nzchar(vals)]
                if (length(vals) && field %in% names(dt)) {
                    dt <- dt[dt[[field]] %in% vals]
                }
            }
            docs <- if (identical(type, "Dataset")) {
                if (!nrow(dt)) {
                    dt
                } else {
                    ds_cols <- intersect(
                        c(
                            "source_id",
                            "experiment_id",
                            "variant_label",
                            "grid_label",
                            "frequency",
                            "table_id",
                            "variable_id",
                            "activity_id",
                            "data_node",
                            "dataset_id",
                            "instance_id",
                            "master_id",
                            "version",
                            "latest",
                            "replica"
                        ),
                        names(dt)
                    )
                    ds <- unique(dt[, ds_cols, with = FALSE])
                    data.table::set(
                        ds,
                        j = "id",
                        value = paste0(
                            ds$dataset_id,
                            ":ds:",
                            seq_len(nrow(ds))
                        )
                    )
                    data.table::set(
                        ds,
                        j = "index_node",
                        value = rep(as.character(index_node), nrow(ds))
                    )
                    data.table::set(
                        ds,
                        j = "number_of_files",
                        value = rep(1L, nrow(ds))
                    )
                    data.table::set(
                        ds,
                        j = "size",
                        value = rep(1024, nrow(ds))
                    )
                    ds
                }
            } else {
                dt
            }
            fields <- query_param__value(params$fields())
            if (is.null(fields) || identical(fields, "*")) {
                fields <- names(docs)
            }
            params$fields(unique(c(fields, required_fields)))
            response <- esgf_test__response(docs)
            list(
                response = response,
                docs = response$response$docs,
                parameter = params
            )
        },
        .package = "epwshiftr",
        .env = env
    )
    invisible(calls)
}
# }}}

# vim: fdm=marker :
