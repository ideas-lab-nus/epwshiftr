# Write a deterministic rectilinear multi-city CMIP6 NetCDF fixture spanning a
# broad lat/lon grid so 10-city multi-scenario tests cover distinct 2x2 cells.
# cmip6_opendap_test__write_nc {{{
cmip6_opendap_test__write_nc <- function(
    path,
    year,
    variable_id = "tas",
    experiment_id = "ssp585",
    activity_id = if (identical(experiment_id, "historical")) {
        "CMIP"
    } else {
        "ScenarioMIP"
    },
    calendar = "proleptic_gregorian",
    n_years = 1L,
    frequency = "day",
    na_corner = FALSE
) {
    lat <- seq(0, 50, by = 5)
    lon <- seq(100, 145, by = 5)
    calendar <- normalize_cf_calendar(calendar)
    calendar <- cf_time_check_calendar(calendar)
    fixture_years <- as.integer(year) + seq_len(as.integer(n_years)) - 1L
    if (identical(frequency, "day")) {
        n_days <- sum(cf_time__year_days(fixture_years, calendar))
        time <- seq_len(n_days) - 0.5
        time_bnds <- rbind(time - 0.5, time + 0.5)
    } else {
        years <- rep(fixture_years, each = 12L)
        months <- rep(seq_len(12L), times = as.integer(n_years))
        month_days <- cf_time_month_days(years, months, calendar)
        month_end <- cumsum(month_days)
        month_start <- c(0, head(month_end, -1L))
        time <- month_start + month_days / 2
        time_bnds <- rbind(month_start, month_end)
    }
    lat_bnds <- rbind(lat - 2.5, lat + 2.5)
    lon_bnds <- rbind(lon - 2.5, lon + 2.5)

    # Distinct smooth spatial + temporal signal so bilinear/idw/mean/nearest
    # produce measurably different values and catch any corner/weight mismatch.
    n_lon <- length(lon)
    n_lat <- length(lat)
    n_t <- length(time)
    base_val <- if (identical(variable_id, "tas")) {
        if (identical(experiment_id, "historical")) 293.0 else 296.5
    } else if (identical(variable_id, "tasmax")) {
        if (identical(experiment_id, "historical")) 298.0 else 301.8
    } else if (identical(variable_id, "tasmin")) {
        if (identical(experiment_id, "historical")) 288.0 else 291.2
    } else {
        if (identical(experiment_id, "historical")) 70.0 else 72.0
    }
    values <- array(0, dim = c(n_lon, n_lat, n_t))
    for (ti in seq_len(n_t)) {
        season <- 3.0 * sin(2 * pi * (ti - 1) / max(n_t, 1))
        for (li in seq_len(n_lat)) {
            for (lo in seq_len(n_lon)) {
                values[lo, li, ti] <- base_val +
                    0.12 * lon[[lo]] -
                    0.25 * lat[[li]] +
                    season +
                    0.01 * ti / max(n_t, 1)
            }
        }
    }
    if (isTRUE(na_corner)) {
        values[2L, 2L, 1L] <- NA_real_
    }

    units_str <- if (variable_id %in% c("tas", "tasmax", "tasmin")) {
        "K"
    } else {
        "%"
    }
    table_id <- if (identical(frequency, "mon")) "Amon" else "day"

    nc <- RNetCDF::create.nc(path)
    on.exit(RNetCDF::close.nc(nc), add = TRUE)

    RNetCDF::dim.def.nc(nc, "time", n_t)
    RNetCDF::dim.def.nc(nc, "lat", n_lat)
    RNetCDF::dim.def.nc(nc, "lon", n_lon)
    RNetCDF::dim.def.nc(nc, "bnds", 2L)
    RNetCDF::var.def.nc(nc, "time", "NC_DOUBLE", "time")
    RNetCDF::var.def.nc(nc, "time_bnds", "NC_DOUBLE", c("bnds", "time"))
    RNetCDF::var.def.nc(nc, "lat", "NC_DOUBLE", "lat")
    RNetCDF::var.def.nc(nc, "lat_bnds", "NC_DOUBLE", c("bnds", "lat"))
    RNetCDF::var.def.nc(nc, "lon", "NC_DOUBLE", "lon")
    RNetCDF::var.def.nc(nc, "lon_bnds", "NC_DOUBLE", c("bnds", "lon"))
    RNetCDF::var.def.nc(nc, variable_id, "NC_DOUBLE", c("lon", "lat", "time"))

    RNetCDF::att.put.nc(nc, "NC_GLOBAL", "mip_era", "NC_CHAR", "CMIP6")
    RNetCDF::att.put.nc(nc, "NC_GLOBAL", "activity_id", "NC_CHAR", activity_id)
    RNetCDF::att.put.nc(
        nc,
        "NC_GLOBAL",
        "institution_id",
        "NC_CHAR",
        "EC-Earth-Consortium"
    )
    RNetCDF::att.put.nc(nc, "NC_GLOBAL", "source_id", "NC_CHAR", "EC-Earth3")
    RNetCDF::att.put.nc(
        nc,
        "NC_GLOBAL",
        "experiment_id",
        "NC_CHAR",
        experiment_id
    )
    RNetCDF::att.put.nc(nc, "NC_GLOBAL", "variant_label", "NC_CHAR", "r1i1p1f1")
    RNetCDF::att.put.nc(nc, "NC_GLOBAL", "table_id", "NC_CHAR", table_id)
    RNetCDF::att.put.nc(nc, "NC_GLOBAL", "frequency", "NC_CHAR", frequency)
    RNetCDF::att.put.nc(nc, "NC_GLOBAL", "grid_label", "NC_CHAR", "gr")
    RNetCDF::att.put.nc(nc, "NC_GLOBAL", "variable_id", "NC_CHAR", variable_id)

    RNetCDF::att.put.nc(
        nc,
        "time",
        "units",
        "NC_CHAR",
        sprintf("days since %04d-01-01 00:00:00", as.integer(year))
    )
    RNetCDF::att.put.nc(nc, "time", "calendar", "NC_CHAR", calendar)
    RNetCDF::att.put.nc(nc, "time", "axis", "NC_CHAR", "T")
    RNetCDF::att.put.nc(nc, "time", "bounds", "NC_CHAR", "time_bnds")
    RNetCDF::att.put.nc(nc, "lat", "units", "NC_CHAR", "degrees_north")
    RNetCDF::att.put.nc(nc, "lat", "axis", "NC_CHAR", "Y")
    RNetCDF::att.put.nc(nc, "lat", "bounds", "NC_CHAR", "lat_bnds")
    RNetCDF::att.put.nc(nc, "lon", "units", "NC_CHAR", "degrees_east")
    RNetCDF::att.put.nc(nc, "lon", "axis", "NC_CHAR", "X")
    RNetCDF::att.put.nc(nc, "lon", "bounds", "NC_CHAR", "lon_bnds")
    RNetCDF::att.put.nc(nc, variable_id, "units", "NC_CHAR", units_str)
    RNetCDF::att.put.nc(nc, variable_id, "_FillValue", "NC_DOUBLE", 1e20)

    RNetCDF::var.put.nc(nc, "time", time)
    RNetCDF::var.put.nc(nc, "time_bnds", time_bnds)
    RNetCDF::var.put.nc(nc, "lat", lat)
    RNetCDF::var.put.nc(nc, "lat_bnds", lat_bnds)
    RNetCDF::var.put.nc(nc, "lon", lon)
    RNetCDF::var.put.nc(nc, "lon_bnds", lon_bnds)
    RNetCDF::var.put.nc(nc, variable_id, values)
    invisible(path)
}
# }}}

# Build a File catalog row pointing at a local NetCDF fixture with explicit
# OPeNDAP and/or HTTPServer service entries.
# cmip6_opendap_test__file_doc {{{
cmip6_opendap_test__file_doc <- function(
    path,
    variable_id = "tas",
    experiment_id = "ssp585",
    frequency = "day",
    dt_start = "2060-01-01T00:00:00Z",
    dt_end = "2060-12-31T23:59:59Z",
    opendap_url = path,
    download_url = path,
    include_opendap = TRUE,
    include_download = TRUE,
    data_node = "example.org",
    replica = FALSE,
    suffix = "",
    same_logical = FALSE
) {
    logical_suffix <- if (isTRUE(same_logical)) "" else suffix
    table_id <- if (identical(frequency, "mon")) "Amon" else "day"
    act_id <- if (identical(experiment_id, "historical")) {
        "CMIP"
    } else {
        "ScenarioMIP"
    }
    doc <- esgf_test__file_docs(
        basename(path),
        opendap_url = opendap_url,
        download_url = download_url,
        variable_id = variable_id,
        include_opendap = include_opendap,
        include_download = include_download,
        datetime_start = dt_start,
        datetime_end = dt_end,
        frequency = frequency,
        table_id = table_id
    )
    doc$checksum <- checksum_file(path)
    doc$size <- file.size(path)
    doc$activity_id <- act_id
    doc$experiment_id <- experiment_id
    doc$data_node <- data_node
    doc$replica <- replica
    doc$dataset_id <- sprintf(
        "ds-%s-%s-%s",
        experiment_id,
        frequency,
        variable_id
    )
    doc$master_id <- sprintf(
        "ms-%s-%s-%s%s",
        experiment_id,
        frequency,
        variable_id,
        logical_suffix
    )
    doc$instance_id <- sprintf(
        "inst-%s-%s-%s%s.v1",
        experiment_id,
        frequency,
        variable_id,
        logical_suffix
    )
    doc$tracking_id <- sprintf(
        "hdl:test/%s-%s-%s%s",
        experiment_id,
        frequency,
        variable_id,
        logical_suffix
    )
    doc$id <- sprintf(
        "%s-%s-%s%s|%s",
        experiment_id,
        frequency,
        variable_id,
        suffix,
        doc$dataset_id
    )
    doc
}
# }}}

# Mock query__collect to serve a supplied list of File catalog data.tables,
# filtering by experiment_id, variable_id, and frequency.
# cmip6_opendap_test__mock_catalog {{{
cmip6_opendap_test__mock_catalog <- function(file_docs_dt) {
    counter <- new.env(parent = emptyenv())
    counter$n <- 0L
    counter$file_limits <- integer()
    testthat::local_mocked_bindings(
        query__collect = function(
            index_node,
            params,
            required_fields = NULL,
            ...
        ) {
            counter$n <- counter$n + 1L
            if (identical(query_param__value(params$type()), "File")) {
                lim <- query_param__value(params$limit())
                counter$file_limits <- c(
                    counter$file_limits,
                    if (is.null(lim)) NA_integer_ else as.integer(lim)
                )
            }
            exps <- as.character(shift_test__param_value(
                params,
                "experiment_id"
            ))
            vars <- as.character(shift_test__param_value(params, "variable_id"))
            freqs <- as.character(shift_test__param_value(params, "frequency"))
            docs <- data.table::copy(file_docs_dt)
            if (length(exps)) {
                docs <- docs[docs$experiment_id %in% exps]
            }
            if (length(vars)) {
                docs <- docs[docs$variable_id %in% vars]
            }
            if (length(freqs)) {
                docs <- docs[docs$frequency %in% freqs]
            }
            fields <- query_param__value(params$fields())
            if (is.null(fields) || identical(fields, "*")) {
                fields <- names(docs)
            }
            params$fields(unique(c(fields, required_fields)))
            response <- esgf_test__response(as.data.frame(docs))
            list(
                response = response,
                docs = response$response$docs,
                parameter = params
            )
        },
        .env = parent.frame()
    )
    counter
}
# }}}

test_that("subset_adapter__corner_weights and interpolation match dataset$read_region bit-for-bit across all 4 methods and CF calendars", {
    skip_on_cran()
    tmp <- withr::local_tempdir()
    withr::local_options(epwshiftr.cmip6.workers = 1L)

    for (cal in c("proleptic_gregorian", "365_day", "360_day")) {
        nc_path <- file.path(
            tmp,
            sprintf(
                "tas_day_EC-Earth3_ssp585_r1i1p1f1_gr_%s_20600101-20601231.nc",
                cal
            )
        )
        cmip6_opendap_test__write_nc(
            nc_path,
            year = 2060L,
            variable_id = "tas",
            experiment_id = "ssp585",
            calendar = cal,
            n_years = 1L,
            frequency = "day"
        )
        doc <- cmip6_opendap_test__file_doc(
            nc_path,
            variable_id = "tas",
            experiment_id = "ssp585",
            frequency = "day",
            dt_start = "2060-01-01T00:00:00Z",
            dt_end = "2060-12-31T23:59:59Z"
        )
        cmip6_opendap_test__mock_catalog(doc)

        store_dir <- file.path(tmp, paste0("store-", cal))
        site <- shift_site("TestCity", lon = 113.2644, lat = 23.1291)
        gcm <- shift_extract(
            shift_cmip6(
                model = "EC-Earth3",
                scenarios = "ssp585",
                member = "r1i1p1f1",
                grid = "gr",
                frequency = "day",
                index_nodes = "https://example.org"
            ),
            sites = site,
            years = 2060L,
            variables = "tas",
            store = store_dir,
            ui = shift_ui(progress = "none")
        )
        expect_identical(shift_status(gcm), "extracted")

        local({
            ds <- EsgDataset$new(nc_path)
            ds$open(progress = FALSE)
            on.exit(ds$close(), add = TRUE)
            time_win <- as.POSIXct(
                c("2060-01-01 00:00:00", "2060-12-31 23:59:59"),
                tz = "UTC"
            )
            for (m in c("nearest", "bilinear", "idw", "mean")) {
                ref_dt <- ds$read_region(
                    "tas",
                    lon = 113.2644,
                    lat = 23.1291,
                    time = time_win,
                    method = m
                )
                sub_dt <- shift_data(
                    gcm,
                    n = Inf,
                    spatial = m
                )
                expect_identical(nrow(sub_dt), nrow(ref_dt))
                expect_equal(
                    sub_dt$value,
                    ref_dt$value,
                    tolerance = 1e-12,
                    info = sprintf("calendar=%s method=%s", cal, m)
                )
                expect_identical(sub_dt$cf_calendar, ref_dt$cf_calendar)
                expect_identical(sub_dt$cf_day_of_year, ref_dt$cf_day_of_year)
            }
        })
    }
})

test_that("subset_adapter propagates NA strictly matching dataset$read_region when a corner is NA", {
    skip_on_cran()
    tmp <- withr::local_tempdir()
    withr::local_options(epwshiftr.cmip6.workers = 1L)

    nc_path <- file.path(
        tmp,
        "tas_day_EC-Earth3_ssp585_r1i1p1f1_gr_20600101-20601231.nc"
    )
    cmip6_opendap_test__write_nc(
        nc_path,
        year = 2060L,
        variable_id = "tas",
        experiment_id = "ssp585",
        frequency = "day",
        na_corner = TRUE
    )
    doc <- cmip6_opendap_test__file_doc(nc_path)
    cmip6_opendap_test__mock_catalog(doc)

    # Target inside cell (lon [100, 105], lat [0, 5]) where corner (105, 5) = [2, 2] is NA on day 1.
    store_dir <- file.path(tmp, "store-na")
    gcm <- shift_extract(
        shift_cmip6(
            model = "EC-Earth3",
            scenarios = "ssp585",
            member = "r1i1p1f1",
            grid = "gr",
            frequency = "day",
            index_nodes = "https://example.org"
        ),
        sites = shift_site("CornerCity", lon = 102.0, lat = 2.0),
        years = 2060L,
        variables = "tas",
        store = store_dir,
        ui = shift_ui(progress = "none")
    )
    bilin <- shift_data(gcm, n = Inf, spatial = "bilinear")
    expect_true(is.na(bilin$value[[1L]]))
    expect_false(anyNA(bilin$value[-1L]))
    mean_dt <- shift_data(gcm, n = Inf, spatial = "mean")
    expect_true(is.na(mean_dt$value[[1L]]))
    near_dt <- shift_data(gcm, n = Inf, spatial = "nearest")
    # Nearest corner to (102, 2) is (100, 0) = [1, 1], which is non-NA.
    expect_false(is.na(near_dt$value[[1L]]))
})

test_that("shift_extract(shift_cmip6()) acquires 10 cities x 2 SSPs + historical without EPWs, supports incremental append, and exposes shift_data()", {
    skip_on_cran()
    tmp <- withr::local_tempdir()
    withr::local_options(epwshiftr.cmip6.workers = 1L)

    nc_dir <- file.path(tmp, "nc")
    dir.create(nc_dir)
    f_hist <- file.path(
        nc_dir,
        "tas_day_EC-Earth3_historical_r1i1p1f1_gr_20190101-20201231.nc"
    )
    f_126 <- file.path(
        nc_dir,
        "tas_day_EC-Earth3_ssp126_r1i1p1f1_gr_20600101-20601231.nc"
    )
    f_585 <- file.path(
        nc_dir,
        "tas_day_EC-Earth3_ssp585_r1i1p1f1_gr_20600101-20601231.nc"
    )

    cmip6_opendap_test__write_nc(
        f_hist,
        2019L,
        "tas",
        "historical",
        n_years = 2L,
        frequency = "day"
    )
    cmip6_opendap_test__write_nc(
        f_126,
        2060L,
        "tas",
        "ssp126",
        n_years = 1L,
        frequency = "day"
    )
    cmip6_opendap_test__write_nc(
        f_585,
        2060L,
        "tas",
        "ssp585",
        n_years = 1L,
        frequency = "day"
    )

    catalog <- data.table::rbindlist(list(
        cmip6_opendap_test__file_doc(
            f_hist,
            "tas",
            "historical",
            "day",
            "2019-01-01T00:00:00Z",
            "2020-12-31T23:59:59Z"
        ),
        cmip6_opendap_test__file_doc(
            f_126,
            "tas",
            "ssp126",
            "day",
            "2060-01-01T00:00:00Z",
            "2060-12-31T23:59:59Z"
        ),
        cmip6_opendap_test__file_doc(
            f_585,
            "tas",
            "ssp585",
            "day",
            "2060-01-01T00:00:00Z",
            "2060-12-31T23:59:59Z"
        )
    ))
    cmip6_opendap_test__mock_catalog(catalog)

    cities_df <- data.frame(
        id = paste0("City", sprintf("%02d", 1:10)),
        lon = seq(102.5, 138.5, length.out = 10L),
        lat = seq(2.5, 42.5, length.out = 10L),
        stringsAsFactors = FALSE
    )
    sites10 <- shift_sites(cities_df)
    store_dir <- file.path(tmp, "shared-store")

    gcm <- shift_extract(
        shift_cmip6(
            model = "EC-Earth3",
            scenarios = c("ssp126", "ssp585"),
            member = "r1i1p1f1",
            grid = "gr",
            frequency = "day",
            index_nodes = "https://example.org"
        ),
        sites = sites10,
        years = list(historical = 2019:2020, future = 2060L),
        variables = "tas",
        store = store_dir,
        ui = shift_ui(progress = "none")
    )

    expect_true(S7::S7_inherits(gcm, ShiftClimate))
    expect_identical(gcm@meta$storage, "subset_blocks")
    expect_identical(shift_status(gcm), "extracted")
    expect_true(isTRUE(gcm@meta$complete))

    # Inspect raw 2x2 neighborhood and interpolated tables via shift_data().
    raw_city1 <- shift_data(
        gcm,
        sites = "City01",
        experiments = "ssp585",
        variables = "tas",
        spatial = "raw_neighborhood",
        n = Inf
    )
    expect_identical(nrow(raw_city1), 366L * 4L)
    expect_true(all(
        c(
            "ind_lat",
            "ind_lon",
            "grid_lat",
            "grid_lon",
            "corner_role",
            "experiment_id",
            "frequency"
        ) %in%
            names(raw_city1)
    ))
    expect_identical(unique(raw_city1$experiment_id), "ssp585")
    expect_identical(unique(raw_city1$frequency), "day")

    pt_city1 <- shift_data(
        gcm,
        sites = "City01",
        experiments = c("historical", "ssp126", "ssp585"),
        spatial = "bilinear",
        n = Inf
    )
    expect_identical(nrow(pt_city1), 731L + 366L + 366L)
    expect_setequal(
        unique(pt_city1$experiment_id),
        c("historical", "ssp126", "ssp585")
    )

    # Also verify shift_data() works directly on an EsgStore handle + coordinate matching.
    st <- esg_store(store_dir, create = FALSE)
    on.exit(st$close(), add = TRUE)
    renamed <- shift_site(
        "AliasCity01",
        lon = cities_df$lon[[1L]],
        lat = cities_df$lat[[1L]]
    )
    from_store <- shift_data(
        st,
        sites = renamed,
        experiments = "ssp126",
        spatial = "nearest",
        n = Inf
    )
    expect_identical(nrow(from_store), 366L)
    expect_identical(unique(from_store$site_id), "AliasCity01")
    st$close()

    # Incremental re-run: adding an 11th city preserves all prior block hashes
    # and does not re-download existing 10 cities.
    blocks_before <- subset_status(store_dir, "blocks")
    cities11 <- rbind(
        cities_df,
        data.frame(
            id = "City11",
            lon = 141.5,
            lat = 47.5,
            stringsAsFactors = FALSE
        )
    )
    gcm11 <- shift_extract(
        shift_cmip6(
            model = "EC-Earth3",
            scenarios = c("ssp126", "ssp585"),
            member = "r1i1p1f1",
            grid = "gr",
            frequency = "day",
            index_nodes = "https://example.org"
        ),
        sites = shift_sites(cities11),
        years = list(historical = 2019:2020, future = 2060L),
        variables = "tas",
        store = store_dir,
        ui = shift_ui(progress = "none")
    )
    expect_identical(shift_status(gcm11), "extracted")
    blocks_after <- subset_status(store_dir, "blocks")
    expect_true(all(blocks_before$block_id %in% blocks_after$block_id))
    city11_dt <- shift_data(
        gcm11,
        sites = "City11",
        experiments = "ssp585",
        spatial = "nearest",
        n = Inf
    )
    expect_identical(nrow(city11_dt), 366L)
})

test_that("shift_extract(shift_cmip6()) supports acquisition = 'auto' HTTP fallback and acquisition = 'http' into subset_blocks", {
    skip_on_cran()
    tmp <- withr::local_tempdir()
    withr::local_options(epwshiftr.cmip6.workers = 1L)

    nc_path <- file.path(
        tmp,
        "tas_day_EC-Earth3_ssp585_r1i1p1f1_gr_20600101-20601231.nc"
    )
    cmip6_opendap_test__write_nc(
        nc_path,
        2060L,
        "tas",
        "ssp585",
        frequency = "day"
    )

    # Case 1: acquisition = "auto" when file exposes HTTPServer only (no OPeNDAP).
    doc_http_only <- cmip6_opendap_test__file_doc(
        nc_path,
        variable_id = "tas",
        experiment_id = "ssp585",
        frequency = "day",
        include_opendap = FALSE,
        include_download = TRUE,
        download_url = nc_path
    )
    cmip6_opendap_test__mock_catalog(doc_http_only)

    store_auto <- file.path(tmp, "store-auto")
    site <- shift_site("Guangzhou", lon = 113.2644, lat = 23.1291)
    gcm_auto <- shift_extract(
        shift_cmip6(
            model = "EC-Earth3",
            scenarios = "ssp585",
            member = "r1i1p1f1",
            grid = "gr",
            frequency = "day",
            index_nodes = "https://example.org"
        ),
        sites = site,
        years = 2060L,
        variables = "tas",
        acquisition = "auto",
        store = store_auto,
        ui = shift_ui(progress = "none")
    )
    expect_identical(shift_status(gcm_auto), "extracted")
    expect_true(isTRUE(gcm_auto@meta$complete))
    dt_auto <- shift_data(gcm_auto, n = Inf, spatial = "bilinear")
    expect_identical(nrow(dt_auto), 366L)

    st_auto <- esg_store(store_auto, create = FALSE)
    on.exit(st_auto$close(), add = TRUE)
    src_auto <- subset_store__read_sources(store__conn(st_auto))
    expect_identical(src_auto$acquisition_method, "http")
    st_auto$close()

    # Case 2: acquisition = "http" bypasses OPeNDAP directly and slices 2x2 into subset_blocks.
    doc_both <- cmip6_opendap_test__file_doc(
        nc_path,
        variable_id = "tas",
        experiment_id = "ssp585",
        frequency = "day",
        opendap_url = "https://unreachable.invalid/thredds/dodsC/tas.nc",
        download_url = nc_path,
        include_opendap = TRUE,
        include_download = TRUE
    )
    cmip6_opendap_test__mock_catalog(doc_both)

    store_http <- file.path(tmp, "store-http")
    gcm_http <- shift_extract(
        shift_cmip6(
            model = "EC-Earth3",
            scenarios = "ssp585",
            member = "r1i1p1f1",
            grid = "gr",
            frequency = "day",
            index_nodes = "https://example.org"
        ),
        sites = site,
        years = 2060L,
        variables = "tas",
        acquisition = "http",
        store = store_http,
        ui = shift_ui(progress = "none")
    )
    expect_identical(shift_status(gcm_http), "extracted")
    dt_http <- shift_data(gcm_http, n = Inf, spatial = "bilinear")
    expect_equal(dt_http$value, dt_auto$value, tolerance = 0)
})

test_that("strict frequency matching rejects day <-> mon mismatches across shift_extract, shift_morph, and shift_epw_future", {
    skip_on_cran()
    tmp <- withr::local_tempdir()
    withr::local_options(epwshiftr.cmip6.workers = 1L)

    # 1. Conflicting frequency in shift_extract(shift_cmip6(frequency = "day"), transform = monthly_transform(...))
    expect_error(
        shift_extract(
            shift_cmip6(
                model = "EC-Earth3",
                scenarios = "ssp585",
                frequency = "day",
                index_nodes = "https://example.org"
            ),
            sites = shift_site("Guangzhou", lon = 113.2644, lat = 23.1291),
            years = 2060L,
            transform = monthly_transform("epwshiftr"),
            store = file.path(tmp, "store-mismatch-1"),
            ui = shift_ui(progress = "none")
        ),
        class = "epwshiftr_frequency_mismatch"
    )

    # 2. Daily data stored in subset_blocks cannot be silently fed to monthly_transform() in shift_morph() or shift_epw_future().
    nc_day <- file.path(
        tmp,
        "tas_day_EC-Earth3_ssp585_r1i1p1f1_gr_20600101-20601231.nc"
    )
    nc_hist <- file.path(
        tmp,
        "tas_day_EC-Earth3_historical_r1i1p1f1_gr_20190101-20191231.nc"
    )
    cmip6_opendap_test__write_nc(
        nc_day,
        2060L,
        "tas",
        "ssp585",
        frequency = "day"
    )
    cmip6_opendap_test__write_nc(
        nc_hist,
        2019L,
        "tas",
        "historical",
        frequency = "day"
    )
    catalog <- data.table::rbindlist(list(
        cmip6_opendap_test__file_doc(
            nc_day,
            "tas",
            "ssp585",
            "day",
            "2060-01-01T00:00:00Z",
            "2060-12-31T23:59:59Z"
        ),
        cmip6_opendap_test__file_doc(
            nc_hist,
            "tas",
            "historical",
            "day",
            "2019-01-01T00:00:00Z",
            "2019-12-31T23:59:59Z"
        )
    ))
    cmip6_opendap_test__mock_catalog(catalog)

    store_day <- file.path(tmp, "store-day")
    epw <- get_cache_epw()
    epw_site <- shift_site(
        "Guangzhou",
        lon = 113.2644,
        lat = 23.1291,
        epw = epw
    )
    gcm_day <- shift_extract(
        shift_cmip6(
            model = "EC-Earth3",
            scenarios = "ssp585",
            member = "r1i1p1f1",
            grid = "gr",
            frequency = "day",
            index_nodes = "https://example.org"
        ),
        sites = shift_site("Guangzhou", lon = 113.2644, lat = 23.1291),
        years = list(historical = 2019L, ssp585 = 2060L),
        variables = "tas",
        store = store_day,
        ui = shift_ui(progress = "none")
    )

    expect_error(
        shift_morph(
            gcm_day,
            baseline = epw_site,
            transform = monthly_transform("epwshiftr"),
            reference = shift_reference(2019L),
            ui = shift_ui(progress = "none")
        ),
        class = "epwshiftr_frequency_mismatch"
    )
    expect_error(
        shift_epw_future(
            sites = epw_site,
            climate = shift_cmip6(
                model = "EC-Earth3",
                scenarios = "ssp585",
                member = "r1i1p1f1",
                grid = "gr",
                index_nodes = "https://example.org"
            ),
            periods = list(`2060s` = 2060L),
            transform = monthly_transform("epwshiftr"),
            reference = shift_reference(2019L),
            dir = file.path(tmp, "out-mismatch"),
            store = store_day,
            ui = shift_ui(progress = "none")
        ),
        class = "epwshiftr_frequency_mismatch"
    )
})

test_that("Stage 2 subset_blocks feeds shift_morph() and Stage 3 shift_epw_future() with 0 remote calls and max |diff| == 0 vs legacy extraction_result", {
    skip_on_cran()
    tmp <- withr::local_tempdir()
    withr::local_options(
        epwshiftr.cmip6.workers = 1L,
        epwshiftr.dir.cache = file.path(tmp, "cache")
    )

    nc_dir <- file.path(tmp, "nc")
    dir.create(nc_dir)
    f_fut_tas <- file.path(
        nc_dir,
        "tas_day_EC-Earth3_ssp585_r1i1p1f1_gr_20600101-20601231.nc"
    )
    f_hist_tas <- file.path(
        nc_dir,
        "tas_day_EC-Earth3_historical_r1i1p1f1_gr_20190101-20201231.nc"
    )
    cmip6_opendap_test__write_nc(
        f_fut_tas,
        2060L,
        "tas",
        "ssp585",
        n_years = 1L,
        frequency = "day"
    )
    cmip6_opendap_test__write_nc(
        f_hist_tas,
        2019L,
        "tas",
        "historical",
        n_years = 2L,
        frequency = "day"
    )

    catalog <- data.table::rbindlist(list(
        cmip6_opendap_test__file_doc(
            f_fut_tas,
            "tas",
            "ssp585",
            "day",
            "2060-01-01T00:00:00Z",
            "2060-12-31T23:59:59Z"
        ),
        cmip6_opendap_test__file_doc(
            f_hist_tas,
            "tas",
            "historical",
            "day",
            "2019-01-01T00:00:00Z",
            "2020-12-31T23:59:59Z"
        )
    ))
    mock_cnt <- cmip6_opendap_test__mock_catalog(catalog)

    shared_store <- file.path(tmp, "shared-store")
    stage2_site <- shift_site("Guangzhou", lon = 113.2644, lat = 23.1291)
    tr <- daily_transform("epwshiftr", variables = "temperature")

    # Stage 2: acquire raw 2x2 neighborhoods into shared_store (no baseline EPW!).
    gcm <- shift_extract(
        shift_cmip6(
            model = "EC-Earth3",
            scenarios = "ssp585",
            member = "r1i1p1f1",
            grid = "gr",
            frequency = "day",
            index_nodes = "https://example.org"
        ),
        sites = stage2_site,
        years = list(historical = 2019:2020, ssp585 = 2060L),
        variables = "tas",
        extraction_method = "bilinear",
        store = shared_store,
        ui = shift_ui(progress = "none")
    )
    expect_identical(shift_status(gcm), "extracted")

    # Direct shift_morph() on subset_blocks ShiftClimate -> zero network calls.
    epw <- get_cache_epw()
    renamed_site <- shift_site(
        "Guangzhou-tmy",
        lon = 113.2644,
        lat = 23.1291,
        epw = epw
    )
    calls_before <- mock_cnt$n
    morphed_sub <- suppressWarnings(shift_morph(
        gcm,
        baseline = renamed_site,
        transform = tr,
        reference = shift_reference(2019:2020),
        strict = FALSE,
        ui = shift_ui(progress = "none")
    ))
    expect_identical(mock_cnt$n, calls_before)
    expect_identical(shift_status(morphed_sub), "morphed")
    data_sub <- shift_data(morphed_sub, n = Inf)
    expect_true(nrow(data_sub) == 8760L)

    # Stage 3: shift_epw_future(..., store = shared_store) with renamed site_id
    # MUST make 0 remote ESGF/OPeNDAP calls!
    testthat::local_mocked_bindings(
        query__collect = function(...) {
            stop(
                "Remote ESGF query should not be called when subset_blocks satisfies demand."
            )
        }
    )
    out_sub <- file.path(tmp, "out-stage3")
    batch_sub <- suppressWarnings(shift_epw_future(
        sites = renamed_site,
        climate = shift_cmip6(
            model = "EC-Earth3",
            scenarios = "ssp585",
            member = "r1i1p1f1",
            grid = "gr",
            frequency = "day",
            index_nodes = "https://example.org"
        ),
        periods = list(`2060s` = 2060L),
        transform = tr,
        reference = shift_reference(2019:2020),
        dir = out_sub,
        store = shared_store,
        control = shift_control(extraction_method = "bilinear", strict = FALSE),
        ui = shift_ui(progress = "none")
    ))
    expect_identical(shift_status(batch_sub), "completed")
    outs_sub <- shift_outputs(batch_sub)
    expect_identical(nrow(outs_sub), 1L)
    expect_true(file.exists(outs_sub$export_path[[1L]]))
    epw_from_subset <- EpwFile$new(outs_sub$export_path[[1L]])$data()

    # Compare against legacy extraction_result path in a fresh store (with catalog restored).
    cmip6_opendap_test__mock_catalog(catalog)
    legacy_store <- file.path(tmp, "legacy-store")
    out_leg <- file.path(tmp, "out-legacy")
    # Also mock Dataset catalog for legacy discovery.
    testthat::local_mocked_bindings(
        query__collect = function(
            index_node,
            params,
            required_fields = NULL,
            ...
        ) {
            type <- query_param__value(params$type())
            exps <- as.character(shift_test__param_value(
                params,
                "experiment_id"
            ))
            if (identical(type, "Dataset")) {
                docs <- data.table::rbindlist(
                    lapply(
                        if (length(exps)) exps else c("ssp585", "historical"),
                        function(ex) {
                            d <- esgf_test__dataset_docs(
                                "tas",
                                frequency = "day"
                            )
                            d$grid_label <- "gr"
                            d$table_id <- "day"
                            d$experiment_id <- ex
                            d$activity_id <- if (identical(ex, "historical")) {
                                "CMIP"
                            } else {
                                "ScenarioMIP"
                            }
                            d
                        }
                    ),
                    fill = TRUE
                )
            } else {
                docs <- if (length(exps)) {
                    catalog[catalog$experiment_id %in% exps]
                } else {
                    catalog
                }
            }
            fields <- query_param__value(params$fields())
            if (is.null(fields) || identical(fields, "*")) {
                fields <- names(docs)
            }
            params$fields(unique(c(fields, required_fields)))
            response <- esgf_test__response(as.data.frame(docs))
            list(
                response = response,
                docs = response$response$docs,
                parameter = params
            )
        }
    )
    batch_leg <- suppressWarnings(shift_epw_future(
        sites = renamed_site,
        climate = shift_cmip6(
            model = "EC-Earth3",
            scenarios = "ssp585",
            member = "r1i1p1f1",
            grid = "gr",
            frequency = "day",
            table = "day",
            index_nodes = "https://example.org"
        ),
        periods = list(`2060s` = 2060L),
        transform = tr,
        reference = shift_reference(2019:2020),
        dir = out_leg,
        store = legacy_store,
        control = shift_control(extraction_method = "bilinear", strict = FALSE),
        ui = shift_ui(progress = "none")
    ))
    expect_identical(shift_status(batch_leg), "completed")
    epw_from_legacy <- EpwFile$new(shift_outputs(batch_leg)$export_path[[
        1L
    ]])$data()

    expect_equal(
        epw_from_subset$dry_bulb_temperature,
        epw_from_legacy$dry_bulb_temperature,
        tolerance = 1e-12
    )
    expect_equal(
        max(abs(
            epw_from_subset$dry_bulb_temperature -
                epw_from_legacy$dry_bulb_temperature
        )),
        0,
        tolerance = 1e-12
    )
})

test_that("shift_extract(shift_cmip6()) fails over across OPeNDAP replicas when the first replica errors", {
    skip_on_cran()
    tmp <- withr::local_tempdir()
    withr::local_options(epwshiftr.cmip6.workers = 1L)

    good_nc <- file.path(
        tmp,
        "tas_day_EC-Earth3_ssp585_r1i1p1f1_gr_20600101-20601231.nc"
    )
    bad_nc <- file.path(tmp, "corrupt_replica.nc")
    cmip6_opendap_test__write_nc(
        good_nc,
        2060L,
        "tas",
        "ssp585",
        frequency = "day"
    )
    writeBin(raw(16L), bad_nc)

    # Replica 1 points to a corrupt/unreadable NetCDF on node A; Replica 2 points
    # to the valid NetCDF on node B with identical checksum/version/logical_id.
    doc_bad <- cmip6_opendap_test__file_doc(
        good_nc,
        variable_id = "tas",
        experiment_id = "ssp585",
        frequency = "day",
        opendap_url = bad_nc,
        include_download = FALSE,
        data_node = "broken-node.example.org",
        replica = FALSE,
        suffix = "-r1",
        same_logical = TRUE
    )
    doc_good <- cmip6_opendap_test__file_doc(
        good_nc,
        variable_id = "tas",
        experiment_id = "ssp585",
        frequency = "day",
        opendap_url = good_nc,
        include_download = FALSE,
        data_node = "healthy-node.example.org",
        replica = TRUE,
        suffix = "-r2",
        same_logical = TRUE
    )
    cmip6_opendap_test__mock_catalog(data.table::rbindlist(list(
        doc_bad,
        doc_good
    )))

    store_dir <- file.path(tmp, "store-failover")
    gcm <- shift_extract(
        shift_cmip6(
            model = "EC-Earth3",
            scenarios = "ssp585",
            member = "r1i1p1f1",
            grid = "gr",
            frequency = "day",
            index_nodes = "https://example.org"
        ),
        sites = shift_site("Guangzhou", lon = 113.2644, lat = 23.1291),
        years = 2060L,
        variables = "tas",
        acquisition = "opendap",
        store = store_dir,
        ui = shift_ui(progress = "none")
    )
    expect_identical(shift_status(gcm), "extracted")
    expect_true(isTRUE(gcm@meta$complete))
    att <- subset_status(store_dir, "attempts")
    expect_true(any(!att$success & att$data_node == "broken-node.example.org"))
    expect_true(any(att$success & att$data_node == "healthy-node.example.org"))
    dt <- shift_data(gcm, n = Inf, spatial = "nearest")
    expect_identical(nrow(dt), 366L)
})

test_that("bilinear weights clamp safely on cell west boundary (x1 - 5e-7 and 0 - 5e-7) and dateline wrap", {
    # Cell [110, 115] x [20, 25], coordinate-matched target sitting 5e-7 deg west of 110.
    corners <- data.table::data.table(
        ind_lat = c(5L, 5L, 6L, 6L),
        ind_lon = c(3L, 4L, 3L, 4L),
        grid_lat = c(20, 20, 25, 25),
        grid_lon = c(110, 115, 110, 115),
        role = c("lower_left", "lower_right", "upper_left", "upper_right")
    )
    w_west <- subset_adapter__corner_weights(
        corners,
        lat = 22.5,
        lon = 110 - 5e-7,
        method = "bilinear"
    )
    expect_true(all(w_west$weight >= 0 & w_west$weight <= 1))
    expect_equal(sum(w_west$weight), 1, tolerance = 1e-12)
    expect_equal(w_west$weight, c(0.5, 0, 0.5, 0), tolerance = 1e-12)

    # Cell [0, 5] x [10, 15], target at -5e-7 deg (wraps to 359.9999995 in 0..360).
    corners_zero <- data.table::data.table(
        ind_lat = c(1L, 1L, 2L, 2L),
        ind_lon = c(1L, 2L, 1L, 2L),
        grid_lat = c(10, 10, 15, 15),
        grid_lon = c(0, 5, 0, 5),
        role = c("lower_left", "lower_right", "upper_left", "upper_right")
    )
    w_zero <- subset_adapter__corner_weights(
        corners_zero,
        lat = 12.5,
        lon = -5e-7,
        method = "bilinear"
    )
    expect_true(all(w_zero$weight >= 0 & w_zero$weight <= 1))
    expect_equal(sum(w_zero$weight), 1, tolerance = 1e-12)

    # Dateline-crossing cell [358, 2] x [10, 15], target at -1 deg (= 359 deg).
    corners_dl <- data.table::data.table(
        ind_lat = c(1L, 1L, 2L, 2L),
        ind_lon = c(1L, 2L, 1L, 2L),
        grid_lat = c(10, 10, 15, 15),
        grid_lon = c(358, 2, 358, 2),
        role = c("lower_left", "lower_right", "upper_left", "upper_right")
    )
    w_dl <- subset_adapter__corner_weights(
        corners_dl,
        lat = 12.5,
        lon = -1.0,
        method = "bilinear"
    )
    expect_true(all(w_dl$weight >= 0 & w_dl$weight <= 1))
    expect_equal(sum(w_dl$weight), 1, tolerance = 1e-12)
    expect_equal(w_dl$weight, c(0.375, 0.125, 0.375, 0.125), tolerance = 1e-12)

    # Target genuinely outside cell must abort rather than extrapolate.
    expect_error(
        subset_adapter__corner_weights(
            corners,
            lat = 22.5,
            lon = 109.5,
            method = "bilinear"
        ),
        "outside"
    )
})

test_that("shift_extract() accepts data.frame sites directly, splits non-contiguous year runs, and shift_status() persists cleanly", {
    skip_on_cran()
    tmp <- withr::local_tempdir()
    withr::local_options(epwshiftr.cmip6.workers = 1L)

    f1 <- file.path(
        tmp,
        "tas_day_EC-Earth3_ssp585_r1i1p1f1_gr_20410101-20411231.nc"
    )
    f2 <- file.path(
        tmp,
        "tas_day_EC-Earth3_ssp585_r1i1p1f1_gr_20810101-20811231.nc"
    )
    cmip6_opendap_test__write_nc(f1, 2041L, "tas", "ssp585", frequency = "day")
    cmip6_opendap_test__write_nc(f2, 2081L, "tas", "ssp585", frequency = "day")
    catalog <- data.table::rbindlist(list(
        cmip6_opendap_test__file_doc(
            f1,
            "tas",
            "ssp585",
            "day",
            "2041-01-01T00:00:00Z",
            "2041-12-31T23:59:59Z",
            suffix = "-2041"
        ),
        cmip6_opendap_test__file_doc(
            f2,
            "tas",
            "ssp585",
            "day",
            "2081-01-01T00:00:00Z",
            "2081-12-31T23:59:59Z",
            suffix = "-2081"
        )
    ))
    cmip6_opendap_test__mock_catalog(catalog)

    store_dir <- file.path(tmp, "store-df")
    df_sites <- data.frame(
        id = "Guangzhou",
        lon = 113.2644,
        lat = 23.1291,
        stringsAsFactors = FALSE
    )
    gcm <- shift_extract(
        shift_cmip6(
            model = "EC-Earth3",
            scenarios = "ssp585",
            member = "r1i1p1f1",
            grid = "gr",
            frequency = "day",
            index_nodes = "https://example.org"
        ),
        sites = df_sites,
        years = list(mid = 2041L, late = 2081L),
        variables = "tas",
        store = store_dir,
        ui = shift_ui(progress = "none")
    )
    expect_identical(shift_status(gcm), "extracted")
    # Non-contiguous years must create 2 tight request windows (not 2041..2081).
    expect_identical(length(gcm@ids$request_id), 2L)

    # Round-trip via stage ref must preserve shift_status() == "extracted" from live DuckDB.
    ref <- shift_persist__stage_ref(gcm)
    restored <- shift_persist__stage_from_ref(ref)
    expect_identical(shift_status(restored), "extracted")
})

test_that("partial-coverage root store falls back cleanly to remote ESGF without truncating years or aborting on missing models", {
    skip_on_cran()
    tmp <- withr::local_tempdir()
    withr::local_options(
        epwshiftr.cmip6.workers = 1L,
        epwshiftr.dir.cache = file.path(tmp, "cache")
    )

    # Store ONLY year 2060 in shared_store; Stage 3 requests 2060:2061.
    f_2060 <- file.path(
        tmp,
        "tas_day_EC-Earth3_ssp585_r1i1p1f1_gr_20600101-20601231.nc"
    )
    f_2061 <- file.path(
        tmp,
        "tas_day_EC-Earth3_ssp585_r1i1p1f1_gr_20610101-20611231.nc"
    )
    f_hist <- file.path(
        tmp,
        "tas_day_EC-Earth3_historical_r1i1p1f1_gr_20190101-20201231.nc"
    )
    cmip6_opendap_test__write_nc(
        f_2060,
        2060L,
        "tas",
        "ssp585",
        frequency = "day"
    )
    cmip6_opendap_test__write_nc(
        f_2061,
        2061L,
        "tas",
        "ssp585",
        frequency = "day"
    )
    cmip6_opendap_test__write_nc(
        f_hist,
        2019L,
        "tas",
        "historical",
        n_years = 2L,
        frequency = "day"
    )

    cat_partial <- data.table::rbindlist(list(
        cmip6_opendap_test__file_doc(
            f_2060,
            "tas",
            "ssp585",
            "day",
            "2060-01-01T00:00:00Z",
            "2060-12-31T23:59:59Z",
            suffix = "-2060"
        ),
        cmip6_opendap_test__file_doc(
            f_hist,
            "tas",
            "historical",
            "day",
            "2019-01-01T00:00:00Z",
            "2020-12-31T23:59:59Z",
            suffix = "-hist"
        )
    ))
    cmip6_opendap_test__mock_catalog(cat_partial)

    shared_store <- file.path(tmp, "shared-partial")
    site <- shift_site(
        "Guangzhou",
        lon = 113.2644,
        lat = 23.1291,
        epw = get_cache_epw()
    )
    gcm <- shift_extract(
        shift_cmip6(
            model = "EC-Earth3",
            scenarios = "ssp585",
            member = "r1i1p1f1",
            grid = "gr",
            frequency = "day",
            index_nodes = "https://example.org"
        ),
        sites = site,
        years = list(historical = 2019:2020, ssp585 = 2060L),
        variables = "tas",
        store = shared_store,
        ui = shift_ui(progress = "none")
    )
    expect_identical(shift_status(gcm), "extracted")

    # Requesting 2060:2061 must NOT falsely certify from 2060-only root store.
    disc_missing_yr <- subset_adapter__batch_discovery(
        store_root = shared_store,
        climate = shift_cmip6(
            model = "EC-Earth3",
            scenarios = "ssp585",
            member = "r1i1p1f1",
            grid = "gr",
            frequency = "day"
        ),
        transforms = shift_batch__transforms(daily_transform(
            "epwshiftr",
            variables = "temperature"
        )),
        periods = shift_spec__periods_from_input(list(`2060s` = 2060:2061)),
        references = list(list(
            reference = shift_reference(2019:2020),
            observed_reference = NULL
        )),
        sites = data.table::data.table(site_id = "Guangzhou", site = list(site))
    )
    expect_null(disc_missing_yr)

    # Requesting 2 models when root store only holds 1 must return NULL (clean ESGF fallback), not abort.
    disc_missing_mdl <- subset_adapter__batch_discovery(
        store_root = shared_store,
        climate = shift_cmip6(
            model = c("EC-Earth3", "MPI-ESM1-2-HR"),
            scenarios = "ssp585",
            member = "r1i1p1f1",
            grid = "gr",
            frequency = "day"
        ),
        transforms = shift_batch__transforms(daily_transform(
            "epwshiftr",
            variables = "temperature"
        )),
        periods = shift_spec__periods_from_input(list(`2060s` = 2060L)),
        references = list(list(
            reference = shift_reference(2019:2020),
            observed_reference = NULL
        )),
        sites = data.table::data.table(site_id = "Guangzhou", site = list(site))
    )
    expect_null(disc_missing_mdl)

    # Full remote fallback on 2060:2061 must query remote ESGF instead of hijacking via 2060-only subset_blocks.
    remote_hits <- 0L
    cat_full <- data.table::rbindlist(list(
        cat_partial,
        cmip6_opendap_test__file_doc(
            f_2061,
            "tas",
            "ssp585",
            "day",
            "2061-01-01T00:00:00Z",
            "2061-12-31T23:59:59Z",
            suffix = "-2061"
        )
    ))
    testthat::local_mocked_bindings(
        query__collect = function(
            index_node,
            params,
            required_fields = NULL,
            ...
        ) {
            remote_hits <<- remote_hits + 1L
            type <- query_param__value(params$type())
            exps <- as.character(shift_test__param_value(
                params,
                "experiment_id"
            ))
            if (identical(type, "Dataset")) {
                docs <- data.table::rbindlist(
                    lapply(
                        if (length(exps)) exps else c("ssp585", "historical"),
                        function(ex) {
                            d <- esgf_test__dataset_docs(
                                "tas",
                                frequency = "day"
                            )
                            d$grid_label <- "gr"
                            d$table_id <- "day"
                            d$experiment_id <- ex
                            d$activity_id <- if (identical(ex, "historical")) {
                                "CMIP"
                            } else {
                                "ScenarioMIP"
                            }
                            d
                        }
                    ),
                    fill = TRUE
                )
            } else {
                docs <- if (length(exps)) {
                    cat_full[cat_full$experiment_id %in% exps]
                } else {
                    cat_full
                }
            }
            fields <- query_param__value(params$fields())
            if (is.null(fields) || identical(fields, "*")) {
                fields <- names(docs)
            }
            params$fields(unique(c(fields, required_fields)))
            response <- esgf_test__response(as.data.frame(docs))
            list(
                response = response,
                docs = response$response$docs,
                parameter = params
            )
        }
    )
    batch <- suppressWarnings(shift_epw_future(
        sites = site,
        climate = shift_cmip6(
            model = "EC-Earth3",
            scenarios = "ssp585",
            member = "r1i1p1f1",
            grid = "gr",
            frequency = "day",
            table = "day",
            index_nodes = "https://example.org"
        ),
        periods = list(`2060s` = 2060:2061),
        transform = daily_transform("epwshiftr", variables = "temperature"),
        reference = shift_reference(2019:2020),
        dir = file.path(tmp, "out-partial-fallback"),
        store = shared_store,
        control = shift_control(strict = FALSE),
        ui = shift_ui(progress = "none")
    ))
    expect_true(remote_hits > 0L)
    expect_identical(shift_status(batch), "completed")
})

test_that("shift_extract(shift_cmip6()) omits remote datetime_range and filters multi-file monthly catalogs locally", {
    skip_on_cran()
    tmp <- withr::local_tempdir()
    withr::local_options(epwshiftr.cmip6.workers = 1L)

    nc_dir <- file.path(tmp, "nc-chunked")
    dir.create(nc_dir)
    f_hist_old <- file.path(
        nc_dir,
        "tas_Amon_EC-Earth3_historical_r1i1p1f1_gr_185001-194912.nc"
    )
    f_hist_ok <- file.path(
        nc_dir,
        "tas_Amon_EC-Earth3_historical_r1i1p1f1_gr_199501-199612.nc"
    )
    f_fut_1 <- file.path(
        nc_dir,
        "tas_Amon_EC-Earth3_ssp585_r1i1p1f1_gr_201501-206412.nc"
    )
    f_fut_2 <- file.path(
        nc_dir,
        "tas_Amon_EC-Earth3_ssp585_r1i1p1f1_gr_206501-210012.nc"
    )
    f_fut_late <- file.path(
        nc_dir,
        "tas_Amon_EC-Earth3_ssp585_r1i1p1f1_gr_210101-215012.nc"
    )
    cmip6_opendap_test__write_nc(
        f_hist_old,
        year = 1850L,
        variable_id = "tas",
        experiment_id = "historical",
        n_years = 1L,
        frequency = "mon"
    )
    cmip6_opendap_test__write_nc(
        f_hist_ok,
        year = 1995L,
        variable_id = "tas",
        experiment_id = "historical",
        n_years = 2L,
        frequency = "mon"
    )
    cmip6_opendap_test__write_nc(
        f_fut_1,
        year = 2064L,
        variable_id = "tas",
        experiment_id = "ssp585",
        n_years = 1L,
        frequency = "mon"
    )
    cmip6_opendap_test__write_nc(
        f_fut_2,
        year = 2065L,
        variable_id = "tas",
        experiment_id = "ssp585",
        n_years = 1L,
        frequency = "mon"
    )
    cmip6_opendap_test__write_nc(
        f_fut_late,
        year = 2101L,
        variable_id = "tas",
        experiment_id = "ssp585",
        n_years = 1L,
        frequency = "mon"
    )

    # Mimic ESGF File catalog responses:
    # - omit datetime_start/datetime_end on future chunks so 201501-206412 and
    #   206501-210012 are matched purely via DRS filename parsing;
    # - attach stale Dataset-level metadata (1850..2014) to f_hist_old
    #   (185001-194912) to verify method = "drs" trusts the DRS filename range
    #   and excludes it for 1995:2014.
    make_esgf_file_doc <- function(
        path,
        experiment_id,
        suffix,
        dt_start = NULL,
        dt_end = NULL
    ) {
        doc <- cmip6_opendap_test__file_doc(
            path,
            variable_id = "tas",
            experiment_id = experiment_id,
            frequency = "mon",
            dt_start = if (is.null(dt_start)) NA_character_ else dt_start,
            dt_end = if (is.null(dt_end)) NA_character_ else dt_end,
            suffix = suffix
        )
        if (is.null(dt_start)) {
            doc$datetime_start <- NULL
        }
        if (is.null(dt_end)) {
            doc$datetime_end <- NULL
        }
        doc
    }
    catalog <- data.table::rbindlist(
        list(
            make_esgf_file_doc(
                f_hist_old,
                "historical",
                "-h1",
                dt_start = "1850-01-16T12:00:00Z",
                dt_end = "2014-12-16T12:00:00Z"
            ),
            make_esgf_file_doc(f_hist_ok, "historical", "-h2"),
            make_esgf_file_doc(f_fut_1, "ssp585", "-f1"),
            make_esgf_file_doc(f_fut_2, "ssp585", "-f2"),
            make_esgf_file_doc(f_fut_late, "ssp585", "-f3")
        ),
        use.names = TRUE,
        fill = TRUE
    )

    seen_dt_ranges <- list()
    incomplete_exps <- character()
    extra_docs <- catalog[0L]
    testthat::local_mocked_bindings(
        query__collect = function(
            index_node,
            params,
            required_fields = NULL,
            ...
        ) {
            dr <- params$datetime_range()
            seen_dt_ranges[[length(seen_dt_ranges) + 1L]] <<- dr
            exps <- as.character(shift_test__param_value(
                params,
                "experiment_id"
            ))
            pool <- if (nrow(extra_docs)) {
                data.table::rbindlist(
                    list(catalog, extra_docs),
                    use.names = TRUE,
                    fill = TRUE
                )
            } else {
                catalog
            }
            # Simulate ORNL ESGF 1.5 Bridge returning 0 rows when remote
            # datetime_range is supplied on File queries.
            docs <- if (!is.null(dr$start) || !is.null(dr$stop)) {
                pool[0L]
            } else if (length(exps)) {
                pool[pool$experiment_id %in% exps]
            } else {
                pool
            }
            fields <- query_param__value(params$fields())
            if (is.null(fields) || identical(fields, "*")) {
                fields <- names(docs)
            }
            params$fields(unique(c(fields, required_fields)))
            response <- esgf_test__response(as.data.frame(docs))
            if (
                length(incomplete_exps) &&
                    nrow(docs) &&
                    any(docs$experiment_id %in% incomplete_exps)
            ) {
                response$response$numFound <- as.integer(nrow(docs) + 3L)
            }
            list(
                response = response,
                docs = response$response$docs,
                parameter = params
            )
        }
    )

    climate <- shift_cmip6(
        model = "EC-Earth3",
        scenarios = "ssp585",
        member = "r1i1p1f1",
        grid = "gr",
        frequency = "mon",
        index_nodes = "ORNL"
    )
    collected <- shift_run__cmip6_collect_files(
        climate = climate,
        exp_years = list(historical = 1995:2014, ssp585 = 2015:2100),
        variables = "tas",
        frequencies = c(tas = "mon")
    )
    expect_true(length(seen_dt_ranges) >= 2L)
    expect_true(all(vapply(
        seen_dt_ranges,
        function(dr) is.null(dr$start) && is.null(dr$stop),
        logical(1L)
    )))
    expect_setequal(
        collected$title,
        basename(c(f_hist_ok, f_fut_1, f_fut_2))
    )
    expect_true(isTRUE(
        opendap__directory(collected$selection())$directory_complete
    ))

    # Verify that an incomplete sub-query (numFound > nrow(docs)) is preserved
    # as directory_complete = FALSE after multi-group merging.
    incomplete_exps <- "ssp585"
    collected_incomplete <- shift_run__cmip6_collect_files(
        climate = climate,
        exp_years = list(historical = 1995:2014, ssp585 = 2015:2100),
        variables = "tas",
        frequencies = c(tas = "mon")
    )
    incomplete_exps <- character()
    expect_false(isTRUE(
        opendap__directory(collected_incomplete$selection())$directory_complete
    ))

    # Verify that records without DRS date tokens are gracefully kept with a
    # warning rather than silently dropped.
    nodates_doc <- esgf_test__file_docs(
        "tas_Amon_EC-Earth3_ssp585_r1i1p1f1_gr_nodates.nc",
        variable_id = "tas",
        frequency = "mon",
        table_id = "Amon"
    )
    nodates_doc$experiment_id <- "ssp585"
    nodates_doc$activity_id <- "ScenarioMIP"
    nodates_doc$datetime_start <- NULL
    nodates_doc$datetime_end <- NULL
    extra_docs <- nodates_doc
    expect_warning(
        collected_nodates <- shift_run__cmip6_collect_files(
            climate = climate,
            exp_years = list(ssp585 = 2015:2100),
            variables = "tas",
            frequencies = c(tas = "mon")
        ),
        "Could not parse a DRS time range"
    )
    extra_docs <- catalog[0L]
    expect_true(
        "tas_Amon_EC-Earth3_ssp585_r1i1p1f1_gr_nodates.nc" %in%
            collected_nodates$title
    )

    # Also verify that if the first experiment group (future) filters down to
    # 0 rows while a later group (historical) has matches, the non-empty group
    # is preserved instead of returning the empty first_result.
    collected_hist_only <- shift_run__cmip6_collect_files(
        climate = climate,
        exp_years = list(historical = 1995:2014, ssp585 = 2200:2210),
        variables = "tas",
        frequencies = c(tas = "mon")
    )
    expect_identical(collected_hist_only$title, basename(f_hist_ok))
    expect_true(isTRUE(
        opendap__directory(collected_hist_only$selection())$directory_complete
    ))

    # End-to-end extraction across both future monthly chunks + historical.
    store_dir <- file.path(tmp, "store-chunked")
    gcm <- shift_extract(
        climate,
        sites = shift_site("ChunkCity", lon = 113.2644, lat = 23.1291),
        years = list(historical = 1995:1996, future = 2064:2065),
        variables = "tas",
        store = store_dir,
        ui = shift_ui(progress = "none")
    )
    expect_identical(shift_status(gcm), "extracted")
    out_dt <- shift_data(gcm, n = Inf, spatial = "nearest")
    expect_identical(nrow(out_dt[experiment_id == "historical"]), 24L)
    expect_identical(nrow(out_dt[experiment_id == "ssp585"]), 24L)
})

test_that("shift_extract(shift_cmip6()) handles empty File catalogs without crashing", {
    skip_on_cran()
    tmp <- withr::local_tempdir()
    withr::local_options(epwshiftr.cmip6.workers = 1L)

    empty_catalog <- esgf_test__file_docs(
        "tas_Amon_EC-Earth3_ssp585_r1i1p1f1_gr_206001-206012.nc",
        variable_id = "tas",
        frequency = "mon",
        table_id = "Amon"
    )[0L]
    cmip6_opendap_test__mock_catalog(empty_catalog)

    gcm <- shift_extract(
        shift_cmip6(
            model = "EC-Earth3",
            scenarios = "ssp585",
            member = "r1i1p1f1",
            grid = "gr",
            frequency = "mon",
            index_nodes = "ORNL"
        ),
        sites = shift_site("EmptyCity", lon = 113.2644, lat = 23.1291),
        years = 2060L,
        variables = "tas",
        store = file.path(tmp, "store-empty"),
        ui = shift_ui(progress = "none")
    )
    expect_s7_class(gcm, ShiftClimate)
    diag_codes <- gcm@diagnostics$code
    expect_true("subset_unmatched_requests" %in% diag_codes)
    expect_true("subset_incomplete_acquisition" %in% diag_codes)
    expect_match(
        gcm@diagnostics$action[[match(
            "subset_incomplete_acquisition",
            diag_codes
        )]],
        "unmatched"
    )
})

test_that("reopened subset_store batch executes offline after original files vanish", {
    skip_on_cran()
    tmp <- withr::local_tempdir()
    withr::local_options(epwshiftr.workers.cmip6 = 1L)

    f_2060 <- file.path(
        tmp,
        "tas_day_EC-Earth3_ssp585_r1i1p1f1_gr_20600101-20601231.nc"
    )
    f_hist <- file.path(
        tmp,
        "tas_day_EC-Earth3_historical_r1i1p1f1_gr_20190101-20201231.nc"
    )
    cmip6_opendap_test__write_nc(
        f_2060,
        2060L,
        "tas",
        "ssp585",
        frequency = "day"
    )
    cmip6_opendap_test__write_nc(
        f_hist,
        2019L,
        "tas",
        "historical",
        n_years = 2L,
        frequency = "day"
    )
    cat_docs <- data.table::rbindlist(list(
        cmip6_opendap_test__file_doc(
            f_2060,
            "tas",
            "ssp585",
            "day",
            "2060-01-01T00:00:00Z",
            "2060-12-31T23:59:59Z",
            suffix = "-2060"
        ),
        cmip6_opendap_test__file_doc(
            f_hist,
            "tas",
            "historical",
            "day",
            "2019-01-01T00:00:00Z",
            "2020-12-31T23:59:59Z",
            suffix = "-hist"
        )
    ))
    cmip6_opendap_test__mock_catalog(cat_docs)

    shared_store <- file.path(tmp, "shared-subset")
    site <- shift_site(
        "Guangzhou",
        lon = 113.2644,
        lat = 23.1291,
        epw = get_cache_epw()
    )
    shift_extract(
        shift_cmip6(
            model = "EC-Earth3",
            scenarios = "ssp585",
            member = "r1i1p1f1",
            grid = "gr",
            frequency = "day",
            index_nodes = "https://example.org"
        ),
        sites = site,
        years = list(historical = 2019:2020, ssp585 = 2060L),
        variables = "tas",
        store = shared_store,
        ui = shift_ui(progress = "none")
    )

    batch <- shift_epw_future(
        site = site,
        climate = shift_cmip6(
            model = "EC-Earth3",
            scenarios = "ssp585",
            member = "r1i1p1f1",
            grid = "gr",
            frequency = "day",
            index_nodes = "https://example.org"
        ),
        periods = 2060L,
        transform = daily_transform("epwshiftr", variables = "temperature"),
        reference = shift_reference(2019:2020),
        dir = file.path(tmp, "out"),
        store = shared_store,
        control = shift_control(dry_run = TRUE),
        ui = shift_ui(progress = "none")
    )
    expect_true(isTRUE(batch@meta$discovery$from_subset_store))
    expect_equal(nrow(batch@meta$shared_plan$acquisitions), 0L)

    unlink(c(f_2060, f_hist))
    reopened <- shift_get(batch@ids$batch_id, store = shared_store)
    expect_identical(
        normalizePath(
            reopened@meta$children[[1L]]@meta$subset_store,
            winslash = "/",
            mustWork = FALSE
        ),
        normalizePath(shared_store, winslash = "/", mustWork = FALSE)
    )
    completed <- suppressWarnings(
        shift_run(reopened, ui = shift_ui(progress = "none"))
    )
    expect_identical(shift_status(completed, refresh = FALSE), "completed")
    outs_re <- shift_outputs(completed, refresh = FALSE)
    expect_true(nrow(outs_re) >= 1L)
    expect_true(all(file.exists(outs_re$export_path)))

    # Prune cached extracts and remove EPW delivery -> offline shift_resume()
    # must rebuild from subset_store without remote catalog/OPeNDAP access.
    expect_gt(
        shift_prune(
            shared_store,
            scope = "extracts",
            dry_run = FALSE
        )$summary$pruned_items[[1L]],
        0L
    )
    unlink(outs_re$export_path)
    testthat::local_mocked_bindings(
        query__collect = function(...) stop("Unexpected remote catalog call"),
        opendap__fetch = function(...) stop("Unexpected remote OPeNDAP call"),
        .package = "epwshiftr"
    )
    resumed_sub <- suppressWarnings(
        shift_resume(completed, ui = shift_ui(progress = "none"))
    )
    expect_identical(shift_status(resumed_sub, refresh = FALSE), "completed")
    expect_true(all(file.exists(outs_re$export_path)))
})

test_that("shift_extract(shift_cmip6()) uses max File page limit and honors epwshiftr.cmip6.* options", {
    skip_on_cran()
    tmp <- withr::local_tempdir()
    captured <- NULL

    remote_doc <- esgf_test__file_docs(
        "tas_Amon_EC-Earth3_ssp585_r1i1p1f1_gr_206001-206012.nc",
        opendap_url = "https://esgf.example.org/thredds/dodsC/tas.nc",
        download_url = "https://esgf.example.org/thredds/fileServer/tas.nc",
        variable_id = "tas",
        frequency = "mon",
        table_id = "Amon",
        datetime_start = "2060-01-01T00:00:00Z",
        datetime_end = "2060-12-31T23:59:59Z"
    )
    remote_doc$experiment_id <- "ssp585"
    remote_doc$activity_id <- "ScenarioMIP"
    cat_counter <- cmip6_opendap_test__mock_catalog(remote_doc)

    local_mocked_bindings(
        opendap__fetch = function(files, requests, dest, ...) {
            captured <<- list(...)
            list(
                dest = dest,
                jobs = data.frame(source_key = character()),
                unmatched_requests = requests[0L],
                directory_complete = TRUE,
                complete = TRUE
            )
        }
    )

    clim <- shift_cmip6(
        model = "EC-Earth3",
        scenarios = "ssp585",
        member = "r1i1p1f1",
        grid = "gr",
        frequency = "mon",
        index_nodes = "ORNL"
    )
    site <- shift_site("OptCity", lon = 113.2644, lat = 23.1291)
    withr::with_options(
        list(
            epwshiftr.cmip6.workers = 6L,
            epwshiftr.cmip6.node_workers = 5L,
            epwshiftr.cmip6.replica_cooldown = 120,
            epwshiftr.cmip6.timeout = 90
        ),
        shift_extract(
            x = clim,
            sites = site,
            years = 2060L,
            variables = "tas",
            acquisition = "auto",
            store = file.path(tmp, "store-opts"),
            ui = shift_ui(progress = "none")
        )
    )

    expect_identical(cat_counter$file_limits, as.integer(this$data_max_limit))
    expect_identical(captured$workers, 6L)
    expect_identical(captured$node_workers, 5L)
    expect_equal(captured$replica_cooldown, 120)
    expect_equal(captured$timeout, 90)
    expect_error(
        withr::with_options(
            list(epwshiftr.cmip6.timeout = 0.05),
            shift_extract(
                x = clim,
                sites = site,
                years = 2060L,
                variables = "tas",
                acquisition = "auto",
                store = file.path(tmp, "store-bad-opt"),
                ui = shift_ui(progress = "none")
            )
        )
    )
})

test_that("shift_extract(acquisition = 'auto') falls back across discovered HTTP mirrors and enforces discovered checksums", {
    skip_on_cran()
    tmp <- withr::local_tempdir()
    withr::local_options(epwshiftr.cmip6.workers = 1L)

    good_nc <- file.path(
        tmp,
        "tas_Amon_EC-Earth3_ssp585_r1i1p1f1_gr_206001-206012.nc"
    )
    bad_nc <- file.path(tmp, "corrupt.nc")
    cmip6_opendap_test__write_nc(
        good_nc,
        2060L,
        "tas",
        "ssp585",
        frequency = "mon"
    )
    writeBin(raw(16L), bad_nc)

    # Initial catalog has a remote non-OPENDAP/non-HTTPServer service (enabling
    # discover = TRUE) and no checksum; discover returns NA OPeNDAP + two
    # HTTPServer URLs on one record (corrupt, then valid).
    doc_init <- cmip6_opendap_test__file_doc(
        good_nc,
        frequency = "mon",
        include_opendap = FALSE,
        include_download = FALSE
    )
    doc_init$url <- I(list(
        "https://eagle.alcf.anl.gov/tas.nc|application/netcdf|GridFTP"
    ))
    doc_init$checksum <- NA_character_
    doc_init$checksum_type <- NA_character_
    doc_init$size <- NA_real_
    cmip6_opendap_test__mock_catalog(doc_init)

    doc_disc <- data.table::copy(doc_init)
    doc_disc$url <- I(list(c(
        sprintf("%s|application/netcdf|HTTPServer", bad_nc),
        sprintf("%s|application/netcdf|HTTPServer", good_nc)
    )))
    plan_ok <- query_result_test_object("File", doc_disc)$access_plan(
        expand = FALSE
    )
    fn_ok <- function(job) plan_ok
    environment(fn_ok) <- list2env(list(plan_ok = plan_ok), parent = baseenv())
    local_mocked_bindings(opendap__discover = fn_ok)

    cmip <- shift_cmip6(
        model = "EC-Earth3",
        scenarios = "ssp585",
        member = "r1i1p1f1",
        grid = "gr",
        frequency = "mon",
        index_nodes = "https://example.org"
    )
    site <- shift_site("Guangzhou", lon = 113.2644, lat = 23.1291)
    gcm <- shift_extract(
        cmip,
        sites = site,
        years = 2060L,
        variables = "tas",
        acquisition = "auto",
        store = file.path(tmp, "store-ok"),
        ui = shift_ui(progress = "none")
    )
    expect_identical(shift_status(gcm), "extracted")
    expect_true(isTRUE(gcm@meta$complete))
    expect_identical(nrow(shift_data(gcm, n = Inf, spatial = "raw")), 48L)

    # Mismatched checksum supplied during discovery must reject HTTP fallback.
    doc_bad_chk <- data.table::copy(doc_disc)
    doc_bad_chk$checksum_type <- "SHA256"
    doc_bad_chk$checksum <- strrep("0", 64L)
    plan_bad <- query_result_test_object("File", doc_bad_chk)$access_plan(
        expand = FALSE
    )
    fn_bad <- function(job) plan_bad
    environment(fn_bad) <- list2env(
        list(plan_bad = plan_bad),
        parent = baseenv()
    )
    local_mocked_bindings(opendap__discover = fn_bad)

    gcm_bad <- shift_extract(
        cmip,
        sites = site,
        years = 2060L,
        variables = "tas",
        acquisition = "auto",
        store = file.path(tmp, "store-bad"),
        ui = shift_ui(progress = "none")
    )
    expect_false(isTRUE(gcm_bad@meta$complete))
    expect_true("subset_incomplete_acquisition" %in% gcm_bad@diagnostics$code)
})

test_that("shift_extract(acquisition = 'auto') handles cooling, mixed-replica recovery, empty windows, and exposes coverage outcomes", {
    skip_on_cran()
    skip_if_not_installed("webfakes")
    tmp <- withr::local_tempdir()
    withr::local_options(
        epwshiftr.cmip6.workers = 1L,
        epwshiftr.cmip6.replica_cooldown = 60
    )

    nc_path <- file.path(
        tmp,
        "tas_Amon_EC-Earth3_ssp585_r1i1p1f1_gr_206001-206012.nc"
    )
    cmip6_opendap_test__write_nc(
        nc_path,
        2060L,
        "tas",
        "ssp585",
        frequency = "mon"
    )

    app <- webfakes::new_app()
    app$locals$status_code <- 503L
    app$locals$body <- "temporarily unavailable"
    app$get("/set-503", function(req, res) {
        app$locals$status_code <- 503L
        app$locals$body <- "temporarily unavailable"
        res$send("ok")
    })
    app$get("/set-404", function(req, res) {
        app$locals$status_code <- 404L
        app$locals$body <- "file not found"
        res$send("ok")
    })
    app$use(function(req, res) {
        res$set_status(app$locals$status_code)$send(app$locals$body)
    })
    srv <- webfakes::new_app_process(app)
    withr::defer(srv$stop())

    plan_empty <- query_result_test_object(
        "File",
        cmip6_opendap_test__file_doc(nc_path)
    )$access_plan(expand = FALSE)[0L]
    fn_empty <- function(job) plan_empty
    environment(fn_empty) <- list2env(
        list(plan_empty = plan_empty),
        parent = baseenv()
    )
    local_mocked_bindings(opendap__discover = fn_empty)

    clim <- shift_cmip6(
        model = "EC-Earth3",
        scenarios = "ssp585",
        member = "r1i1p1f1",
        grid = "gr",
        frequency = "mon",
        index_nodes = "ORNL"
    )
    site <- shift_site("Guangzhou", lon = 113.2644, lat = 23.1291)

    run_extract <- function(
        store_dir,
        acq = "auto",
        vars = "tas",
        yrs = 2060L
    ) {
        shift_extract(
            clim,
            sites = site,
            years = yrs,
            variables = vars,
            acquisition = acq,
            store = store_dir,
            ui = shift_ui(progress = "none")
        )
    }
    backdate_attempts <- function(store_dir, shift_sec, node = NULL) {
        conn <- ddb_connect(file.path(store_dir, "manifest.duckdb"))
        on.exit(ddb_disconnect(conn), add = TRUE)
        sql <- sprintf(
            "UPDATE subset_attempts SET observed_at = observed_at - %s",
            shift_sec
        )
        if (!is.null(node)) {
            sql <- paste0(
                sql,
                sprintf(" WHERE data_node = %s", ddb_literal(conn, node))
            )
        }
        ddb_exec(conn, sql)
    }
    diag_action <- function(stage) {
        idx <- match("subset_incomplete_acquisition", stage@diagnostics$code)
        stage@diagnostics$action[[idx]]
    }

    # 1. Transient 503 cooling defers under "auto", then falls back after 3 failures;
    #    both shift_inspect(..., "coverage") and subset_status(..., "coverage") align.
    doc_cool <- cmip6_opendap_test__file_doc(
        nc_path,
        variable_id = "tas",
        experiment_id = "ssp585",
        frequency = "mon",
        opendap_url = paste0(srv$url(), "/tas.nc"),
        download_url = nc_path,
        include_opendap = TRUE,
        include_download = TRUE,
        data_node = "cooling.example.org"
    )
    cmip6_opendap_test__mock_catalog(doc_cool)

    store_cool <- file.path(tmp, "store-cool")
    gcm_1 <- run_extract(store_cool, "auto")
    expect_false(isTRUE(gcm_1@meta$complete))
    expect_match(diag_action(gcm_1), "replica_cooldown")
    insp_1 <- shift_inspect(gcm_1, "coverage")
    cov_1 <- subset_status(store_cool, "coverage")
    expect_identical(
        c(insp_1$status[[1L]], insp_1$gap_kind[[1L]]),
        c("deferred", "deferred")
    )
    expect_identical(insp_1$acquisition_method[[1L]], NA_character_)
    expect_identical(cov_1$status[[1L]], insp_1$status[[1L]])
    expect_identical(cov_1$acquisition_method[[1L]], NA_character_)
    expect_identical(nrow(subset_status(store_cool, "attempts")), 1L)

    backdate_attempts(store_cool, 65)
    gcm_2 <- run_extract(store_cool, "auto")
    expect_false(isTRUE(gcm_2@meta$complete))
    expect_identical(nrow(subset_status(store_cool, "attempts")), 2L)

    backdate_attempts(store_cool, 130)
    gcm_3 <- run_extract(store_cool, "auto")
    expect_true(isTRUE(gcm_3@meta$complete))
    expect_identical(
        sum(!subset_status(store_cool, "attempts")$success),
        3L
    )
    expect_identical(
        shift_inspect(gcm_3, "coverage")$acquisition_method[[1L]],
        "http"
    )
    expect_identical(
        subset_status(store_cool, "coverage")$acquisition_method[[1L]],
        "http"
    )

    expect_identical(
        nrow(shift_inspect(gcm_3, "coverage")),
        1L
    )
    expect_match(
        paste(capture_messages(print(gcm_3)), collapse = "\n"),
        "EC-Earth3"
    )

    # 2. HTTP 404 falls back immediately after 1 OPeNDAP attempt, and overwrite = TRUE
    #    with OPeNDAP updates acquisition_method provenance from "http" to "opendap".
    curl::curl_fetch_memory(paste0(srv$url(), "/set-404"))
    store_404 <- file.path(tmp, "store-404")
    gcm_404 <- run_extract(store_404, "auto")
    expect_true(isTRUE(gcm_404@meta$complete))
    expect_identical(
        sum(!subset_status(store_404, "attempts")$success),
        1L
    )
    expect_identical(
        shift_inspect(gcm_404, "coverage")$acquisition_method[[1L]],
        "http"
    )
    cmip6_opendap_test__mock_catalog(cmip6_opendap_test__file_doc(
        nc_path,
        variable_id = "tas",
        experiment_id = "ssp585",
        frequency = "mon",
        opendap_url = nc_path,
        download_url = nc_path,
        include_opendap = TRUE,
        include_download = FALSE,
        data_node = "cooling.example.org"
    ))
    gcm_404_ov <- shift_extract(
        clim,
        sites = site,
        years = 2060L,
        variables = "tas",
        acquisition = "opendap",
        overwrite = TRUE,
        store = store_404,
        ui = shift_ui(progress = "none")
    )
    expect_identical(
        shift_inspect(gcm_404_ov, "coverage")$acquisition_method[[1L]],
        "opendap"
    )

    # 3. Mixed replicas: A returns 404 (480s) + B returns 503 (60s -> 120s -> 200 OK).
    #    Validates URL-isolated counting, live-only retry_after when A expires first,
    #    cross-round cooling of already-tried B, and discovery-expired retry of B.
    doc_mix <- data.table::rbindlist(list(
        cmip6_opendap_test__file_doc(
            nc_path,
            variable_id = "tas",
            experiment_id = "ssp585",
            frequency = "mon",
            opendap_url = "https://a-absent.example.org/thredds/dodsC/a.nc",
            download_url = nc_path,
            include_opendap = TRUE,
            include_download = FALSE,
            data_node = "a-absent.example.org",
            replica = FALSE,
            suffix = "-a",
            same_logical = TRUE
        ),
        cmip6_opendap_test__file_doc(
            nc_path,
            variable_id = "tas",
            experiment_id = "ssp585",
            frequency = "mon",
            opendap_url = nc_path,
            download_url = nc_path,
            include_opendap = TRUE,
            include_download = TRUE,
            data_node = "b-cooling.example.org",
            replica = TRUE,
            suffix = "-b",
            same_logical = TRUE
        )
    ))
    cmip6_opendap_test__mock_catalog(doc_mix)

    store_mix <- file.path(tmp, "store-mix")
    fail_mix <- function(job) {
        if (grepl("/a\\.nc$", job$url)) {
            stop("NetCDF: file not found; HTTP/1.1 404 Not Found")
        }
        stop("NetCDF: DAP server error")
    }
    environment(fail_mix) <- baseenv()
    t0 <- as.double(Sys.time())
    local({
        local_mocked_bindings(opendap__read_source = fail_mix)
        gcm_m1 <- run_extract(store_mix, "auto")
        expect_false(isTRUE(gcm_m1@meta$complete))
        expect_lt(shift_inspect(gcm_m1, "coverage")$retry_after[[1L]], t0 + 180)
        expect_identical(
            shift_inspect(gcm_m1, "coverage")$acquisition_method[[1L]],
            NA_character_
        )

        # Backdate absent A so its deadline expires sooner (~20s) than live B (~60s);
        # both public coverage views must still report B's ~60s deadline.
        backdate_attempts(store_mix, 460, node = "a-absent.example.org")
        expect_gt(shift_inspect(gcm_m1, "coverage")$retry_after[[1L]], t0 + 35)
        expect_gt(
            subset_status(store_mix, "coverage")$retry_after[[1L]],
            t0 + 35
        )

        backdate_attempts(store_mix, 65, node = "b-cooling.example.org")
        gcm_m2 <- run_extract(store_mix, "auto")
        expect_false(isTRUE(gcm_m2@meta$complete))
        expect_lt(shift_inspect(gcm_m2, "coverage")$retry_after[[1L]], t0 + 240)
        expect_identical(
            shift_inspect(gcm_m2, "coverage")$acquisition_method[[1L]],
            NA_character_
        )
    })
    backdate_attempts(store_mix, 130, node = "b-cooling.example.org")
    gcm_m3 <- run_extract(store_mix, "auto")
    expect_true(isTRUE(gcm_m3@meta$complete))
    expect_identical(
        shift_inspect(gcm_m3, "coverage")$acquisition_method[[1L]],
        "opendap"
    )
    expect_identical(
        subset_status(store_mix, "coverage")$acquisition_method[[1L]],
        "opendap"
    )

    # Discovery outlasts B's cooldown while A stays cooling: B must be retried in next round.
    local({
        withr::local_options(epwshiftr.cmip6.replica_cooldown = 0.4)
        fn_slow <- function(job) {
            Sys.sleep(0.5)
            plan_empty
        }
        environment(fn_slow) <- list2env(
            list(plan_empty = plan_empty),
            parent = baseenv()
        )
        local_mocked_bindings(
            opendap__discover = fn_slow,
            opendap__read_source = fail_mix
        )
        store_disc <- file.path(tmp, "store-disc")
        gcm_disc <- run_extract(store_disc, "auto")
        expect_false(isTRUE(gcm_disc@meta$complete))
        att_disc <- subset_status(store_disc, "attempts")
        expect_identical(
            sum(
                att_disc$data_node == "b-cooling.example.org" &
                    !att_disc$success
            ),
            2L
        )
        expect_identical(
            sum(att_disc$data_node == "local-http"),
            0L
        )
    })

    # 4. Node-wide quarantine defers untouched sibling under "opendap" and "auto"
    #    with accurate cooling advice, while explicit "http" succeeds immediately.
    curl::curl_fetch_memory(paste0(srv$url(), "/set-503"))
    sib_vars <- c("tasmax", "tasmin", "hurs")
    sib_docs <- lapply(sib_vars, function(v) {
        p <- file.path(
            tmp,
            sprintf("%s_Amon_EC-Earth3_ssp585_r1i1p1f1_gr_206001-206012.nc", v)
        )
        file.copy(nc_path, p, overwrite = TRUE)
        cmip6_opendap_test__file_doc(
            p,
            variable_id = v,
            experiment_id = "ssp585",
            frequency = "mon",
            opendap_url = paste0(srv$url(), "/sib-", v, ".nc"),
            include_opendap = TRUE,
            include_download = FALSE,
            data_node = "cooling.example.org"
        )
    })
    cmip6_opendap_test__mock_catalog(
        data.table::rbindlist(c(sib_docs, list(doc_cool)))
    )

    store_node <- file.path(tmp, "store-node")
    local({
        seed_fail <- function(job) stop("NetCDF: DAP failure")
        environment(seed_fail) <- baseenv()
        local_mocked_bindings(opendap__read_source = seed_fail)
        run_extract(store_node, "opendap", vars = sib_vars)
    })

    gcm_node_dap <- run_extract(store_node, "opendap")
    expect_false(isTRUE(gcm_node_dap@meta$complete))
    expect_match(diag_action(gcm_node_dap), "replica_cooldown")
    expect_no_match(diag_action(gcm_node_dap), "acquisition = \"auto\"")

    gcm_node_auto <- run_extract(store_node, "auto")
    expect_false(isTRUE(gcm_node_auto@meta$complete))
    insp_auto <- shift_inspect(gcm_node_auto, "coverage")
    expect_identical(
        insp_auto$gap_kind[insp_auto$variable_id == "tas"][[1L]],
        "deferred"
    )
    expect_identical(
        sum(
            subset_status(store_node, "attempts")$source_key ==
                insp_auto$source_key[insp_auto$variable_id == "tas"][[1L]]
        ),
        0L
    )

    gcm_node_http <- run_extract(store_node, "http")
    expect_true(isTRUE(gcm_node_http@meta$complete))
    insp_http <- shift_inspect(gcm_node_http, "coverage")
    expect_identical(
        insp_http$acquisition_method[insp_http$variable_id == "tas"][[1L]],
        "http"
    )
    expect_identical(
        nrow(shift_data(gcm_node_http, n = Inf, spatial = "bilinear")),
        12L
    )

    # 5. Empty native window under "auto" stays non-retryable without HTTP fallback;
    #    reopened matched + unmatched coverage preserves identical rows & typed schema.
    empty_path <- file.path(
        tmp,
        "tas_Amon_EC-Earth3_ssp585_r1i1p1f1_gr_206001-206112.nc"
    )
    file.copy(nc_path, empty_path, overwrite = TRUE)
    cmip6_opendap_test__mock_catalog(cmip6_opendap_test__file_doc(
        empty_path,
        variable_id = "tas",
        experiment_id = "ssp585",
        frequency = "mon",
        dt_start = "2060-01-01T00:00:00Z",
        dt_end = "2061-12-31T23:59:59Z",
        opendap_url = empty_path,
        download_url = empty_path,
        include_opendap = TRUE,
        include_download = TRUE,
        data_node = "empty.example.org"
    ))
    store_empty <- file.path(tmp, "store-empty")
    gcm_empty <- run_extract(
        store_empty,
        "auto",
        vars = c("tas", "pr"),
        yrs = 2061L
    )
    expect_false(isTRUE(gcm_empty@meta$complete))
    expect_match(diag_action(gcm_empty), "not retryable")
    expect_identical(nrow(subset_status(store_empty, "attempts")), 1L)
    insp_empty <- shift_inspect(gcm_empty, "coverage")
    expect_identical(
        insp_empty$gap_kind[
            insp_empty$source_key %in% gcm_empty@ids$source_keys
        ][[1L]],
        "empty_selection"
    )
    expect_true("unmatched" %in% insp_empty$gap_kind)
    expect_false(any(insp_empty$retryable))
    expect_identical(unique(insp_empty$acquisition_method), NA_character_)
    reopened_empty <- shift_persist__stage_from_ref(
        shift_persist__stage_ref(gcm_empty)
    )
    expect_identical(shift_inspect(reopened_empty, "coverage"), insp_empty)
    empty_schema <- shift_inspect__empty_subset_coverage()
    expect_identical(names(empty_schema), names(insp_empty))
    expect_identical(
        vapply(empty_schema, typeof, character(1L)),
        vapply(insp_empty, typeof, character(1L))
    )
    unlink(file.path(store_empty, "manifest.duckdb"))
    expect_error(
        shift_inspect(gcm_empty, "coverage"),
        "Acquisition manifest not found"
    )
})

# vim: fdm=marker :
