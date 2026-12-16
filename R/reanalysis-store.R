#' @include cds-adapter.R source-reanalysis.R adapter-era-cf.R store-catalog.R store.R
NULL

# Unified, incrementally extensible ERA5 store rooted under <store>/reanalysis/.
# Coordinates DuckDB metadata (reanalysis.duckdb), content-addressed raw NetCDF
# assets, normalized hourly UTC Parquet partitions, and cached static ERA5
# geopotential elevations across Stage 1, Stage 2, and Stage 3 workflows.

REANALYSIS_STORE_SCHEMA_VERSION <- "1"
REANALYSIS_STORE_GRAVITY <- 9.80665
REANALYSIS_STORE_DEFAULT_VARIABLES <- c(
    "tas",
    "tdps",
    "ps",
    "uas",
    "vas",
    "rsds",
    "fdir",
    "rlds",
    "clt",
    "pr"
)

# Canonical hourly storage units compatible with both reference EPW generation
# (preceding-hour precipitation depth in mm; cloud fraction in 0..1) and CF
# weather adapters (which convert mm -> kg m-2 s-1 and 1 -> % via step=3600).
REANALYSIS_STORE_CANONICAL_UNITS <- c(
    tas = "K",
    tdps = "K",
    skt = "K",
    ps = "Pa",
    psl = "Pa",
    uas = "m s-1",
    vas = "m s-1",
    rsds = "W m-2",
    fdir = "W m-2",
    rlds = "W m-2",
    clt = "1",
    pr = "mm",
    snd = "m"
)

# Resolve the base store directory from an EsgStore or character path.
# reanalysis_store__base_dir {{{
reanalysis_store__base_dir <- function(store) {
    path <- if (inherits(store, "EsgStore")) {
        store$path
    } else if (checkmate::test_string(store, min.chars = 1L)) {
        store
    } else {
        cli::cli_abort(
            "`store` must be an {.cls EsgStore} object or a directory path."
        )
    }
    normalizePath(path.expand(path), winslash = "/", mustWork = FALSE)
}
# }}}

# Return the <store_path>/reanalysis directory path.
# reanalysis_store__root {{{
reanalysis_store__root <- function(store) {
    normalizePath(
        file.path(reanalysis_store__base_dir(store), "reanalysis"),
        winslash = "/",
        mustWork = FALSE
    )
}
# }}}

# Return the DuckDB catalog path inside the reanalysis store.
# reanalysis_store__db_path {{{
reanalysis_store__db_path <- function(store) {
    normalizePath(
        file.path(reanalysis_store__root(store), "reanalysis.duckdb"),
        winslash = "/",
        mustWork = FALSE
    )
}
# }}}

# Return the lock prefix for atomic reanalysis store mutations.
# reanalysis_store__lock_path {{{
reanalysis_store__lock_path <- function(store) {
    file.path(reanalysis_store__root(store), ".reanalysis-store")
}
# }}}

# Produce a filesystem-safe path segment while preserving readable IDs and
# disambiguating sanitized values with a deterministic hash suffix.
# reanalysis_store__safe_slug {{{
reanalysis_store__safe_slug <- function(value) {
    raw <- as.character(value)[[1L]]
    slug <- gsub("[^A-Za-z0-9_-]", "_", raw)
    if (!nzchar(slug)) {
        return(substr(state__hash(raw), 1L, 12L))
    }
    if (!identical(slug, raw)) {
        slug <- paste0(slug, "_", substr(state__hash(raw), 1L, 8L))
    }
    slug
}
# }}}

# Build the normalized hourly UTC Parquet partition path for one site/var/year.
# reanalysis_store__parquet_path {{{
reanalysis_store__parquet_path <- function(
    root,
    site_id,
    variable_id,
    year,
    product = "single_levels",
    extraction_method = "nearest"
) {
    site_slug <- reanalysis_store__safe_slug(site_id)
    filename <- if (
        identical(product, "single_levels") &&
            identical(extraction_method, "nearest")
    ) {
        sprintf("%04d.parquet", as.integer(year))
    } else {
        sprintf(
            "%04d-%s-%s.parquet",
            as.integer(year),
            reanalysis_store__safe_slug(product),
            reanalysis_store__safe_slug(extraction_method)
        )
    }
    normalizePath(
        file.path(root, "parquet", "era5", site_slug, variable_id, filename),
        winslash = "/",
        mustWork = FALSE
    )
}
# }}}

# Build the content-addressed raw NetCDF path inside <store>/reanalysis/raw/era5.
# reanalysis_store__raw_path {{{
reanalysis_store__raw_path <- function(
    root,
    product,
    access,
    variable_id,
    request_hash
) {
    normalizePath(
        file.path(
            root,
            "raw",
            "era5",
            product,
            access,
            variable_id,
            sprintf("%s.nc", request_hash)
        ),
        winslash = "/",
        mustWork = FALSE
    )
}
# }}}

# Build deterministic primary keys for assets, series, and geopotential rows.
# reanalysis_store__site_key {{{
reanalysis_store__site_key <- function(lat, lon) {
    sprintf("%.6f_%.6f", as.numeric(lat), reanalysis__longitude(lon))
}
# }}}

# Build a deterministic product-scoped grid-cell key for reanalysis_geopotential.
# reanalysis_store__grid_key {{{
reanalysis_store__grid_key <- function(
    grid_lat,
    grid_lon,
    product = "single_levels"
) {
    sprintf(
        "%s:%.4f_%.4f",
        as.character(product)[[1L]],
        as.numeric(grid_lat),
        reanalysis__longitude(grid_lon)
    )
}
# }}}

# Compare coordinates using circular longitude distance in degrees.
# reanalysis_store__coords_equal {{{
reanalysis_store__coords_equal <- function(
    lat1,
    lon1,
    lat2,
    lon2,
    tol = 1e-6
) {
    d_lat <- abs(as.numeric(lat1) - as.numeric(lat2))
    d_lon <- abs(
        ((reanalysis__longitude(lon1) - reanalysis__longitude(lon2) + 180) %%
            360) -
            180
    )
    is.finite(d_lat) & is.finite(d_lon) & d_lat <= tol & d_lon <= tol
}
# }}}

# Infer the shared root store directory when a child store lives beneath
# <root>/batches/<batch_id>/... created by shift_epw_future().
# reanalysis_store__infer_batch_root {{{
reanalysis_store__infer_batch_root <- function(path) {
    if (!checkmate::test_string(path, min.chars = 1L)) {
        return(NULL)
    }
    cur <- normalizePath(path.expand(path), winslash = "/", mustWork = FALSE)
    prev <- NULL
    for (depth in seq_len(5L)) {
        parent <- dirname(cur)
        if (identical(parent, cur)) {
            break
        }
        if (
            identical(basename(cur), "batches") &&
                !is.null(prev) &&
                (file.exists(file.path(prev, "batch-receipt.json")) ||
                    dir.exists(file.path(parent, "reanalysis")))
        ) {
            return(normalizePath(parent, winslash = "/", mustWork = FALSE))
        }
        prev <- cur
        cur <- parent
    }
    NULL
}
# }}}

# Build a content-addressed primary key for a raw asset row in reanalysis_assets.
# reanalysis_store__asset_id {{{
reanalysis_store__asset_id <- function(
    product,
    access,
    variable_id,
    request_hash
) {
    state__hash(
        "reanalysis-asset-v1",
        as.character(product),
        as.character(access),
        as.character(variable_id),
        as.character(request_hash)
    )
}
# }}}

# Build a deterministic primary key for one (site, product, extraction_method,
# variable, year) partition row in reanalysis_series.
# reanalysis_store__series_id {{{
reanalysis_store__series_id <- function(
    site_id,
    product,
    extraction_method,
    variable_id,
    year
) {
    state__hash(
        "reanalysis-series-v1",
        as.character(site_id),
        as.character(product),
        as.character(extraction_method),
        as.character(variable_id),
        as.integer(year)
    )
}
# }}}

# Normalize a single ShiftSite, list of ShiftSite, ShiftSites collection, or
# tabular data.frame of site coordinates.
# reanalysis_store__normalize_sites {{{
reanalysis_store__normalize_sites <- function(sites) {
    if (is.data.frame(sites)) {
        sites <- shift_sites(sites)@sites
    }
    shift_spec__normalize_sites(sites, require_epw = FALSE)
}
# }}}

# Initialize or validate the versioned reanalysis.duckdb schema.
# reanalysis_store__init_schema {{{
reanalysis_store__init_schema <- function(conn) {
    existing_tables <- ddb_list_tables(conn)
    schema <- store_catalog__schema_executor(conn, existing_tables)
    exec <- schema$exec
    exec(
        "CREATE TABLE IF NOT EXISTS reanalysis_meta (
            key VARCHAR PRIMARY KEY,
            value VARCHAR,
            updated_at TIMESTAMP
        )"
    )
    schema$flush()

    if (length(existing_tables)) {
        ver_row <- tryCatch(
            store_catalog__read_where(
                conn,
                "reanalysis_meta",
                list(key = "schema_version")
            ),
            error = function(e) data.table::data.table()
        )
        ver <- if (nrow(ver_row)) {
            as.character(ver_row$value[[1L]])
        } else {
            NA_character_
        }
        if (is.na(ver) || !identical(ver, REANALYSIS_STORE_SCHEMA_VERSION)) {
            shown <- if (is.na(ver)) "missing" else ver
            cli::cli_abort(
                "Reanalysis store schema version {.val {shown}} does not match required version {.val {REANALYSIS_STORE_SCHEMA_VERSION}}."
            )
        }
    }

    exec(
        "CREATE TABLE IF NOT EXISTS reanalysis_assets (
            asset_id VARCHAR PRIMARY KEY,
            product VARCHAR,
            access VARCHAR,
            variable_id VARCHAR,
            site_key VARCHAR,
            year_start INTEGER,
            year_end INTEGER,
            request_hash VARCHAR,
            path VARCHAR,
            sha256 VARCHAR,
            bytes DOUBLE,
            created_at TIMESTAMP
        )"
    )
    exec(
        "CREATE TABLE IF NOT EXISTS reanalysis_series (
            series_id VARCHAR PRIMARY KEY,
            site_id VARCHAR,
            lon DOUBLE,
            lat DOUBLE,
            product VARCHAR,
            access VARCHAR,
            extraction_method VARCHAR,
            variable_id VARCHAR,
            year INTEGER,
            utc_start TIMESTAMP,
            utc_end TIMESTAMP,
            units VARCHAR,
            grid_lat DOUBLE,
            grid_lon DOUBLE,
            grid_dist_km DOUBLE,
            grid_sources_json VARCHAR,
            parquet_path VARCHAR,
            asset_sha256 VARCHAR,
            created_at TIMESTAMP
        )"
    )
    exec(
        "CREATE TABLE IF NOT EXISTS reanalysis_geopotential (
            grid_key VARCHAR PRIMARY KEY,
            product VARCHAR,
            grid_lat DOUBLE,
            grid_lon DOUBLE,
            geopotential_m2_s2 DOUBLE,
            elevation_m DOUBLE,
            asset_sha256 VARCHAR,
            created_at TIMESTAMP
        )"
    )
    store_catalog__add_columns(
        exec,
        list(
            reanalysis_series = "grid_sources_json VARCHAR"
        )
    )
    schema$flush()

    if (!length(existing_tables)) {
        store_catalog__replace_rows_tx(
            conn,
            list(list(
                table = "reanalysis_meta",
                column = "key",
                keys = "schema_version",
                rows = data.frame(
                    key = "schema_version",
                    value = REANALYSIS_STORE_SCHEMA_VERSION,
                    updated_at = state__now_utc(),
                    stringsAsFactors = FALSE
                )
            ))
        )
    }
    invisible(TRUE)
}
# }}}

# Run a callback against reanalysis.duckdb with single-lock discipline on writes.
# reanalysis_store__with_db {{{
reanalysis_store__with_db <- function(
    store,
    fn,
    read_only = FALSE,
    create = !read_only,
    lock = !read_only
) {
    root <- reanalysis_store__root(store)
    db_path <- reanalysis_store__db_path(store)
    if (!file.exists(db_path) && !isTRUE(create)) {
        return(fn(NULL, root))
    }
    if (isTRUE(create)) {
        dir.create(root, recursive = TRUE, showWarnings = FALSE)
        root <- normalizePath(root, winslash = "/", mustWork = TRUE)
        db_path <- normalizePath(
            file.path(root, "reanalysis.duckdb"),
            winslash = "/",
            mustWork = FALSE
        )
    }
    run_inner <- function() {
        conn <- ddb_connect(db_path, read_only = isTRUE(read_only))
        on.exit(try(ddb_disconnect(conn), silent = TRUE), add = TRUE)
        if (!isTRUE(read_only)) {
            reanalysis_store__init_schema(conn)
        }
        fn(conn, root)
    }
    if (isTRUE(lock)) {
        state__with_lock(
            reanalysis_store__lock_path(store),
            run_inner(),
            timeout = 60
        )
    } else {
        run_inner()
    }
}
# }}}

# Resolve access mode given extraction method and source specification.
# ARCO time-series is unlocked for nearest-point extraction on supported fields;
# spatial interpolation (idw/bilinear/mean) requires gridded CDS access.
# reanalysis_store__resolve_access {{{
reanalysis_store__resolve_access <- function(
    source,
    raw_variables,
    extraction_method = "nearest"
) {
    checkmate::assert_choice(
        extraction_method,
        c("nearest", "idw", "bilinear", "mean")
    )
    if (!identical(extraction_method, "nearest")) {
        if (identical(source@access, "arco")) {
            cli::cli_abort(
                "Spatial extraction method {.val {extraction_method}} requires gridded CDS access (`access = 'cds'` or `'auto'`), not ARCO point time series."
            )
        }
        return("cds")
    }
    era5__resolve_access(source, raw_variables)
}
# }}}

# Compute minimal enclosing CDS bounding box (N, W, S, E) for a coordinate.
# Uses +-half_cell for nearest point and +-full_cell for 4-corner interpolation.
# reanalysis_store__cds_area {{{
reanalysis_store__cds_area <- function(
    lat,
    lon,
    product = "single_levels",
    extraction_method = "nearest"
) {
    res <- if (identical(product, "land")) 0.1 else 0.25
    pad <- if (identical(extraction_method, "nearest")) res / 2 else res
    lon_norm <- reanalysis__longitude(lon)
    c(
        min(90, lat + pad),
        max(-180, lon_norm - pad),
        max(-90, lat - pad),
        min(180, lon_norm + pad)
    )
}
# }}}

# Snap a coordinate to the nearest regular ERA5 grid point (0.25 or 0.1 deg).
# reanalysis_store__snap_grid {{{
reanalysis_store__snap_grid <- function(lat, lon, product = "single_levels") {
    res <- if (identical(product, "land")) 0.1 else 0.25
    snapped_lat <- max(-90, min(90, round(as.numeric(lat) / res) * res))
    snapped_lon <- reanalysis__longitude(
        round(reanalysis__longitude(lon) / res) * res
    )
    c(grid_lat = snapped_lat, grid_lon = snapped_lon)
}
# }}}

# Read one raw ERA5 NetCDF (or ZIP containing a single NetCDF) for one site.
# reanalysis_store__read_raw_netcdf {{{
reanalysis_store__read_raw_netcdf <- function(
    path,
    variable_id,
    site,
    extraction_method = "nearest"
) {
    checkmate::assert_string(path, min.chars = 1L)
    if (!file.exists(path)) {
        cli::cli_abort("ERA5 NetCDF asset is missing: {.path {path}}.")
    }
    netcdf <- path
    if (cds__is_zip_file(path)) {
        tmp_dir <- tempfile("reanalysis-zip-")
        dir.create(tmp_dir, recursive = TRUE, showWarnings = FALSE)
        on.exit(unlink(tmp_dir, recursive = TRUE, force = TRUE), add = TRUE)
        netcdf <- cds__extract_netcdf_archive(path, tmp_dir)
    }
    handle <- RNetCDF::open.nc(netcdf)
    on.exit(RNetCDF::close.nc(handle), add = TRUE, after = FALSE)
    field <- era__read_field(
        handle = handle,
        variable = variable_id,
        site = site,
        method = extraction_method,
        nearest_convention = "coordinate_wise",
        require_gregorian = TRUE,
        require_coordinates = !identical(extraction_method, "nearest"),
        allow_extra_dims = identical(extraction_method, "nearest")
    )
    data <- field$data[is.finite(field$data$value)]
    if (!nrow(data)) {
        cli::cli_abort(
            "ERA5 NetCDF asset contains no finite {.val {variable_id}} values."
        )
    }
    data.table::setorderv(data, "utc_time")
    if (collapse::any_duplicated(data$utc_time)) {
        data <- data[!duplicated(data$utc_time)]
    }
    grid_lat <- unname(field$grid[["latitude"]])
    grid_lon <- reanalysis__longitude(unname(field$grid[["longitude"]]))
    grid_dist_km <- if (identical(extraction_method, "nearest")) {
        as.numeric(field$grid_sources$grid_dist_km[[1L]])
    } else {
        0
    }
    data.table::set(data, j = "grid_lat", value = grid_lat)
    data.table::set(data, j = "grid_lon", value = grid_lon)
    data.table::set(data, j = "grid_dist_km", value = grid_dist_km)
    list(
        data = data[],
        units = field$units,
        variable = field$variable,
        grid_lat = grid_lat,
        grid_lon = grid_lon,
        grid_dist_km = grid_dist_km,
        grid_sources = field$grid_sources,
        path = normalizePath(path, winslash = "/", mustWork = TRUE)
    )
}
# }}}

# Convert one raw field vector to canonical reanalysis store hourly units.
# reanalysis_store__to_canonical_units {{{
reanalysis_store__to_canonical_units <- function(
    value,
    units,
    variable_id,
    step_seconds = 3600
) {
    target <- REANALYSIS_STORE_CANONICAL_UNITS[[variable_id]]
    if (is.null(target)) {
        cli::cli_abort(
            "Unsupported reanalysis store variable {.val {variable_id}}."
        )
    }
    res <- physical_units__convert_variable_checked(
        value = value,
        units = units,
        variable = variable_id,
        to = target,
        step_seconds = step_seconds
    )
    if (!isTRUE(res$ok)) {
        cli::cli_abort("{res$message}")
    }
    list(value = as.numeric(res$value), units = target)
}
# }}}

# Query indexed reanalysis_series rows with optional equality filters.
# reanalysis_store__query_series {{{
reanalysis_store__query_series <- function(
    store,
    site_ids = NULL,
    variable_ids = NULL,
    years = NULL,
    product = NULL,
    extraction_method = NULL
) {
    reanalysis_store__with_db(
        store,
        read_only = TRUE,
        create = FALSE,
        lock = FALSE,
        fn = function(conn, root) {
            if (is.null(conn)) {
                return(data.table::data.table())
            }
            if (!"reanalysis_series" %in% ddb_list_tables(conn)) {
                return(data.table::data.table())
            }
            filters <- list()
            if (!is.null(site_ids)) {
                filters$site_id <- as.character(site_ids)
            }
            if (!is.null(variable_ids)) {
                filters$variable_id <- as.character(variable_ids)
            }
            if (!is.null(years)) {
                filters$year <- as.integer(years)
            }
            if (!is.null(product)) {
                filters$product <- as.character(product)
            }
            if (!is.null(extraction_method)) {
                filters$extraction_method <- as.character(extraction_method)
            }
            rows <- store_catalog__read_where(
                conn,
                "reanalysis_series",
                filters
            )
            data.table::as.data.table(rows)
        }
    )
}
# }}}

# Resolve complete verified reanalysis_series rows for one site/variable/years,
# matching exact site_id first and falling back to an equivalent coordinate
# (within 1e-6 deg latitude and circular longitude) when lat/lon are supplied.
# When `complete_only = TRUE`, returns NULL unless a complete verified set of
# existing Parquet partitions is found.
# reanalysis_store__resolve_series_rows {{{
reanalysis_store__resolve_series_rows <- function(
    conn,
    root,
    site_id,
    variable_id,
    years,
    product = "single_levels",
    extraction_method = "nearest",
    lat = NULL,
    lon = NULL,
    complete_only = FALSE
) {
    empty_result <- if (isTRUE(complete_only)) {
        NULL
    } else {
        data.table::data.table()
    }
    if (is.null(conn) || !"reanalysis_series" %in% ddb_list_tables(conn)) {
        return(empty_result)
    }
    years <- sort(unique(as.integer(years)))
    n_years <- length(years)
    if (!n_years) {
        return(empty_result)
    }

    is_valid_set <- function(dt, check_coords = FALSE) {
        if (!nrow(dt) || nrow(dt) != n_years || !all(years %in% dt$year)) {
            return(FALSE)
        }
        if (isTRUE(check_coords) && !is.null(lat) && !is.null(lon)) {
            if (
                !all(reanalysis_store__coords_equal(
                    dt$lat,
                    dt$lon,
                    lat,
                    lon
                ))
            ) {
                return(FALSE)
            }
        }
        paths <- vapply(
            dt$parquet_path,
            function(rel) store_abs_path(rel, root = root),
            character(1L)
        )
        all(file.exists(paths))
    }

    exact <- data.table::as.data.table(store_catalog__read_where(
        conn,
        "reanalysis_series",
        list(
            site_id = as.character(site_id),
            variable_id = as.character(variable_id),
            year = years,
            product = as.character(product),
            extraction_method = as.character(extraction_method)
        )
    ))
    if (is_valid_set(exact, check_coords = TRUE)) {
        data.table::setorderv(exact, "year")
        return(exact)
    }

    fallback_miss <- function() {
        if (isTRUE(complete_only)) {
            return(NULL)
        }
        if (nrow(exact)) {
            data.table::setorderv(exact, "year")
        }
        exact
    }

    if (is.null(lat) || is.null(lon)) {
        return(fallback_miss())
    }

    # Coordinate fallback: allow a different site_id (for example,
    # "Guangzhou-tmy" reusing Stage 1 "Guangzhou") at the same coordinates to
    # reuse verified hourly UTC partitions with zero network calls.
    cand <- data.table::as.data.table(store_catalog__read_where(
        conn,
        "reanalysis_series",
        list(
            variable_id = as.character(variable_id),
            year = years,
            product = as.character(product),
            extraction_method = as.character(extraction_method)
        )
    ))
    if (!nrow(cand)) {
        return(fallback_miss())
    }
    coord_hit <- reanalysis_store__coords_equal(cand$lat, cand$lon, lat, lon)
    cand <- cand[coord_hit]
    if (!nrow(cand)) {
        return(fallback_miss())
    }

    cand_sites <- sort(unique(as.character(cand$site_id)))
    for (cand_site in cand_sites) {
        sub <- cand[cand$site_id == cand_site]
        if (is_valid_set(sub, check_coords = FALSE)) {
            data.table::setorderv(sub, "year")
            return(sub)
        }
    }

    data.table::setorderv(cand, c("year", "site_id"))
    paths_cand <- vapply(
        cand$parquet_path,
        function(rel) store_abs_path(rel, root = root),
        character(1L)
    )
    cand <- cand[file.exists(paths_cand)]
    if (nrow(cand)) {
        cand <- cand[!duplicated(cand$year)]
        if (is_valid_set(cand, check_coords = FALSE)) {
            data.table::setorderv(cand, "year")
            return(cand)
        }
    }
    fallback_miss()
}
# }}}

# Check whether all requested (site, variable, years) hourly Parquet partitions
# exist in reanalysis_series with matching coordinates and files on disk.
# Falls back to another site_id at matching coordinates (<= 1e-6 deg) when the
# exact site_id is absent.
# reanalysis_store__has_series {{{
reanalysis_store__has_series <- function(
    store,
    site,
    variable_id,
    years,
    product = "single_levels",
    extraction_method = "nearest"
) {
    reanalysis_store__with_db(
        store,
        read_only = TRUE,
        create = FALSE,
        lock = FALSE,
        fn = function(conn, root) {
            !is.null(reanalysis_store__resolve_series_rows(
                conn = conn,
                root = root,
                site_id = site@id,
                variable_id = variable_id,
                years = years,
                product = product,
                extraction_method = extraction_method,
                lat = site@lat,
                lon = site@lon,
                complete_only = TRUE
            ))
        }
    )
}
# }}}

# Encode spatial grid source corners and weights to deterministic JSON for
# persistence in reanalysis_series.grid_sources_json.
# reanalysis_store__encode_grid_sources {{{
reanalysis_store__encode_grid_sources <- function(grid_sources) {
    if (
        is.null(grid_sources) ||
            !is.data.frame(grid_sources) ||
            !nrow(grid_sources)
    ) {
        return(NA_character_)
    }
    cols <- intersect(
        c("role", "grid_lat", "grid_lon", "grid_dist_km", "weight"),
        names(grid_sources)
    )
    if (!length(cols)) {
        return(NA_character_)
    }
    df <- as.data.frame(grid_sources)[, cols, drop = FALSE]
    as.character(jsonlite::toJSON(
        df,
        dataframe = "rows",
        auto_unbox = TRUE,
        null = "null",
        digits = 15
    ))
}
# }}}

# Decode persisted reanalysis_series.grid_sources_json into a data.frame of
# grid corner coordinates, distances, and weights (or NULL if absent/invalid).
# reanalysis_store__decode_grid_sources {{{
reanalysis_store__decode_grid_sources <- function(grid_sources_json) {
    if (is.null(grid_sources_json) || !length(grid_sources_json)) {
        return(NULL)
    }
    txt <- as.character(grid_sources_json[[1L]])
    if (is.na(txt) || !nzchar(trimws(txt))) {
        return(NULL)
    }
    parsed <- tryCatch(
        jsonlite::fromJSON(txt, simplifyVector = TRUE),
        error = function(e) NULL
    )
    if (is.data.frame(parsed) && nrow(parsed)) {
        return(parsed)
    }
    NULL
}
# }}}

# Build a single-row nearest-corner grid_sources data.frame when finite
# coordinates are available (returns NULL otherwise).
# reanalysis_store__nearest_corner_df {{{
reanalysis_store__nearest_corner_df <- function(lat, lon, dist_km = 0) {
    if (!isTRUE(is.finite(lat)) || !isTRUE(is.finite(lon))) {
        return(NULL)
    }
    data.frame(
        role = "nearest",
        grid_lat = as.numeric(lat),
        grid_lon = as.numeric(lon),
        grid_dist_km = if (isTRUE(is.finite(dist_km))) {
            as.numeric(dist_km)
        } else {
            0
        },
        weight = 1,
        stringsAsFactors = FALSE
    )
}
# }}}

# Atomically write per-year normalized hourly UTC Parquet partitions and index
# rows in reanalysis.duckdb (reanalysis_series + optional reanalysis_assets).
# Each <year>.parquet retains 1-day UTC boundary padding on both ends when
# present in `field_data` so any EPW timezone [-12, +14] is self-contained.
# reanalysis_store__ingest_series {{{
reanalysis_store__ingest_series <- function(
    store,
    site,
    variable_id,
    years,
    field_data,
    units,
    product = "single_levels",
    access = "arco",
    extraction_method = "nearest",
    asset_rows = NULL,
    asset_sha256 = NA_character_,
    overwrite = TRUE,
    grid_sources = NULL
) {
    years <- sort(unique(as.integer(years)))
    converted <- reanalysis_store__to_canonical_units(
        value = field_data$value,
        units = units,
        variable_id = variable_id,
        step_seconds = 3600
    )
    dt <- data.table::data.table(
        utc_time = as.POSIXct(
            as.numeric(field_data$utc_time),
            origin = "1970-01-01",
            tz = "UTC"
        ),
        value = converted$value
    )
    data.table::setorderv(dt, "utc_time")
    if (collapse::any_duplicated(dt$utc_time)) {
        dt <- dt[!duplicated(dt$utc_time)]
    }
    grid_lat <- if ("grid_lat" %in% names(field_data)) {
        as.numeric(field_data$grid_lat[[1L]])
    } else {
        as.numeric(site@lat)
    }
    grid_lon <- if ("grid_lon" %in% names(field_data)) {
        reanalysis__longitude(field_data$grid_lon[[1L]])
    } else {
        reanalysis__longitude(site@lon)
    }
    grid_dist_km <- if ("grid_dist_km" %in% names(field_data)) {
        as.numeric(field_data$grid_dist_km[[1L]])
    } else {
        0
    }
    if (is.null(grid_sources) && identical(extraction_method, "nearest")) {
        grid_sources <- reanalysis_store__nearest_corner_df(
            grid_lat,
            grid_lon,
            grid_dist_km
        )
    }
    grid_sources_json <- reanalysis_store__encode_grid_sources(grid_sources)

    reanalysis_store__with_db(
        store,
        read_only = FALSE,
        create = TRUE,
        lock = TRUE,
        fn = function(conn, root) {
            now <- state__now_utc()
            n_years <- length(years)
            utc_num <- as.numeric(dt$utc_time)
            keep_list <- vector("list", n_years)
            for (idx in seq_len(n_years)) {
                yr <- years[[idx]]
                year_start <- as.numeric(as.POSIXct(
                    sprintf("%04d-01-01 00:00:00", yr),
                    tz = "UTC"
                ))
                year_end <- as.numeric(as.POSIXct(
                    sprintf("%04d-12-31 23:00:00", yr),
                    tz = "UTC"
                ))
                pad_start <- as.numeric(as.POSIXct(
                    sprintf("%04d-12-31 00:00:00", yr - 1L),
                    tz = "UTC"
                ))
                pad_end <- as.numeric(as.POSIXct(
                    sprintf("%04d-01-01 23:00:00", yr + 1L),
                    tz = "UTC"
                ))
                has_in_year <- any(
                    utc_num >= year_start & utc_num <= year_end
                )
                keep <- which(utc_num >= pad_start & utc_num <= pad_end)
                if (!isTRUE(has_in_year) || !length(keep)) {
                    cli::cli_abort(
                        "No in-year hourly ERA5 records found for {.val {site@id}} {.val {variable_id}} year {.val {yr}}."
                    )
                }
                keep_list[[idx]] <- keep
            }
            series_list <- vector("list", n_years)
            for (idx in seq_len(n_years)) {
                yr <- years[[idx]]
                sub_dt <- collapse::ss(dt, keep_list[[idx]], check = FALSE)
                pq_abs <- reanalysis_store__parquet_path(
                    root = root,
                    site_id = site@id,
                    variable_id = variable_id,
                    year = yr,
                    product = product,
                    extraction_method = extraction_method
                )
                store_catalog__write_parquet(
                    sub_dt,
                    pq_abs,
                    conn = conn,
                    overwrite = isTRUE(overwrite)
                )
                pq_rel <- store_rel_path(pq_abs, root = root)
                series_list[[idx]] <- data.frame(
                    series_id = reanalysis_store__series_id(
                        site_id = site@id,
                        product = product,
                        extraction_method = extraction_method,
                        variable_id = variable_id,
                        year = yr
                    ),
                    site_id = as.character(site@id),
                    lon = reanalysis__longitude(site@lon),
                    lat = as.numeric(site@lat),
                    product = as.character(product),
                    access = as.character(access),
                    extraction_method = as.character(extraction_method),
                    variable_id = as.character(variable_id),
                    year = as.integer(yr),
                    utc_start = min(sub_dt$utc_time),
                    utc_end = max(sub_dt$utc_time),
                    units = as.character(converted$units),
                    grid_lat = grid_lat,
                    grid_lon = grid_lon,
                    grid_dist_km = grid_dist_km,
                    grid_sources_json = grid_sources_json,
                    parquet_path = pq_rel,
                    asset_sha256 = as.character(asset_sha256),
                    created_at = now,
                    stringsAsFactors = FALSE
                )
            }
            series_df <- as.data.frame(data.table::rbindlist(
                series_list,
                use.names = TRUE
            ))
            replacements <- list(list(
                table = "reanalysis_series",
                column = "series_id",
                keys = series_df$series_id,
                rows = series_df
            ))
            if (!is.null(asset_rows) && nrow(asset_rows)) {
                asset_df <- as.data.frame(asset_rows)
                replacements <- c(
                    list(list(
                        table = "reanalysis_assets",
                        column = "asset_id",
                        keys = unique(asset_df$asset_id),
                        rows = asset_df
                    )),
                    replacements
                )
            }
            store_catalog__replace_rows_tx(conn, replacements)
            data.table::as.data.table(series_df)
        }
    )
}
# }}}

# Read one site's hourly UTC series for a raw variable across years via
# store_parquet__read_chunks(), deduplicating overlapping boundary days.
# When `lat` and `lon` are supplied and the exact `site_id` is absent, falls
# back to a verified matching coordinate in `reanalysis_series`.
# reanalysis_store__read_series {{{
reanalysis_store__read_series <- function(
    store,
    site_id,
    variable_id,
    years,
    product = "single_levels",
    extraction_method = "nearest",
    lat = NULL,
    lon = NULL
) {
    years <- sort(unique(as.integer(years)))
    reanalysis_store__with_db(
        store,
        read_only = TRUE,
        create = FALSE,
        lock = FALSE,
        fn = function(conn, root) {
            if (
                is.null(conn) ||
                    !"reanalysis_series" %in% ddb_list_tables(conn)
            ) {
                cli::cli_abort(
                    "Reanalysis store does not exist or has no indexed series at {.path {root}}."
                )
            }
            rows <- reanalysis_store__resolve_series_rows(
                conn = conn,
                root = root,
                site_id = site_id,
                variable_id = variable_id,
                years = years,
                product = product,
                extraction_method = extraction_method,
                lat = lat,
                lon = lon
            )
            if (nrow(rows) != length(years)) {
                missing_years <- setdiff(years, rows$year)
                cli::cli_abort(
                    "Reanalysis store is missing {.val {site_id}} {.val {variable_id}} year(s): {.val {missing_years}}."
                )
            }
            data.table::setorderv(rows, "year")
            paths <- vapply(
                rows$parquet_path,
                function(rel) store_abs_path(rel, root = root),
                character(1L)
            )
            missing_files <- paths[!file.exists(paths)]
            if (length(missing_files)) {
                cli::cli_abort(
                    "Reanalysis Parquet partition is missing: {.path {missing_files[[1L]]}}."
                )
            }
            dt <- store_parquet__read_chunks(
                conn,
                paths = paths,
                columns = c("utc_time", "value")
            )
            data.table::set(
                dt,
                j = "utc_time",
                value = as.POSIXct(
                    as.numeric(dt$utc_time),
                    origin = "1970-01-01",
                    tz = "UTC"
                )
            )
            data.table::setorderv(dt, "utc_time")
            if (collapse::any_duplicated(dt$utc_time)) {
                dt <- dt[!duplicated(dt$utc_time)]
            }
            grid_lat <- rows$grid_lat[[1L]]
            grid_lon <- rows$grid_lon[[1L]]
            grid_dist_km <- rows$grid_dist_km[[1L]]
            units <- rows$units[[1L]]
            if (
                !all(reanalysis_store__coords_equal(
                    rows$grid_lat,
                    rows$grid_lon,
                    grid_lat,
                    grid_lon
                ))
            ) {
                cli::cli_abort(
                    "Reanalysis store partitions for {.val {site_id}} {.val {variable_id}} have inconsistent grid coordinates."
                )
            }
            if (length(unique(rows$units)) != 1L) {
                cli::cli_abort(
                    "Reanalysis store partitions for {.val {site_id}} {.val {variable_id}} have inconsistent units."
                )
            }
            data.table::set(dt, j = "grid_lat", value = grid_lat)
            data.table::set(dt, j = "grid_lon", value = grid_lon)
            data.table::set(dt, j = "grid_dist_km", value = grid_dist_km)
            grid_sources <- NULL
            if ("grid_sources_json" %in% names(rows)) {
                non_na_gs <- rows$grid_sources_json[
                    !is.na(rows$grid_sources_json) &
                        nzchar(rows$grid_sources_json)
                ]
                if (length(non_na_gs)) {
                    grid_sources <- reanalysis_store__decode_grid_sources(
                        non_na_gs[[1L]]
                    )
                }
            }
            if (
                is.null(grid_sources) &&
                    identical(extraction_method, "nearest")
            ) {
                grid_sources <- reanalysis_store__nearest_corner_df(
                    grid_lat,
                    grid_lon,
                    grid_dist_km
                )
            }
            list(
                data = dt[],
                units = units,
                variable = variable_id,
                grid_lat = grid_lat,
                grid_lon = grid_lon,
                grid_dist_km = grid_dist_km,
                grid_sources = grid_sources,
                access = rows$access[[1L]],
                asset_sha256 = unique(collapse::na_rm(rows$asset_sha256)),
                all_assets_hashed = nrow(rows) > 0L &&
                    all(
                        !is.na(rows$asset_sha256) &
                            nzchar(rows$asset_sha256)
                    ),
                parquet_paths = paths,
                path = paths[[1L]]
            )
        }
    )
}
# }}}

# Build an empty typed failure table for partial ERA5 acquisition diagnostics.
# reanalysis_store__empty_failures {{{
reanalysis_store__empty_failures <- function() {
    data.table::data.table(
        site_id = character(),
        variable_id = character(),
        year_start = integer(),
        year_end = integer(),
        access = character(),
        error_class = character(),
        error = character()
    )
}
# }}}

# Record one structured slice-acquisition failure row.
# reanalysis_store__failure_row {{{
reanalysis_store__failure_row <- function(
    site_id,
    variable_id,
    year_start,
    year_end,
    access,
    error
) {
    err_class <- if (inherits(error, "condition")) {
        class(error)[[1L]]
    } else {
        "error"
    }
    err_msg <- if (inherits(error, "condition")) {
        conditionMessage(error)
    } else {
        as.character(error)[[1L]]
    }
    data.table::data.table(
        site_id = as.character(site_id)[[1L]],
        variable_id = as.character(variable_id)[[1L]],
        year_start = as.integer(year_start)[[1L]],
        year_end = as.integer(year_end)[[1L]],
        access = as.character(access)[[1L]],
        error_class = as.character(err_class)[[1L]],
        error = as.character(err_msg)[[1L]]
    )
}
# }}}

# Auth and dataset-licence errors apply globally to the configured CDS account
# and must abort immediately rather than dispatching doomed sibling requests.
# reanalysis_store__is_global_blocker {{{
reanalysis_store__is_global_blocker <- function(error) {
    inherits(
        error,
        c("epwshiftr_cds_auth_error", "epwshiftr_cds_license_error")
    )
}
# }}}

# Pre-check cached raw NetCDF assets once in the owning process so parallel
# mirai workers never open reanalysis.duckdb concurrently with the writer.
# reanalysis_store__lookup_cached_assets {{{
reanalysis_store__lookup_cached_assets <- function(store, asset_ids) {
    asset_ids <- unique(as.character(asset_ids))
    asset_ids <- asset_ids[!is.na(asset_ids) & nzchar(asset_ids)]
    if (!length(asset_ids)) {
        return(list())
    }
    root <- reanalysis_store__root(store)
    existing <- reanalysis_store__with_db(
        store,
        read_only = TRUE,
        create = FALSE,
        lock = FALSE,
        fn = function(conn, root) {
            if (
                is.null(conn) ||
                    !"reanalysis_assets" %in% ddb_list_tables(conn)
            ) {
                return(data.table::data.table())
            }
            data.table::as.data.table(store_catalog__read_in(
                conn,
                "reanalysis_assets",
                "asset_id",
                asset_ids
            ))
        }
    )
    n_ex <- nrow(existing)
    if (!n_ex) {
        return(list())
    }
    out <- vector("list", n_ex)
    out_names <- character(n_ex)
    n_ok <- 0L
    for (i in seq_len(n_ex)) {
        row <- existing[i]
        cached_path <- store_abs_path(row$path[[1L]], root = root)
        if (
            file.exists(cached_path) &&
                !is.na(row$sha256[[1L]]) &&
                identical(checksum_file(cached_path), row$sha256[[1L]])
        ) {
            n_ok <- n_ok + 1L
            out_names[[n_ok]] <- row$asset_id[[1L]]
            out[[n_ok]] <- list(
                path = normalizePath(
                    cached_path,
                    winslash = "/",
                    mustWork = TRUE
                ),
                sha256 = row$sha256[[1L]],
                bytes = as.numeric(row$bytes[[1L]]),
                asset_row = row,
                reused = TRUE
            )
        }
    }
    if (!n_ok) {
        return(list())
    }
    stats::setNames(out[seq_len(n_ok)], out_names[seq_len(n_ok)])
}
# }}}

# Read/write a file-local CDS submission state sidecar (<raw_abs>.state.json)
# so ambiguous mid-POST drops are never blindly resubmitted on resume and live
# remote CDS jobs can be resumed after transient poll/download interruptions.
# reanalysis_store__asset_state_read {{{
reanalysis_store__asset_state_read <- function(state_path) {
    if (!file.exists(state_path)) {
        return(NULL)
    }
    tryCatch(
        jsonlite::read_json(state_path, simplifyVector = TRUE),
        error = function(e) NULL
    )
}
# }}}

# reanalysis_store__asset_state_write {{{
reanalysis_store__asset_state_write <- function(state_path, state) {
    dir.create(dirname(state_path), recursive = TRUE, showWarnings = FALSE)
    tmp <- paste0(state_path, ".tmp-", Sys.getpid())
    jsonlite::write_json(
        state,
        tmp,
        auto_unbox = TRUE,
        null = "null",
        pretty = FALSE
    )
    if (!file.rename(tmp, state_path)) {
        unlink(tmp)
    }
    invisible(state_path)
}
# }}}

# Construct one serializable ERA5 fetch job payload shared across ARCO and
# gridded CDS requests. Carries only plain values + S7 site (never DuckDB).
# reanalysis_store__make_fetch_job {{{
reanalysis_store__make_fetch_job <- function(
    asset_id,
    store_path,
    dataset_id,
    request,
    product,
    access,
    variable_id,
    site,
    site_key,
    year_start,
    year_end,
    source,
    overwrite,
    extraction_method,
    ref_field,
    first_ref
) {
    job <- list(
        asset_id = asset_id,
        store_path = store_path,
        dataset_id = dataset_id,
        request = request,
        product = product,
        access = access,
        variable_id = variable_id,
        site = site,
        site_key = site_key,
        year_start = as.integer(year_start),
        year_end = as.integer(year_end),
        source = source,
        overwrite = isTRUE(overwrite),
        extraction_method = extraction_method,
        cached_asset = NULL
    )
    job[[ref_field]] <- list(first_ref)
    job
}
# }}}

# Attach pre-verified cached raw assets from reanalysis_assets once in the
# owning process before launching workers.
# reanalysis_store__attach_cached_assets {{{
reanalysis_store__attach_cached_assets <- function(jobs, store, overwrite) {
    if (isTRUE(overwrite) || !length(jobs)) {
        return(jobs)
    }
    cached_map <- reanalysis_store__lookup_cached_assets(
        store,
        vapply(jobs, `[[`, character(1L), "asset_id")
    )
    if (!length(cached_map)) {
        return(jobs)
    }
    for (j_idx in seq_along(jobs)) {
        aid <- jobs[[j_idx]]$asset_id
        if (!is.null(cached_map[[aid]])) {
            jobs[[j_idx]]$cached_asset <- cached_map[[aid]]
        }
    }
    jobs
}
# }}}

# Return TRUE when a slice error must abort the acquisition immediately rather
# than recording a partial failure and continuing sibling slices.
# reanalysis_store__should_abort {{{
reanalysis_store__should_abort <- function(err, allow_partial) {
    !isTRUE(allow_partial) || reanalysis_store__is_global_blocker(err)
}
# }}}

# Dispatch planned ERA5 fetch jobs. Single-worker or single-job runs execute
# synchronously in-process with the live reporter forwarded to cds__wait() so
# progress heartbeats, cancellation, and in-process test mocks all work; multi-
# worker runs delegate to source__apply() with main-process single-writer collect.
# reanalysis_store__run_fetch_jobs {{{
reanalysis_store__run_fetch_jobs <- function(
    jobs,
    collect,
    on_error = NULL,
    workers = 1L,
    reporter = NULL
) {
    if (!length(jobs)) {
        return(invisible(NULL))
    }
    effective_workers <- min(as.integer(workers), length(jobs))
    if (effective_workers == 1L) {
        for (job in jobs) {
            if (!is.null(reporter)) {
                reporter$check_cancel("reanalysis")
            }
            value <- tryCatch(
                reanalysis_store__worker_fetch(job, reporter = reporter),
                error = base::identity
            )
            if (inherits(value, "error")) {
                if (is.null(on_error)) {
                    stop(value)
                }
                on_error(job, value)
            } else {
                collect(job, value)
            }
        }
        return(invisible(NULL))
    }
    source__apply(
        jobs = jobs,
        read = reanalysis_store__worker_fetch,
        collect = collect,
        reporter = reporter,
        on_error = on_error,
        workers = effective_workers,
        prefix = "epwshiftr-reanalysis"
    )
}
# }}}

# Upsert one verified raw asset row into reanalysis_assets immediately after
# download so split monthly CDS jobs reuse already-fetched months on resume.
# reanalysis_store__record_asset {{{
reanalysis_store__record_asset <- function(store, asset_row) {
    if (is.null(asset_row) || !nrow(asset_row)) {
        return(invisible(NULL))
    }
    asset_df <- as.data.frame(asset_row)
    reanalysis_store__with_db(
        store,
        read_only = FALSE,
        create = TRUE,
        lock = TRUE,
        fn = function(conn, root) {
            store_catalog__replace_rows_tx(
                conn,
                list(list(
                    table = "reanalysis_assets",
                    column = "asset_id",
                    keys = unique(asset_df$asset_id),
                    rows = asset_df
                ))
            )
        }
    )
    invisible(NULL)
}
# }}}

# Execute one self-contained ERA5 raw fetch + NetCDF read inside a mirai worker
# (or synchronously in-process with the live reporter). Workers never open DuckDB.
# reanalysis_store__worker_fetch {{{
reanalysis_store__worker_fetch <- function(job, reporter = NULL) {
    fetched <- reanalysis_store__fetch_raw_asset(
        store = job$store_path,
        dataset_id = job$dataset_id,
        request = job$request,
        product = job$product,
        access = job$access,
        variable_id = job$variable_id,
        site_key = job$site_key,
        year_start = job$year_start,
        year_end = job$year_end,
        source = job$source,
        overwrite = job$overwrite,
        reporter = reporter,
        check_db = FALSE,
        cached_asset = job$cached_asset
    )
    read <- reanalysis_store__read_raw_netcdf(
        fetched$path,
        job$variable_id,
        job$site,
        extraction_method = job$extraction_method
    )
    list(fetched = fetched, read = read)
}
# }}}

# Retrieve one provider request into the content-addressed raw asset area,
# reusing a checksum-verified raw asset from reanalysis_assets when present.
# reanalysis_store__fetch_raw_asset {{{
reanalysis_store__fetch_raw_asset <- function(
    store,
    dataset_id,
    request,
    product,
    access,
    variable_id,
    site_key,
    year_start,
    year_end,
    source = NULL,
    overwrite = FALSE,
    reporter = NULL,
    check_db = TRUE,
    cached_asset = NULL
) {
    root <- reanalysis_store__root(store)
    request_hash <- state__hash(dataset_id, request)
    asset_id <- reanalysis_store__asset_id(
        product,
        access,
        variable_id,
        request_hash
    )
    raw_abs <- reanalysis_store__raw_path(
        root,
        product,
        access,
        variable_id,
        request_hash
    )

    if (!isTRUE(overwrite) && !is.null(cached_asset)) {
        return(cached_asset)
    }

    if (!isTRUE(overwrite) && isTRUE(check_db)) {
        existing <- reanalysis_store__with_db(
            store,
            read_only = TRUE,
            create = FALSE,
            lock = FALSE,
            fn = function(conn, root) {
                if (
                    is.null(conn) ||
                        !"reanalysis_assets" %in% ddb_list_tables(conn)
                ) {
                    return(data.table::data.table())
                }
                data.table::as.data.table(store_catalog__read_where(
                    conn,
                    "reanalysis_assets",
                    list(asset_id = asset_id)
                ))
            }
        )
        if (nrow(existing) == 1L) {
            cached_path <- store_abs_path(existing$path[[1L]], root = root)
            if (
                file.exists(cached_path) &&
                    !is.na(existing$sha256[[1L]]) &&
                    identical(checksum_file(cached_path), existing$sha256[[1L]])
            ) {
                return(list(
                    path = normalizePath(
                        cached_path,
                        winslash = "/",
                        mustWork = TRUE
                    ),
                    sha256 = existing$sha256[[1L]],
                    bytes = as.numeric(existing$bytes[[1L]]),
                    asset_row = existing,
                    reused = TRUE
                ))
            }
        }
    }

    dir.create(dirname(raw_abs), recursive = TRUE, showWarnings = FALSE)
    wait_timeout <- if (!is.null(source)) {
        state__coalesce(source@options$timeout, 86400)
    } else {
        86400
    }
    poll_interval <- if (!is.null(source)) {
        state__coalesce(source@options$poll_interval, 5)
    } else {
        5
    }
    state_path <- paste0(raw_abs, ".state.json")
    asset_state <- reanalysis_store__asset_state_read(state_path)
    if (
        isTRUE(overwrite) &&
            is.list(asset_state) &&
            identical(asset_state$status, "downloaded")
    ) {
        asset_state <- NULL
    }
    state_current <- if (is.list(asset_state)) asset_state else list()
    update_state <- function(status, job = state_current$job, ...) {
        state_current <<- utils::modifyList(
            state_current,
            c(list(status = status, job = job), list(...)),
            keep.null = TRUE
        )
        reanalysis_store__asset_state_write(state_path, state_current)
        invisible(NULL)
    }
    res <- cds__retrieve_durable(
        dataset_id = dataset_id,
        request = request,
        target = raw_abs,
        state = asset_state,
        overwrite = isTRUE(overwrite),
        lock_path = raw_abs,
        lock_timeout = max(30, as.numeric(wait_timeout)),
        on_ambiguous = "abort",
        ambiguous_detail = state_path,
        wait_timeout = wait_timeout,
        poll_interval = poll_interval,
        reporter = reporter,
        extract_zip = TRUE,
        compute_checksum = TRUE,
        error_mode = "abort",
        callbacks = list(
            before_submit = function() {
                update_state(status = "ambiguous", job = NULL)
            },
            on_submitted = function(submitted) {
                update_state(status = "submitted", job = submitted)
            },
            on_downloaded = function(result) {
                update_state(
                    status = "downloaded",
                    expected_sha256 = result$sha256,
                    expected_bytes = result$bytes
                )
            },
            on_failure = function(info) {
                if (
                    identical(info$phase, "submit") &&
                        isTRUE(info$pre_job_rejected)
                ) {
                    update_state(
                        status = "failed",
                        job = NULL,
                        error = info$redacted_message
                    )
                } else if (
                    identical(info$phase, "retrieve") &&
                        inherits(info$error, "epwshiftr_cds_processing_error")
                ) {
                    # Remote CDS job terminated in a failed/rejected state;
                    # clear the dead locator so resume submits a fresh job.
                    update_state(
                        status = "failed",
                        job = NULL,
                        error = info$redacted_message
                    )
                } else if (identical(info$phase, "retrieve")) {
                    update_state(
                        status = "retrieval_error",
                        error = info$redacted_message
                    )
                }
            }
        )
    )
    resolved_path <- normalizePath(res$path, winslash = "/", mustWork = TRUE)
    sha <- if (checkmate::test_string(res$sha256, min.chars = 1L)) {
        res$sha256
    } else {
        checksum_file(resolved_path)
    }
    bytes <- as.numeric(file.info(resolved_path)$size)
    asset_row <- data.frame(
        asset_id = asset_id,
        product = as.character(product),
        access = as.character(access),
        variable_id = as.character(variable_id),
        site_key = as.character(site_key),
        year_start = as.integer(year_start),
        year_end = as.integer(year_end),
        request_hash = as.character(request_hash),
        path = store_rel_path(resolved_path, root = root),
        sha256 = as.character(sha),
        bytes = bytes,
        created_at = state__now_utc(),
        stringsAsFactors = FALSE
    )
    list(
        path = resolved_path,
        sha256 = sha,
        bytes = bytes,
        asset_row = asset_row,
        reused = isTRUE(res$reused)
    )
}
# }}}

# Incrementally acquire missing (site, raw_variable, year) ERA5 slices into the
# unified store, downloading only missing slices through a bounded worker pool
# while persisting normalized hourly UTC Parquet partitions + DuckDB index rows
# atomically from the owning process.
# reanalysis_store__acquire {{{
reanalysis_store__acquire <- function(
    source,
    sites,
    store = esg_store_dir(),
    variables = NULL,
    extraction_method = c("nearest", "idw", "bilinear", "mean"),
    overwrite = FALSE,
    resume = TRUE,
    reporter = NULL,
    workers = NULL,
    allow_partial = FALSE
) {
    if (
        !S7::S7_inherits(source, ShiftReanalysisSpec) ||
            !identical(source@dataset, "era5")
    ) {
        cli::cli_abort("`source` must be a {.fn shift_era5} specification.")
    }
    extraction_method <- match.arg(extraction_method)
    checkmate::assert_flag(overwrite)
    checkmate::assert_flag(resume)
    checkmate::assert_flag(allow_partial)
    resolved_workers <- shift_execution__reanalysis_workers(workers)
    sites <- reanalysis_store__normalize_sites(sites)
    req_variables <- shift_stage__coalesce(
        shift_stage__coalesce(variables, source@variables),
        REANALYSIS_STORE_DEFAULT_VARIABLES
    )
    checkmate::assert_character(
        req_variables,
        any.missing = FALSE,
        min.len = 1L,
        min.chars = 1L
    )
    req_variables <- unique(req_variables)
    raw_variables <- era5__source_variables(req_variables, source@product)
    access <- reanalysis_store__resolve_access(
        source,
        raw_variables,
        extraction_method
    )
    dataset_id <- era5__dataset_id(source@product, access)
    years <- sort(unique(as.integer(source@years)))
    site_ids <- vapply(sites, function(s) s@id, character(1L))
    store_path <- reanalysis_store__base_dir(store)
    root <- reanalysis_store__root(store)

    # Ensure the database exists even when all slices are already present.
    reanalysis_store__with_db(
        store,
        read_only = FALSE,
        create = TRUE,
        lock = TRUE,
        fn = function(conn, root) invisible(TRUE)
    )

    existing <- if (isTRUE(resume) && !isTRUE(overwrite)) {
        reanalysis_store__query_series(
            store,
            site_ids = site_ids,
            variable_ids = raw_variables,
            years = years,
            product = source@product,
            extraction_method = extraction_method
        )
    } else {
        data.table::data.table()
    }

    # Build lookup of verified present (site_id, variable_id, year) keys.
    present_keys <- character()
    if (nrow(existing)) {
        site_map <- stats::setNames(sites, site_ids)
        n_ex <- nrow(existing)
        valid_ex <- logical(n_ex)
        for (i in seq_len(n_ex)) {
            s <- site_map[[existing$site_id[[i]]]]
            if (is.null(s)) {
                next
            }
            coord_ok <- reanalysis_store__coords_equal(
                existing$lat[[i]],
                existing$lon[[i]],
                s@lat,
                s@lon
            )
            pq_abs <- store_abs_path(existing$parquet_path[[i]], root = root)
            if (isTRUE(coord_ok) && file.exists(pq_abs)) {
                valid_ex[[i]] <- TRUE
            }
        }
        existing <- existing[valid_ex]
        if (nrow(existing)) {
            present_keys <- paste(
                existing$site_id,
                existing$variable_id,
                existing$year,
                sep = "\r"
            )
        }
    }

    total_slices <- length(sites) * length(raw_variables) * length(years)
    reused_series <- 0L
    acquired_series <- 0L
    downloaded_requests <- 0L
    unit_idx <- 0L
    total_units <- length(sites) * length(raw_variables)
    manifest <- era5__variable_manifest()

    # Phase 1: determine all missing (site, variable, contiguous block_years)
    # units up front before opening any worker pool.
    planned_units <- vector("list", total_units)
    n_planned_units <- 0L
    for (site in sites) {
        s_key <- reanalysis_store__site_key(site@lat, site@lon)
        for (variable in raw_variables) {
            unit_idx <- unit_idx + 1L
            slice_keys <- paste(site@id, variable, years, sep = "\r")
            is_present <- slice_keys %in% present_keys
            # Coordinate fallback: when exact site_id rows are absent, reuse
            # verified Parquet partitions stored under another site_id at
            # identical coordinates (within 1e-6 deg circular longitude).
            if (isTRUE(resume) && !isTRUE(overwrite) && any(!is_present)) {
                missing_idx <- which(!is_present)
                if (
                    reanalysis_store__has_series(
                        store = store,
                        site = site,
                        variable_id = variable,
                        years = years[missing_idx],
                        product = source@product,
                        extraction_method = extraction_method
                    )
                ) {
                    is_present[missing_idx] <- TRUE
                } else if (length(missing_idx) > 1L) {
                    for (mi in missing_idx) {
                        if (
                            reanalysis_store__has_series(
                                store = store,
                                site = site,
                                variable_id = variable,
                                years = years[[mi]],
                                product = source@product,
                                extraction_method = extraction_method
                            )
                        ) {
                            is_present[[mi]] <- TRUE
                        }
                    }
                }
            }
            reused_series <- reused_series + sum(is_present)
            missing_years <- years[!is_present]
            if (!length(missing_years)) {
                if (!is.null(reporter)) {
                    reporter$unit_completed(
                        sprintf("Reused ERA5 %s (%s)", variable, site@id),
                        current = unit_idx,
                        total = total_units,
                        outcome = "skipped"
                    )
                }
                next
            }
            blocks <- split(
                missing_years,
                cumsum(c(TRUE, diff(missing_years) != 1L))
            )
            n_planned_units <- n_planned_units + 1L
            planned_units[[n_planned_units]] <- list(
                unit_idx = unit_idx,
                site = site,
                site_key = s_key,
                variable = variable,
                blocks = lapply(blocks, function(b) sort(unique(as.integer(b))))
            )
        }
    }
    planned_units <- planned_units[seq_len(n_planned_units)]

    failure_list <- list()
    failure_seen <- new.env(parent = emptyenv())
    record_failure <- function(site_id, variable_id, block_years, error) {
        y0 <- min(block_years)
        y1 <- max(block_years)
        fkey <- paste(site_id, variable_id, y0, y1, sep = "\r")
        if (exists(fkey, envir = failure_seen, inherits = FALSE)) {
            return(invisible(NULL))
        }
        assign(fkey, TRUE, envir = failure_seen)
        failure_list[[
            length(failure_list) + 1L
        ]] <<- reanalysis_store__failure_row(
            site_id = site_id,
            variable_id = variable_id,
            year_start = y0,
            year_end = y1,
            access = access,
            error = error
        )
        invisible(NULL)
    }

    if (n_planned_units > 0L) {
        # Track per-unit block completion so reporter$unit_completed() fires
        # once every block belonging to a (site, variable) unit has settled.
        unit_total_blocks <- vapply(
            planned_units,
            function(u) length(u$blocks),
            integer(1L)
        )
        unit_done_blocks <- integer(n_planned_units)
        unit_failed_blocks <- integer(n_planned_units)
        unit_started <- logical(n_planned_units)

        mark_unit_started <- function(u_idx) {
            if (!is.null(reporter) && !isTRUE(unit_started[[u_idx]])) {
                unit_started[[u_idx]] <<- TRUE
                u <- planned_units[[u_idx]]
                reporter$unit_started(
                    sprintf("ERA5 %s (%s)", u$variable, u$site@id),
                    current = u$unit_idx,
                    total = total_units,
                    details = list(
                        unit_type = "reanalysis_variable",
                        site_id = u$site@id,
                        variable = u$variable,
                        access = access
                    )
                )
            }
        }
        mark_unit_block_settled <- function(u_idx, failed = FALSE) {
            unit_done_blocks[[u_idx]] <<- unit_done_blocks[[u_idx]] + 1L
            if (isTRUE(failed)) {
                unit_failed_blocks[[u_idx]] <<- unit_failed_blocks[[u_idx]] + 1L
            }
            if (
                !is.null(reporter) &&
                    unit_done_blocks[[u_idx]] >= unit_total_blocks[[u_idx]]
            ) {
                u <- planned_units[[u_idx]]
                outcome <- if (unit_failed_blocks[[u_idx]] > 0L) {
                    "failed"
                } else {
                    "completed"
                }
                reporter$unit_completed(
                    sprintf("Prepared ERA5 %s (%s)", u$variable, u$site@id),
                    current = u$unit_idx,
                    total = total_units,
                    outcome = outcome
                )
            }
        }

        total_blocks <- sum(unit_total_blocks)
        if (identical(access, "arco")) {
            # Deduplicate identical ARCO requests by content-addressed asset_id
            # so co-located sites never race on the same CDS request or file lock.
            job_index <- new.env(parent = emptyenv())
            jobs <- vector("list", total_blocks)
            n_jobs <- 0L
            for (u_idx in seq_len(n_planned_units)) {
                u <- planned_units[[u_idx]]
                mark_unit_started(u_idx)
                for (block_years in u$blocks) {
                    block_spec <- shift_era5(
                        years = block_years,
                        product = source@product,
                        access = "arco"
                    )
                    request <- era5__request(
                        block_spec,
                        u$variable,
                        u$site,
                        "arco"
                    )
                    req_hash <- state__hash(dataset_id, request)
                    aid <- reanalysis_store__asset_id(
                        source@product,
                        "arco",
                        u$variable,
                        req_hash
                    )
                    target <- list(
                        u_idx = u_idx,
                        site = u$site,
                        variable_id = u$variable,
                        block_years = block_years
                    )
                    if (exists(aid, envir = job_index, inherits = FALSE)) {
                        j_idx <- get(aid, envir = job_index, inherits = FALSE)
                        jobs[[j_idx]]$targets[[
                            length(jobs[[j_idx]]$targets) + 1L
                        ]] <- target
                    } else {
                        n_jobs <- n_jobs + 1L
                        assign(aid, n_jobs, envir = job_index)
                        jobs[[n_jobs]] <- reanalysis_store__make_fetch_job(
                            asset_id = aid,
                            store_path = store_path,
                            dataset_id = dataset_id,
                            request = request,
                            product = source@product,
                            access = "arco",
                            variable_id = u$variable,
                            site = u$site,
                            site_key = u$site_key,
                            year_start = min(block_years),
                            year_end = max(block_years),
                            source = source,
                            overwrite = overwrite,
                            extraction_method = extraction_method,
                            ref_field = "targets",
                            first_ref = target
                        )
                    }
                }
            }
            jobs <- reanalysis_store__attach_cached_assets(
                jobs[seq_len(n_jobs)],
                store,
                overwrite
            )

            collect_arco <- function(job, value) {
                if (!isTRUE(value$fetched$reused)) {
                    downloaded_requests <<- downloaded_requests + 1L
                }
                for (tgt in job$targets) {
                    ingest_err <- tryCatch(
                        {
                            reanalysis_store__ingest_series(
                                store = store,
                                site = tgt$site,
                                variable_id = tgt$variable_id,
                                years = tgt$block_years,
                                field_data = value$read$data,
                                units = value$read$units,
                                product = source@product,
                                access = "arco",
                                extraction_method = extraction_method,
                                asset_rows = value$fetched$asset_row,
                                asset_sha256 = value$fetched$sha256,
                                overwrite = TRUE,
                                grid_sources = value$read$grid_sources
                            )
                            NULL
                        },
                        error = base::identity
                    )
                    if (inherits(ingest_err, "error")) {
                        if (
                            reanalysis_store__should_abort(
                                ingest_err,
                                allow_partial
                            )
                        ) {
                            stop(ingest_err)
                        }
                        record_failure(
                            tgt$site@id,
                            tgt$variable_id,
                            tgt$block_years,
                            ingest_err
                        )
                        mark_unit_block_settled(tgt$u_idx, failed = TRUE)
                    } else {
                        acquired_series <<- acquired_series +
                            length(tgt$block_years)
                        mark_unit_block_settled(tgt$u_idx, failed = FALSE)
                    }
                }
            }

            error_arco <- if (isTRUE(allow_partial)) {
                function(job, err) {
                    if (reanalysis_store__is_global_blocker(err)) {
                        stop(err)
                    }
                    for (tgt in job$targets) {
                        record_failure(
                            tgt$site@id,
                            tgt$variable_id,
                            tgt$block_years,
                            err
                        )
                        mark_unit_block_settled(tgt$u_idx, failed = TRUE)
                    }
                }
            } else {
                NULL
            }

            reanalysis_store__run_fetch_jobs(
                jobs = jobs,
                collect = collect_arco,
                on_error = error_arco,
                workers = resolved_workers,
                reporter = reporter
            )
        } else {
            # Gridded CDS: split each contiguous year block into monthly
            # single-variable requests with minimal enclosing bounding box
            # (+-0.125 or +-0.25 deg) and dispatch months across the bounded pool.
            block_meta <- vector("list", total_blocks)
            block_months <- vector("list", total_blocks)
            b_idx <- 0L
            total_months <- 0L
            for (u_idx in seq_len(n_planned_units)) {
                u <- planned_units[[u_idx]]
                mark_unit_started(u_idx)
                for (block_years in u$blocks) {
                    pad_start <- as.Date(sprintf(
                        "%04d-01-01",
                        min(block_years)
                    )) -
                        1L
                    pad_end <- as.Date(sprintf(
                        "%04d-12-31",
                        max(block_years)
                    )) +
                        1L
                    days <- seq(pad_start, pad_end, by = "day")
                    months <- split(days, format(days, "%Y-%m"))
                    n_months <- length(months)
                    b_idx <- b_idx + 1L
                    total_months <- total_months + n_months
                    block_months[[b_idx]] <- months
                    block_meta[[b_idx]] <- list(
                        u_idx = u_idx,
                        site = u$site,
                        site_key = u$site_key,
                        variable_id = u$variable,
                        block_years = block_years,
                        n_months = n_months
                    )
                }
            }

            job_index <- new.env(parent = emptyenv())
            jobs <- vector("list", total_months)
            n_jobs <- 0L
            for (b_idx in seq_len(total_blocks)) {
                b <- block_meta[[b_idx]]
                era_var <- manifest[
                    variable_id == b$variable_id &
                        get(source@product) %in% TRUE,
                    era_variable
                ][[1L]]
                area <- reanalysis_store__cds_area(
                    lat = b$site@lat,
                    lon = b$site@lon,
                    product = source@product,
                    extraction_method = extraction_method
                )
                months <- block_months[[b_idx]]
                for (m_idx in seq_len(b$n_months)) {
                    m_days <- months[[m_idx]]
                    request <- list(
                        variable = era_var,
                        year = format(m_days[[1L]], "%Y"),
                        month = format(m_days[[1L]], "%m"),
                        day = format(m_days, "%d"),
                        time = sprintf("%02d:00", 0:23),
                        area = area,
                        data_format = "netcdf",
                        download_format = "unarchived"
                    )
                    if (identical(source@product, "single_levels")) {
                        request$product_type <- "reanalysis"
                    }
                    m_year <- as.integer(request$year)
                    req_hash <- state__hash(dataset_id, request)
                    aid <- reanalysis_store__asset_id(
                        source@product,
                        "cds",
                        b$variable_id,
                        req_hash
                    )
                    slot_ref <- list(b_idx = b_idx, m_idx = m_idx)
                    if (exists(aid, envir = job_index, inherits = FALSE)) {
                        j_idx <- get(
                            aid,
                            envir = job_index,
                            inherits = FALSE
                        )
                        jobs[[j_idx]]$slots[[
                            length(jobs[[j_idx]]$slots) + 1L
                        ]] <- slot_ref
                    } else {
                        n_jobs <- n_jobs + 1L
                        assign(aid, n_jobs, envir = job_index)
                        jobs[[n_jobs]] <- reanalysis_store__make_fetch_job(
                            asset_id = aid,
                            store_path = store_path,
                            dataset_id = dataset_id,
                            request = request,
                            product = source@product,
                            access = "cds",
                            variable_id = b$variable_id,
                            site = b$site,
                            site_key = b$site_key,
                            year_start = m_year,
                            year_end = m_year,
                            source = source,
                            overwrite = overwrite,
                            extraction_method = extraction_method,
                            ref_field = "slots",
                            first_ref = slot_ref
                        )
                    }
                }
            }
            jobs <- reanalysis_store__attach_cached_assets(
                jobs[seq_len(n_jobs)],
                store,
                overwrite
            )

            n_blocks <- total_blocks
            block_reads <- lapply(block_meta, function(b) {
                vector("list", b$n_months)
            })
            block_assets <- lapply(block_meta, function(b) {
                vector("list", b$n_months)
            })
            block_shas <- lapply(block_meta, function(b) {
                character(b$n_months)
            })
            block_received <- integer(n_blocks)
            block_failed <- logical(n_blocks)
            block_settled <- logical(n_blocks)

            finalize_cds_block <- function(b_idx) {
                b <- block_meta[[b_idx]]
                month_reads <- block_reads[[b_idx]]
                month_assets <- block_assets[[b_idx]]
                month_shas <- block_shas[[b_idx]]
                declared_units <- unique(vapply(
                    month_reads,
                    `[[`,
                    character(1L),
                    "units"
                ))
                if (length(declared_units) != 1L) {
                    cli::cli_abort(
                        "Split CDS assets changed units for {.val {b$variable_id}}."
                    )
                }
                month_lats <- vapply(
                    month_reads,
                    `[[`,
                    numeric(1L),
                    "grid_lat"
                )
                month_lons <- vapply(
                    month_reads,
                    `[[`,
                    numeric(1L),
                    "grid_lon"
                )
                if (
                    !all(reanalysis_store__coords_equal(
                        month_lats,
                        month_lons,
                        month_lats[[1L]],
                        month_lons[[1L]]
                    ))
                ) {
                    cli::cli_abort(
                        "Split CDS assets changed extraction grid coordinates for {.val {b$variable_id}}."
                    )
                }
                combined_dt <- data.table::rbindlist(
                    lapply(month_reads, `[[`, "data"),
                    use.names = TRUE
                )
                data.table::setorderv(combined_dt, "utc_time")
                if (collapse::any_duplicated(combined_dt$utc_time)) {
                    combined_dt <- combined_dt[
                        !duplicated(combined_dt$utc_time)
                    ]
                }
                asset_rows <- data.table::rbindlist(
                    month_assets,
                    use.names = TRUE
                )
                block_sha <- state__hash(month_shas)
                reanalysis_store__ingest_series(
                    store = store,
                    site = b$site,
                    variable_id = b$variable_id,
                    years = b$block_years,
                    field_data = combined_dt,
                    units = declared_units[[1L]],
                    product = source@product,
                    access = "cds",
                    extraction_method = extraction_method,
                    asset_rows = asset_rows,
                    asset_sha256 = block_sha,
                    overwrite = TRUE,
                    grid_sources = month_reads[[1L]]$grid_sources
                )
                acquired_series <<- acquired_series + length(b$block_years)
                invisible(NULL)
            }

            collect_cds <- function(job, value) {
                if (!isTRUE(value$fetched$reused)) {
                    downloaded_requests <<- downloaded_requests + 1L
                    reanalysis_store__record_asset(
                        store,
                        value$fetched$asset_row
                    )
                }
                for (sl in job$slots) {
                    b_idx <- sl$b_idx
                    m_idx <- sl$m_idx
                    if (isTRUE(block_failed[[b_idx]])) {
                        next
                    }
                    block_reads[[b_idx]][[m_idx]] <<- value$read
                    block_assets[[b_idx]][[m_idx]] <<- value$fetched$asset_row
                    block_shas[[b_idx]][[m_idx]] <<- value$fetched$sha256
                    block_received[[b_idx]] <<- block_received[[b_idx]] + 1L
                    if (
                        block_received[[b_idx]] >= block_meta[[b_idx]]$n_months
                    ) {
                        b <- block_meta[[b_idx]]
                        block_err <- tryCatch(
                            {
                                finalize_cds_block(b_idx)
                                NULL
                            },
                            error = base::identity
                        )
                        # Release per-month data frames once this block settles.
                        block_reads[b_idx] <<- list(NULL)
                        block_assets[b_idx] <<- list(NULL)
                        block_settled[[b_idx]] <<- TRUE
                        if (inherits(block_err, "error")) {
                            block_failed[[b_idx]] <<- TRUE
                            if (
                                reanalysis_store__should_abort(
                                    block_err,
                                    allow_partial
                                )
                            ) {
                                stop(block_err)
                            }
                            record_failure(
                                b$site@id,
                                b$variable_id,
                                b$block_years,
                                block_err
                            )
                            mark_unit_block_settled(b$u_idx, failed = TRUE)
                        } else {
                            mark_unit_block_settled(b$u_idx, failed = FALSE)
                        }
                    }
                }
            }

            error_cds <- if (isTRUE(allow_partial)) {
                function(job, err) {
                    if (reanalysis_store__is_global_blocker(err)) {
                        stop(err)
                    }
                    for (sl in job$slots) {
                        b_idx <- sl$b_idx
                        b <- block_meta[[b_idx]]
                        record_failure(
                            b$site@id,
                            b$variable_id,
                            b$block_years,
                            err
                        )
                        block_failed[[b_idx]] <<- TRUE
                        block_reads[b_idx] <<- list(NULL)
                        block_assets[b_idx] <<- list(NULL)
                        if (!isTRUE(block_settled[[b_idx]])) {
                            block_settled[[b_idx]] <<- TRUE
                            mark_unit_block_settled(b$u_idx, failed = TRUE)
                        }
                    }
                }
            } else {
                NULL
            }

            reanalysis_store__run_fetch_jobs(
                jobs = jobs,
                collect = collect_cds,
                on_error = error_cds,
                workers = resolved_workers,
                reporter = reporter
            )
        }
    }

    failures_dt <- if (length(failure_list)) {
        data.table::rbindlist(failure_list, use.names = TRUE)
    } else {
        reanalysis_store__empty_failures()
    }
    failed_series <- if (nrow(failures_dt)) {
        sum(failures_dt$year_end - failures_dt$year_start + 1L)
    } else {
        0L
    }

    series_rows <- reanalysis_store__query_series(
        store,
        site_ids = site_ids,
        variable_ids = raw_variables,
        years = years,
        product = source@product,
        extraction_method = extraction_method
    )
    list(
        store_path = store_path,
        reanalysis_root = root,
        product = source@product,
        access = access,
        dataset_id = dataset_id,
        extraction_method = extraction_method,
        sites = sites,
        variables = req_variables,
        raw_variables = raw_variables,
        years = years,
        series = series_rows,
        total_series = as.integer(total_slices),
        reused_series = as.integer(reused_series),
        acquired_series = as.integer(acquired_series),
        failed_series = as.integer(failed_series),
        downloaded_requests = as.integer(downloaded_requests),
        workers = as.integer(resolved_workers),
        complete = nrow(failures_dt) == 0L,
        failures = failures_dt
    )
}
# }}}

# Read static ERA5 geopotential (z, m^2 s^-2) from a NetCDF or ZIP archive
# at the nearest grid point and convert to elevation (m = z / 9.80665).
# reanalysis_store__read_geopotential_nc {{{
reanalysis_store__read_geopotential_nc <- function(path, lat, lon) {
    checkmate::assert_string(path, min.chars = 1L)
    if (!file.exists(path)) {
        cli::cli_abort("ERA5 geopotential asset is missing: {.path {path}}.")
    }
    netcdf <- path
    if (cds__is_zip_file(path)) {
        tmp_dir <- tempfile("reanalysis-geopot-")
        dir.create(tmp_dir, recursive = TRUE, showWarnings = FALSE)
        on.exit(unlink(tmp_dir, recursive = TRUE, force = TRUE), add = TRUE)
        netcdf <- cds__extract_netcdf_archive(path, tmp_dir)
    }
    handle <- RNetCDF::open.nc(netcdf)
    on.exit(RNetCDF::close.nc(handle), add = TRUE, after = FALSE)
    vars <- era__netcdf_variables(handle)
    found <- intersect(c("z", "geopotential"), vars)
    if (length(found) != 1L) {
        cli::cli_abort(
            "Expected exactly one ERA5 geopotential field (`z` or `geopotential`)."
        )
    }
    lat_name <- intersect(c("latitude", "lat"), vars)
    lon_name <- intersect(c("longitude", "lon"), vars)
    latitude <- if (length(lat_name) == 1L) {
        era__netcdf_coordinate(handle, lat_name)
    } else {
        as.numeric(lat)
    }
    longitude <- reanalysis__longitude(
        if (length(lon_name) == 1L) {
            era__netcdf_coordinate(handle, lon_name)
        } else {
            as.numeric(lon)
        }
    )
    yi <- which.min(abs(latitude - lat))
    xi <- which.min(abs(
        ((longitude - reanalysis__longitude(lon) + 180) %% 360) - 180
    ))
    info <- RNetCDF::var.inq.nc(handle, found)
    dimids <- if (length(info$dimids) && !collapse::allNA(info$dimids)) {
        info$dimids
    } else {
        integer()
    }
    raw_val <- if (!length(dimids)) {
        as.numeric(RNetCDF::var.get.nc(handle, found, unpack = TRUE))
    } else {
        lat_dims <- if (length(lat_name) == 1L) {
            vi <- RNetCDF::var.inq.nc(handle, lat_name)
            if (vi$ndims == 0L) integer() else vi$dimids
        } else {
            integer()
        }
        lon_dims <- if (length(lon_name) == 1L) {
            vi <- RNetCDF::var.inq.nc(handle, lon_name)
            if (vi$ndims == 0L) integer() else vi$dimids
        } else {
            integer()
        }
        starts <- rep(1L, length(dimids))
        counts <- rep(1L, length(dimids))
        starts[dimids %in% lat_dims] <- yi
        starts[dimids %in% lon_dims] <- xi
        as.numeric(RNetCDF::var.get.nc(
            handle,
            found,
            start = starts,
            count = counts,
            unpack = TRUE
        ))
    }
    if (length(raw_val) != 1L || !is.finite(raw_val)) {
        cli::cli_abort(
            "ERA5 geopotential value must be a single finite number."
        )
    }
    units_attr <- era__netcdf_attribute(handle, found, "units")
    units_clean <- if (
        is.null(units_attr) || !length(units_attr) || is.na(units_attr[[1L]])
    ) {
        ""
    } else {
        gsub("\\s+", " ", trimws(as.character(units_attr[[1L]])))
    }
    if (
        !nzchar(units_clean) ||
            units_clean %in%
                c(
                    "m**2 s**-2",
                    "m2 s-2",
                    "m2/s2",
                    "m^2 s^-2",
                    "m^2/s^2",
                    "m2 s^-2",
                    "J kg-1",
                    "J kg**-1",
                    "J/kg"
                )
    ) {
        geopotential_val <- raw_val
        elevation_val <- raw_val / REANALYSIS_STORE_GRAVITY
    } else if (
        tolower(units_clean) %in% c("m", "meter", "meters", "metre", "metres")
    ) {
        elevation_val <- raw_val
        geopotential_val <- raw_val * REANALYSIS_STORE_GRAVITY
    } else {
        cli::cli_abort(
            "Unsupported ERA5 geopotential units {.val {units_clean}}; expected geopotential (`m**2 s**-2`, `m2 s-2`, `m2/s2`) or elevation (`m`)."
        )
    }
    list(
        grid_lat = as.numeric(latitude[[yi]]),
        grid_lon = reanalysis__longitude(longitude[[xi]]),
        geopotential_m2_s2 = geopotential_val,
        elevation_m = elevation_val
    )
}
# }}}

# Resolve and cache static ERA5 geopotential elevation (m = z / 9.80665) once
# per (grid_lat, grid_lon) cell in reanalysis_geopotential.
# reanalysis_store__geopotential {{{
reanalysis_store__geopotential <- function(
    store,
    lat,
    lon,
    product = "single_levels",
    source = NULL,
    allow_network = TRUE,
    overwrite = FALSE,
    reporter = NULL
) {
    checkmate::assert_number(lat, lower = -90, upper = 90, finite = TRUE)
    checkmate::assert_number(lon, lower = -180, upper = 360, finite = TRUE)
    checkmate::assert_choice(product, c("single_levels", "land"))
    checkmate::assert_flag(allow_network)
    checkmate::assert_flag(overwrite)

    snapped <- reanalysis_store__snap_grid(lat, lon, product = product)
    snapped_key <- reanalysis_store__grid_key(
        snapped[["grid_lat"]],
        snapped[["grid_lon"]],
        product = product
    )

    if (!isTRUE(overwrite)) {
        cached <- reanalysis_store__with_db(
            store,
            read_only = TRUE,
            create = FALSE,
            lock = FALSE,
            fn = function(conn, root) {
                if (
                    is.null(conn) ||
                        !"reanalysis_geopotential" %in% ddb_list_tables(conn)
                ) {
                    return(data.table::data.table())
                }
                row <- data.table::as.data.table(store_catalog__read_where(
                    conn,
                    "reanalysis_geopotential",
                    list(grid_key = snapped_key)
                ))
                if (nrow(row)) {
                    return(row)
                }
                all_rows <- data.table::as.data.table(store_catalog__read_where(
                    conn,
                    "reanalysis_geopotential",
                    list(product = as.character(product))
                ))
                if (!nrow(all_rows)) {
                    return(all_rows)
                }
                res <- if (identical(product, "land")) 0.1 else 0.25
                d_lat <- abs(all_rows$grid_lat - lat)
                d_lon <- abs(
                    ((all_rows$grid_lon - reanalysis__longitude(lon) + 180) %%
                        360) -
                        180
                )
                near <- which(d_lat <= res / 2 + 1e-6 & d_lon <= res / 2 + 1e-6)
                if (!length(near)) {
                    return(all_rows[0L])
                }
                best <- near[[which.min(d_lat[near]^2 + d_lon[near]^2)]]
                all_rows[best]
            }
        )
        if (nrow(cached) == 1L && is.finite(cached$elevation_m[[1L]])) {
            return(list(
                grid_key = cached$grid_key[[1L]],
                grid_lat = as.numeric(cached$grid_lat[[1L]]),
                grid_lon = as.numeric(cached$grid_lon[[1L]]),
                geopotential_m2_s2 = as.numeric(cached$geopotential_m2_s2[[
                    1L
                ]]),
                elevation_m = as.numeric(cached$elevation_m[[1L]]),
                asset_sha256 = cached$asset_sha256[[1L]],
                elevation_source = "era5_geopotential",
                reused = TRUE
            ))
        }
    }

    if (!isTRUE(allow_network)) {
        cli::cli_abort(
            "Site elevation is missing and offline local mode does not contact CDS for ERA5 geopotential fallback; provide `metadata = list(elevation = ...)`."
        )
    }

    dataset_id <- era5__dataset_id(product, "cds")
    request <- list(
        variable = "geopotential",
        year = "2000",
        month = "01",
        day = "01",
        time = "00:00",
        area = reanalysis_store__cds_area(
            lat = lat,
            lon = lon,
            product = product,
            extraction_method = "nearest"
        ),
        data_format = "netcdf",
        download_format = "unarchived"
    )
    if (identical(product, "single_levels")) {
        request$product_type <- "reanalysis"
    }
    fetched <- reanalysis_store__fetch_raw_asset(
        store = store,
        dataset_id = dataset_id,
        request = request,
        product = product,
        access = "cds",
        variable_id = "geopotential",
        site_key = snapped_key,
        year_start = 2000L,
        year_end = 2000L,
        source = source,
        overwrite = overwrite,
        reporter = reporter
    )
    parsed <- reanalysis_store__read_geopotential_nc(fetched$path, lat, lon)
    actual_key <- reanalysis_store__grid_key(
        parsed$grid_lat,
        parsed$grid_lon,
        product = product
    )
    geo_row <- data.frame(
        grid_key = actual_key,
        product = as.character(product),
        grid_lat = parsed$grid_lat,
        grid_lon = parsed$grid_lon,
        geopotential_m2_s2 = parsed$geopotential_m2_s2,
        elevation_m = parsed$elevation_m,
        asset_sha256 = fetched$sha256,
        created_at = state__now_utc(),
        stringsAsFactors = FALSE
    )
    reanalysis_store__with_db(
        store,
        read_only = FALSE,
        create = TRUE,
        lock = TRUE,
        fn = function(conn, root) {
            store_catalog__replace_rows_tx(
                conn,
                list(
                    list(
                        table = "reanalysis_assets",
                        column = "asset_id",
                        keys = fetched$asset_row$asset_id,
                        rows = as.data.frame(fetched$asset_row)
                    ),
                    list(
                        table = "reanalysis_geopotential",
                        column = "grid_key",
                        keys = actual_key,
                        rows = geo_row
                    )
                )
            )
            invisible(TRUE)
        }
    )
    list(
        grid_key = actual_key,
        grid_lat = parsed$grid_lat,
        grid_lon = parsed$grid_lon,
        geopotential_m2_s2 = parsed$geopotential_m2_s2,
        elevation_m = parsed$elevation_m,
        asset_sha256 = fetched$sha256,
        elevation_source = "era5_geopotential",
        reused = FALSE
    )
}
# }}}

# Assemble the 10-variable EPW input bundle directly from normalized hourly UTC
# Parquet partitions in the unified reanalysis store.
# reanalysis_store__read_epw_bundle {{{
reanalysis_store__read_epw_bundle <- function(
    store,
    site,
    years,
    product = "single_levels",
    extraction_method = "nearest",
    access = NULL,
    dataset_id = NULL
) {
    n_vars <- length(REANALYSIS_STORE_DEFAULT_VARIABLES)
    series_list <- vector("list", n_vars)
    units <- stats::setNames(
        character(n_vars),
        REANALYSIS_STORE_DEFAULT_VARIABLES
    )
    asset_hashes <- stats::setNames(
        vector("list", n_vars),
        REANALYSIS_STORE_DEFAULT_VARIABLES
    )
    grid <- NULL
    grid_sources <- NULL
    resolved_access <- access
    table <- NULL

    for (i in seq_len(n_vars)) {
        v <- REANALYSIS_STORE_DEFAULT_VARIABLES[[i]]
        entry <- reanalysis_store__read_series(
            store = store,
            site_id = site@id,
            variable_id = v,
            years = years,
            product = product,
            extraction_method = extraction_method,
            lat = site@lat,
            lon = site@lon
        )
        entry_grid <- c(latitude = entry$grid_lat, longitude = entry$grid_lon)
        if (is.null(grid)) {
            grid <- entry_grid
        } else if (
            !reanalysis_store__coords_equal(
                grid[["latitude"]],
                grid[["longitude"]],
                entry_grid[["latitude"]],
                entry_grid[["longitude"]]
            )
        ) {
            cli::cli_abort(
                "ERA5 store variables use different extraction coordinates for {.val {site@id}}."
            )
        }
        if (is.null(resolved_access)) {
            resolved_access <- entry$access
        }
        if (is.null(table)) {
            table <- entry$data[, "utc_time", with = FALSE]
        } else if (
            !identical(
                as.numeric(table$utc_time),
                as.numeric(entry$data$utc_time)
            )
        ) {
            # Intersect only if padded boundary days differ slightly across
            # multi-year incremental acquisitions; annual calendar validation
            # still enforces every required local hour strictly.
            common_t <- intersect(
                as.numeric(table$utc_time),
                as.numeric(entry$data$utc_time)
            )
            if (!length(common_t)) {
                cli::cli_abort(
                    "ERA5 store variables share no common validity timestamps."
                )
            }
            keep_tbl <- collapse::fmatch(
                common_t,
                as.numeric(table$utc_time)
            )
            keep_ent <- collapse::fmatch(
                common_t,
                as.numeric(entry$data$utc_time)
            )
            table <- collapse::ss(table, keep_tbl, check = FALSE) |>
                data.table::copy() |>
                data.table::setDT()
            entry$data <- collapse::ss(entry$data, keep_ent, check = FALSE)
        }
        data.table::set(table, j = v, value = entry$data$value)
        units[[v]] <- entry$units
        asset_hashes[[v]] <- entry$asset_sha256
        if (is.null(grid_sources) && !is.null(entry$grid_sources)) {
            grid_sources <- entry$grid_sources
        }
        series_list[[i]] <- entry
    }

    list(
        data = table[],
        units = units,
        grid = list(
            latitude = unname(grid[["latitude"]]),
            longitude = unname(grid[["longitude"]])
        ),
        interval_seconds = 3600,
        provenance = list(
            source = "reanalysis_store",
            product = product,
            access = resolved_access,
            dataset_id = if (!is.null(dataset_id)) {
                dataset_id
            } else if (!is.null(resolved_access)) {
                era5__dataset_id(product, resolved_access)
            } else {
                NULL
            },
            spatial = list(
                method = extraction_method,
                nearest_convention = if (
                    identical(extraction_method, "nearest")
                ) {
                    "coordinate_wise"
                } else {
                    NULL
                },
                grid_role = if (identical(extraction_method, "nearest")) {
                    "source_point"
                } else {
                    "target_point"
                },
                sources = grid_sources,
                elevation_adjustment = FALSE,
                land_mask_filter = FALSE
            ),
            asset_sha256 = asset_hashes
        )
    )
}
# }}}

# Hydrate one CF adapter raw variable list from the unified reanalysis store
# with zero network calls when verified Parquet partitions already exist.
# reanalysis_store__read_cf_raw {{{
reanalysis_store__read_cf_raw <- function(
    store,
    site,
    source_variable,
    years,
    product = "single_levels",
    extraction_method = "nearest"
) {
    entry <- reanalysis_store__read_series(
        store = store,
        site_id = site@id,
        variable_id = source_variable,
        years = years,
        product = product,
        extraction_method = extraction_method,
        lat = site@lat,
        lon = site@lon
    )
    manifest <- era5__variable_manifest()
    era_var <- manifest[
        variable_id == source_variable & get(product) %in% TRUE,
        era_variable
    ][[1L]]
    list(
        data = entry$data,
        units = entry$units,
        variable = source_variable,
        path = entry$path,
        parquet_paths = entry$parquet_paths,
        asset_sha256 = if (isTRUE(entry$all_assets_hashed)) {
            sort(unique(tolower(state__chr_nonempty(entry$asset_sha256))))
        } else {
            character()
        },
        request_id = NA_character_,
        provider_variable = era_var,
        requested_years = sort(unique(as.integer(years))),
        from_store = TRUE
    )
}
# }}}

# vim: fdm=marker :
