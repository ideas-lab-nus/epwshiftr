#' @include cds-adapter.R source-reanalysis.R adapter-era-cf.R epw-file.R epw-physics.R
NULL

# Primitive ERA5 single-level fields: FDIR is horizontal direct radiation,
# never direct-normal radiation. ERA5-Land has a different accumulation contract.
ERA_EPW_VARIABLES <- c(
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

# Hash plain values rather than data.table pointers for cross-process reuse.
era_epw__hash <- function(value) {
    state__hash_object(value, version = 2L)
}

# Publish metadata only after its payload has been written successfully.
era_epw__json <- function(value, path) {
    state__write_json_atomic(
        value,
        path,
        auto_unbox = TRUE,
        pretty = TRUE,
        null = "null",
        digits = NA,
        allow_copy = FALSE,
        error_message = "Cannot publish reference-weather receipt {.path {path}}."
    )
}

# Accept explicit metadata without requiring a baseline weather file.
# Fractional standard offsets use the explicit local-hour alignment contract.
era_epw__site <- function(site) {
    if (!S7::S7_inherits(site, ShiftSite)) {
        cli::cli_abort("Each site must be constructed with {.fn shift_site}.")
    }
    metadata <- site@metadata
    timezone <- metadata$timezone
    elevation <- metadata$elevation
    checkmate::assert_number(timezone, lower = -12, upper = 14, finite = TRUE)
    checkmate::assert_number(
        elevation,
        lower = -500,
        upper = 9000,
        finite = TRUE
    )
    label <- shift_stage__coalesce(site@label, site@id)
    fields <- c(
        label,
        shift_stage__coalesce(metadata$state, ""),
        shift_stage__coalesce(metadata$country, "")
    )
    if (anyNA(fields) || any(grepl("[,\r\n]", fields))) {
        cli::cli_abort(
            "Site labels, state and country must not contain commas or line breaks."
        )
    }
    list(
        id = site@id,
        label = label,
        latitude = site@lat,
        longitude = reanalysis__longitude(site@lon),
        timezone = timezone,
        elevation = elevation,
        state = fields[[2L]],
        country = fields[[3L]]
    )
}

# Select native ERA5 points before temporal or psychrometric transformations.
# Keep the existing coordinate-wise nearest convention; interpolated methods
# share the GCM weight implementation but require a complete local cell.
era_epw__grid_sources <- function(latitude, longitude, site, method) {
    checkmate::assert_choice(method, c("nearest", "idw", "bilinear", "mean"))
    if (method == "nearest") {
        yi <- which.min(abs(latitude - site@lat))
        xi <- which.min(abs(((longitude - site@lon + 180) %% 360) - 180))
        sources <- spatial__region_grid_sources(
            method,
            latitude[yi],
            longitude[xi],
            site@lat,
            site@lon
        )
        data.table::set(sources, j = "ind_lat", value = yi)
        data.table::set(sources, j = "ind_lon", value = xi)
        return(sources)
    }
    if (anyDuplicated(latitude) || anyDuplicated((longitude + 180) %% 360)) {
        cli::cli_abort("Interpolated ERA5 axes must have unique coordinates.")
    }
    # This bounded adapter accepts the regular 0.25-degree ERA5 product.
    # Check a real enclosing cell even for IDW, preventing a partial point
    # download from being silently advertised as a four-point extraction.
    cell <- spatial__region_grid_sources(
        "bilinear",
        latitude,
        longitude,
        site@lat,
        site@lon,
        cyclic = FALSE
    )
    lat_span <- diff(range(cell$grid_lat))
    lon_span <- diff(range((cell$grid_lon - site@lon + 180) %% 360 - 180))
    if (abs(lat_span - 0.25) > 1e-8 || abs(lon_span - 0.25) > 1e-8) {
        cli::cli_abort(
            "Interpolated ERA5 input must enclose the site with a complete 0.25-degree cell."
        )
    }
    spatial__region_grid_sources(
        method,
        latitude,
        longitude,
        site@lat,
        site@lon,
        cyclic = FALSE
    )
}

# Read at most four rectilinear points without loading the spatial weather
# array. Extra ensemble/forecast dimensions are never silently combined.
era_epw__read_field <- function(handle, variable, site, method = "nearest") {
    names <- era__netcdf_variables(handle)
    aliases <- era5__variable_manifest()[variable_id == variable]$aliases[[1L]]
    found <- intersect(aliases, names)
    if (length(found) != 1L) {
        cli::cli_abort("Expected exactly one ERA5 field for {.val {variable}}.")
    }
    time <- era__netcdf_time(handle, names)
    calendar <- as.character(era__netcdf_attribute(
        handle,
        time$name,
        "calendar",
        "standard"
    ))
    if (!calendar %in% c("standard", "gregorian", "proleptic_gregorian")) {
        cli::cli_abort("ERA5 reference EPW requires a Gregorian calendar.")
    }
    lat_name <- intersect(c("latitude", "lat"), names)
    lon_name <- intersect(c("longitude", "lon"), names)
    if (length(lat_name) != 1L || length(lon_name) != 1L) {
        cli::cli_abort(
            "ERA5 files must declare latitude and longitude coordinates."
        )
    }
    latitude <- era__netcdf_coordinate(handle, lat_name)
    longitude <- reanalysis__longitude(era__netcdf_coordinate(handle, lon_name))
    if (any(!is.finite(c(latitude, longitude)))) {
        cli::cli_abort("Non-finite ERA5 grid coordinates.")
    }
    sources <- era_epw__grid_sources(latitude, longitude, site, method)
    info <- RNetCDF::var.inq.nc(handle, found)
    dims <- lapply(info$dimids, function(id) RNetCDF::dim.inq.nc(handle, id))
    dn <- vapply(dims, "[[", character(1L), "name")
    counts <- vapply(dims, function(x) as.integer(x$length), integer(1L))
    starts <- rep(1L, length(dn))
    # RNetCDF represents a scalar's dimids with NA, not integer(0).
    # Use ndims to distinguish a scalar coordinate from an unresolved axis.
    dimensions <- function(name) {
        info <- RNetCDF::var.inq.nc(handle, name)
        if (info$ndims == 0L) integer() else info$dimids
    }
    time_dims <- dimensions(time$name)
    lat_dims <- dimensions(lat_name)
    lon_dims <- dimensions(lon_name)
    if (
        length(time_dims) != 1L ||
            length(lat_dims) > 1L ||
            length(lon_dims) > 1L ||
            (length(lat_dims) &&
                length(lon_dims) &&
                identical(lat_dims, lon_dims))
    ) {
        cli::cli_abort(
            "Only rectilinear ERA5 grids or scalar point coordinates are supported."
        )
    }
    ti <- match(time_dims, info$dimids)
    if (is.na(ti)) {
        cli::cli_abort("ERA5 field lacks its validity-time dimension.")
    }
    for (index in seq_along(dn)) {
        dimid <- info$dimids[[index]]
        if (dimid %in% lat_dims) {
            counts[[index]] <- 1L
        } else if (dimid %in% lon_dims) {
            counts[[index]] <- 1L
        } else if (index != ti && counts[[index]] != 1L) {
            cli::cli_abort(
                "Ambiguous ERA5 dimension {.val {dn[[index]]}}; select one version/member first."
            )
        }
    }
    values <- numeric(length(time$value))
    # Bounded external I/O: each selected point is read once, including
    # zero-weight points. Missing values are not silently reweighted away.
    for (i in seq_len(nrow(sources))) {
        starts[info$dimids %in% lat_dims] <- sources$ind_lat[[i]]
        starts[info$dimids %in% lon_dims] <- sources$ind_lon[[i]]
        point <- as.numeric(RNetCDF::var.get.nc(
            handle,
            found,
            start = starts,
            count = counts,
            unpack = TRUE
        ))
        if (length(point) != length(time$value)) {
            cli::cli_abort(
                "ERA5 values and validity-time coordinate differ in length."
            )
        }
        values <- values + point * sources$weight[[i]]
    }
    list(
        data = data.table::data.table(utc_time = time$value, value = values),
        units = as.character(era__netcdf_attribute(handle, found, "units", "")),
        grid = if (method == "nearest") {
            c(
                latitude = sources$grid_lat[[1L]],
                longitude = sources$grid_lon[[1L]]
            )
        } else {
            c(latitude = site@lat, longitude = reanalysis__longitude(site@lon))
        },
        grid_sources = sources
    )
}

# Assemble split files after checking native units, grid identity and exact
# validity-time alignment. Overlapping records must not be deduplicated away.
era_epw__read_files <- function(paths, site, method = "nearest") {
    checkmate::assert_character(
        paths,
        min.len = 1L,
        any.missing = FALSE,
        unique = TRUE
    )
    paths <- normalizePath(path.expand(paths), winslash = "/", mustWork = TRUE)
    entries <- stats::setNames(
        vector("list", length(ERA_EPW_VARIABLES)),
        ERA_EPW_VARIABLES
    )
    # Preallocate one slot per source file; each read remains spatially bounded.
    entries <- lapply(entries, function(x) vector("list", length(paths)))
    for (path_index in seq_along(paths)) {
        path <- paths[[path_index]]
        handle <- RNetCDF::open.nc(path)
        fields <- tryCatch(
            {
                variables <- era__netcdf_variables(handle)
                selected <- ERA_EPW_VARIABLES[vapply(
                    ERA_EPW_VARIABLES,
                    function(v) {
                        any(
                            era5__variable_manifest()[
                                variable_id == v
                            ]$aliases[[1L]] %in%
                                variables
                        )
                    },
                    logical(1L)
                )]
                stats::setNames(
                    lapply(selected, function(v) {
                        era_epw__read_field(handle, v, site, method)
                    }),
                    selected
                )
            },
            finally = RNetCDF::close.nc(handle)
        )
        for (v in names(fields)) {
            entries[[v]][[path_index]] <- fields[[v]]
        }
    }
    entries <- lapply(entries, function(x) Filter(Negate(is.null), x))
    absent <- names(entries)[!lengths(entries)]
    if (length(absent)) {
        cli::cli_abort("Missing ERA5 field(s): {.val {absent}}.")
    }
    units <- stats::setNames(character(length(entries)), names(entries))
    grid <- NULL
    grid_sources <- NULL
    table <- NULL
    for (v in names(entries)) {
        pieces <- entries[[v]]
        declared <- unique(vapply(pieces, "[[", character(1L), "units"))
        grids <- lapply(pieces, "[[", "grid")
        # Axis storage order may differ across files. Physical coordinates,
        # roles and weights must agree, independent of NetCDF array indices.
        source_sets <- lapply(pieces, function(piece) {
            as.data.frame(piece$grid_sources[,
                c(
                    "role",
                    "grid_lat",
                    "grid_lon",
                    "grid_dist_km",
                    "weight"
                ),
                with = FALSE
            ])
        })
        if (is.null(grid_sources)) {
            grid_sources <- source_sets[[1L]]
        }
        if (!all(vapply(source_sets, identical, logical(1L), grid_sources))) {
            cli::cli_abort(
                "ERA5 files or variables use different source points or weights."
            )
        }
        if (
            length(declared) != 1L ||
                !all(vapply(grids, identical, logical(1L), grids[[1L]]))
        ) {
            cli::cli_abort(
                "Split ERA5 files change units or grid for {.val {v}}."
            )
        }
        if (is.null(grid)) {
            grid <- grids[[1L]]
        }
        if (!identical(grid, grids[[1L]])) {
            cli::cli_abort(
                "ERA5 variables use different extraction coordinates."
            )
        }
        values <- data.table::rbindlist(lapply(pieces, "[[", "data"))
        data.table::setorder(values, utc_time)
        if (anyDuplicated(values$utc_time)) {
            cli::cli_abort("Duplicate ERA5 validity times for {.val {v}}.")
        }
        if (is.null(table)) {
            table <- values[, "utc_time", with = FALSE]
        }
        if (
            !identical(as.numeric(table$utc_time), as.numeric(values$utc_time))
        ) {
            cli::cli_abort(
                "ERA5 variables do not share the same validity-time axis."
            )
        }
        data.table::set(table, j = v, value = values$value)
        units[[v]] <- declared
    }
    list(
        data = table,
        units = units,
        grid = as.list(grid),
        interval_seconds = 3600,
        provenance = list(
            spatial = list(
                method = method,
                nearest_convention = if (method == "nearest") {
                    "coordinate_wise"
                } else {
                    NULL
                },
                grid_role = if (method == "nearest") {
                    "source_point"
                } else {
                    "target_point"
                },
                sources = grid_sources,
                elevation_adjustment = FALSE,
                land_mask_filter = FALSE
            ),
            files = as.data.frame(data.table::data.table(
                path = paths,
                sha256 = vapply(paths, checksum_file, character(1L))
            ))
        )
    )
}

# Convert an explicit native-unit bundle without changing caller-owned data.
# Instantaneous fields remain at valid time; accumulations cover its prior hour.
era_epw__normalize <- function(bundle) {
    if (
        !is.list(bundle) ||
            is.null(bundle$data) ||
            is.null(bundle$units) ||
            !identical(as.numeric(bundle$interval_seconds), 3600)
    ) {
        cli::cli_abort(
            "Local ERA5 data requires data, units, grid and interval_seconds = 3600."
        )
    }
    checkmate::assert_data_frame(bundle$data, min.rows = 1L)
    checkmate::assert_character(
        bundle$units,
        any.missing = FALSE,
        min.len = 10L
    )
    if (is.null(names(bundle$units)) || anyDuplicated(names(bundle$units))) {
        cli::cli_abort("ERA5 units require unique field names.")
    }
    required <- c("utc_time", ERA_EPW_VARIABLES)
    if (
        !all(required %in% names(bundle$data)) ||
            !all(ERA_EPW_VARIABLES %in% names(bundle$units))
    ) {
        cli::cli_abort(
            "Local ERA5 data is missing required fields or unit declarations."
        )
    }
    data <- collapse::get_vars(bundle$data, required) |>
        data.table::copy() |>
        data.table::as.data.table()
    if (!inherits(data$utc_time, "POSIXct") || anyNA(data$utc_time)) {
        cli::cli_abort(
            "ERA5 validity times must be unique ordered UTC whole hours."
        )
    }
    utc_sec <- as.numeric(data$utc_time)
    if (
        collapse::any_duplicated(utc_sec) ||
            is.unsorted(utc_sec) ||
            any(utc_sec %% 3600 != 0)
    ) {
        cli::cli_abort(
            "ERA5 validity times must be unique ordered UTC whole hours."
        )
    }
    # Gaps outside the requested years are allowed. Each annual conversion
    # checks every required hour, including hours omitted by leap-day policy.
    data.table::set(
        data,
        j = "utc_time",
        value = as.POSIXct(
            utc_sec,
            origin = "1970-01-01",
            tz = "UTC"
        )
    )
    # Retain the actual input representation, not just its converted values:
    # changing units or the preprocessing provenance invalidates reuse.
    native <- as.list(data)
    native$utc_time <- utc_sec
    provenance <- if (is.null(bundle$provenance)) {
        NULL
    } else {
        jsonlite::fromJSON(
            jsonlite::toJSON(
                bundle$provenance,
                auto_unbox = TRUE,
                null = "null",
                digits = NA
            ),
            simplifyVector = FALSE
        )
    }
    grid <- bundle$grid
    checkmate::assert_number(
        grid$latitude,
        lower = -90,
        upper = 90,
        finite = TRUE
    )
    checkmate::assert_number(
        grid$longitude,
        lower = -180,
        upper = 360,
        finite = TRUE
    )
    grid$longitude <- reanalysis__longitude(grid$longitude)
    era_epw_targets <- c(
        tas = "K",
        tdps = "K",
        ps = "Pa",
        uas = "m s-1",
        vas = "m s-1",
        rsds = "W m-2",
        fdir = "W m-2",
        rlds = "W m-2",
        clt = "1",
        pr = "mm"
    )
    step_seconds <- as.numeric(bundle$interval_seconds)
    for (v in ERA_EPW_VARIABLES) {
        if (!is.numeric(data[[v]])) {
            cli::cli_abort("ERA5 {.val {v}} must be numeric.")
        }
        allowed_from <- if (identical(v, "pr")) {
            c("m", "mm", "kg m-2")
        } else {
            NULL
        }
        res <- physical_units__convert_variable_checked(
            value = data[[v]],
            units = bundle$units[[v]],
            variable = v,
            to = era_epw_targets[[v]],
            step_seconds = step_seconds,
            allowed_from = allowed_from
        )
        if (!isTRUE(res$ok)) {
            if (identical(v, "pr")) {
                cli::cli_abort(
                    "Precipitation must be a preceding-hour depth in m or mm."
                )
            }
            cli::cli_abort("{res$message}")
        }
        data.table::set(data, j = v, value = res$value)
    }
    plain <- as.list(data)
    plain$utc_time <- utc_sec
    list(
        data = data,
        grid = grid,
        provenance = provenance,
        native_units = as.list(bundle$units),
        sha256 = era_epw__hash(list(
            native_data = native,
            native_units = bundle$units,
            data = plain,
            grid = grid,
            interval_seconds = 3600,
            provenance = provenance
        ))
    )
}

# Split CDS requests by month and step type, including the boundary days needed
# for UTC-to-local conversion. No annual Cartesian request crosses item limits.
era_epw__requests <- function(source, site) {
    base <- era5__request(source, "tas", site, "cds")
    dates <- sort(unique(do.call(
        c,
        lapply(source@years, function(year) {
            seq(
                as.Date(sprintf("%d-01-01", year)) - 1L,
                as.Date(sprintf("%d-01-01", year + 1L)),
                by = "day"
            )
        })
    )))
    months <- split(dates, format(dates, "%Y-%m"))
    groups <- list(
        instant = c("tas", "tdps", "ps", "uas", "vas", "clt"),
        accumulated = c("rsds", "fdir", "rlds", "pr")
    )
    manifest <- era5__variable_manifest()
    result <- stats::setNames(
        vector("list", length(months) * length(groups)),
        as.vector(t(outer(names(months), names(groups), paste, sep = "-")))
    )
    for (month in names(months)) {
        for (group in names(groups)) {
            request <- base
            attr(request, "requested_years") <- NULL
            request$year <- substr(month, 1L, 4L)
            request$month <- substr(month, 6L, 7L)
            request$day <- format(months[[month]], "%d")
            request$variable <- manifest[
                match(groups[[group]], variable_id),
                era_variable
            ]
            result[[paste(month, group, sep = "-")]] <- request
        }
    }
    result
}

# Resume the same provider locator after a timeout or interrupted download.
# An ambiguous POST cannot be retried blindly without its remote identity.
era_epw__retrieve <- function(request, source, directory) {
    dir.create(directory, recursive = TRUE, showWarnings = FALSE)
    target <- file.path(directory, "source.nc")
    receipt_path <- file.path(directory, "receipt.json")
    receipt <- if (file.exists(receipt_path)) {
        jsonlite::read_json(receipt_path, simplifyVector = TRUE)
    } else {
        NULL
    }
    identity <- era_epw__hash(list(
        dataset = era5__dataset_id("single_levels", "cds"),
        request = request
    ))
    if (!is.null(receipt) && !identical(receipt$input_sha256, identity)) {
        cli::cli_abort("CDS request receipt does not match its input.")
    }
    if (
        !is.null(receipt) &&
            identical(receipt$status, "downloaded") &&
            file.exists(target) &&
            identical(checksum_file(target), receipt$output_sha256)
    ) {
        return(target)
    }
    if (
        !is.null(receipt) &&
            is.null(receipt$job) &&
            !identical(receipt$status, "failed")
    ) {
        cli::cli_abort(
            "CDS submission needs review; no remote locator was recorded. Receipt: {.path {receipt_path}}."
        )
    }
    # Keep interrupted request receipts and corrupt cache bytes as evidence
    # before resuming their original provider locator.
    history <- file.path(directory, "attempts")
    dir.create(history, showWarnings = FALSE)
    attempt <- file.path(
        history,
        sprintf(
            "attempt-%03d",
            length(list.dirs(history, recursive = FALSE)) + 1L
        )
    )
    if (!dir.create(attempt)) {
        cli::cli_abort("Cannot record CDS retrieval attempt.")
    }
    if (file.exists(receipt_path)) {
        file.copy(receipt_path, file.path(attempt, "previous-receipt.json"))
    }
    if (file.exists(target)) {
        file.copy(target, file.path(attempt, "previous-source.nc"))
    }
    on.exit(
        {
            if (file.exists(receipt_path)) {
                file.copy(
                    receipt_path,
                    file.path(attempt, "receipt.json"),
                    overwrite = TRUE
                )
            }
        },
        add = TRUE
    )
    config <- cds__config()
    if (
        is.null(receipt) ||
            (identical(receipt$status, "failed") && is.null(receipt$job))
    ) {
        receipt <- list(
            input_sha256 = identity,
            request = request,
            status = "submitting",
            started_at = format(state__now_utc(), tz = "UTC", usetz = TRUE)
        )
        era_epw__json(receipt, receipt_path)
        receipt$job <- tryCatch(
            cds__submit(
                era5__dataset_id("single_levels", "cds"),
                request,
                config
            ),
            error = function(error) {
                if (
                    inherits(error, "epwshiftr_cds_license_error") ||
                        inherits(error, "epwshiftr_cds_auth_error") ||
                        (inherits(error, "epwshiftr_cds_request_error") &&
                            !is.null(error$status_code) &&
                            as.integer(error$status_code) %in%
                                c(400L, 401L, 403L, 404L, 422L))
                ) {
                    receipt$status <- "failed"
                    receipt$error <- cds__redact(
                        conditionMessage(error),
                        config$key
                    )
                    era_epw__json(receipt, receipt_path)
                }
                stop(error)
            }
        )
        receipt$status <- "submitted"
        era_epw__json(receipt, receipt_path)
    }
    tryCatch(
        {
            completed <- cds__wait(
                receipt$job,
                config,
                timeout = state__coalesce(source@options$timeout, 86400),
                poll_interval = state__coalesce(
                    source@options$poll_interval,
                    5
                )
            )
            receipt$job <- completed[c(
                "dataset_id",
                "request_id",
                "monitor_url",
                "status"
            )]
            receipt$status <- "successful"
            era_epw__json(receipt, receipt_path)
            cds__download(cds__result(completed, config), target, config)
            receipt$status <- "downloaded"
            receipt$output_sha256 <- checksum_file(target)
            era_epw__json(receipt, receipt_path)
            target
        },
        error = function(error) {
            receipt$status <- "retrieval_error"
            receipt$error <- cds__redact(conditionMessage(error), config$key)
            era_epw__json(receipt, receipt_path)
            stop(error)
        }
    )
}

# Use the existing CDS transport with separate reference-weather receipts.
# Explicit local inputs never read credentials or submit a provider request.
era_epw__download <- function(source, site, directory) {
    if (identical(source@access, "arco")) {
        cli::cli_abort(
            "The configured CDS point time-series API lacks required FDIR/cloud fields; use access = 'cds' or provide local data."
        )
    }
    requests <- era_epw__requests(source, site)
    vapply(
        requests,
        function(request) {
            era_epw__retrieve(
                request,
                source,
                file.path(directory, era_epw__hash(request))
            )
        },
        character(1L),
        USE.NAMES = FALSE
    )
}

# Generate an explicit local calendar before selecting source records. ERA5
# instantaneous values are at hour end; accumulations cover the preceding hour.
era_epw__calendar <- function(year, timezone, leap_day) {
    start <- as.POSIXct(sprintf("%d-01-01", year), tz = "UTC")
    end <- as.POSIXct(sprintf("%d-01-01", year + 1L), tz = "UTC")
    local <- seq(start, end - 3600, by = 3600)
    fields <- as.POSIXlt(local, tz = "UTC")
    data.table::data.table(
        year = year,
        month = fields$mon + 1L,
        day = fields$mday,
        hour = fields$hour + 1L,
        minute = 60L,
        utc_time = local + 3600 - timezone * 3600,
        retained = leap_day == "keep" | !(fields$mon == 1L & fields$mday == 29L)
    )
}

# IFS liquid-water saturation pressure (CY41R2, Part IV, equation 7.5).
# ERA5 dew point uses this convention even below freezing.
era_epw__water_pressure <- function(kelvin) {
    611.21 * exp(17.502 * (kelvin - 273.16) / (kelvin - 32.19))
}

# Record every EPW field's source, including missing fields. The source ERA5
# grid and the target site's solar geometry remain separate in the receipt.
era_epw__fields <- function(precipitation) {
    origins <- c(
        year = "local standard calendar",
        month = "local standard calendar",
        day = "local standard calendar",
        hour = "hour ending 1..24",
        minute = "60",
        data_source = "ERA5 reanalysis; see field provenance",
        dry_bulb_temperature = "tas: K to degC",
        dew_point_temperature = "tdps: liquid-water dew point, native or reconstructed after UTC alignment; K to degC",
        relative_humidity = "100 * IFS water saturation(tdps) / saturation(tas)",
        atmospheric_pressure = "ps: surface pressure in Pa",
        extraterrestrial_horizontal_radiation = "shared solar interval geometry",
        extraterrestrial_direct_normal_radiation = "shared solar interval geometry",
        horizontal_infrared_radiation_intensity_from_sky = "rlds: preceding-hour energy",
        global_horizontal_radiation = "rsds: preceding-hour energy",
        direct_normal_radiation = "fdir / hourly effective solar projection",
        diffuse_horizontal_radiation = "rsds - fdir over the same hour",
        wind_speed = "sqrt(uas^2 + vas^2)",
        wind_direction = "atan2(-uas, -vas): meteorological direction from north",
        total_sky_cover = "clt: fraction rounded to nearest tenth"
    )
    if (precipitation == "total_water_equivalent") {
        origins <- c(
            origins,
            liquid_precip_depth = "pr: total water equivalent; precipitation phase unresolved",
            liquid_precip_rate = "1 hour accumulation interval"
        )
    }
    data.table::data.table(
        field = EPW_FILE_COLUMNS,
        source = data.table::fifelse(
            EPW_FILE_COLUMNS %in% names(origins),
            origins[EPW_FILE_COLUMNS],
            "missing: no ERA5 field supplied"
        ),
        unit = vapply(EPW_FILE_COLUMNS, epw_file_unit, character(1L))
    )
}

# Validate both contributing native hours and resampled local states. Invalid
# endpoints must not be hidden by averaging; no humidity/radiation repair occurs.
era_epw__validate_hours <- function(all) {
    if (any(!is.finite(as.matrix(all[, ERA_EPW_VARIABLES, with = FALSE])))) {
        cli::cli_abort("Required ERA5 hours contain non-finite weather values.")
    }
    if (
        any(all$tdps > all$tas) ||
            any(all$clt < 0 | all$clt > 1) ||
            any(all$pr < 0) ||
            any(all$ps <= 0) ||
            any(era_epw__water_pressure(all$tdps) >= all$ps) ||
            any(
                all$rsds < 0 | all$fdir < 0 | all$rlds < 0 | all$fdir > all$rsds
            )
    ) {
        cli::cli_abort(
            "ERA5 physical inconsistency: check dew point, cloud, precipitation, pressure and radiation."
        )
    }
    invisible(TRUE)
}

# Align hourly endpoints to a fixed local offset. For a fractional endpoint,
# instantaneous states interpolate linearly (humidity in vapour-pressure space).
# One-hour accumulated quantities use the same weights as exact interval overlap.
era_epw__align_local <- function(data, calendar) {
    time <- as.numeric(calendar$utc_time)
    lower <- floor(time / 3600) * 3600
    weight <- (time - lower) / 3600
    has_fractional <- any(weight != 0)
    upper <- if (has_fractional) {
        lower + data.table::fifelse(weight == 0, 0, 3600)
    } else {
        lower
    }
    utc_sec <- as.numeric(data$utc_time)
    i <- collapse::fmatch(lower, utc_sec)
    j <- if (has_fractional) collapse::fmatch(upper, utc_sec) else i
    if (anyNA(i) || (has_fractional && anyNA(j))) {
        missing <- is.na(i) | is.na(j)
        cli::cli_abort(
            "Missing {sum(missing)} required UTC hour(s) for local calendar."
        )
    }
    val_idx <- if (has_fractional) {
        collapse::funique(c(i, j))
    } else {
        collapse::funique(i)
    }
    era_epw__validate_hours(collapse::ss(data, val_idx, check = FALSE))
    aligned <- collapse::ss(data, i, check = FALSE) |>
        data.table::copy() |>
        data.table::setDT()
    if (has_fractional) {
        w1 <- 1 - weight
        interpolate <- function(value) {
            collapse::ss(value, i, check = FALSE) *
                w1 +
                collapse::ss(value, j, check = FALSE) * weight
        }
        for (variable in setdiff(ERA_EPW_VARIABLES, "tdps")) {
            data.table::set(
                aligned,
                j = variable,
                value = interpolate(data[[variable]])
            )
        }
        vapour <- interpolate(era_epw__water_pressure(data$tdps))
        q <- log(vapour / 611.21)
        dewpoint <- (17.502 * 273.16 - q * 32.19) / (17.502 - q)
        # Exact saturation states retain Td=T; this removes inversion roundoff
        # only when the primary vapour pressure equals saturation exactly.
        saturated <- collapse::whichv(
            vapour == era_epw__water_pressure(aligned$tas),
            TRUE
        )
        dewpoint[saturated] <- aligned$tas[saturated]
        data.table::set(aligned, j = "tdps", value = dewpoint)
    }
    data.table::set(aligned, j = "utc_time", value = calendar$utc_time)
    era_epw__validate_hours(aligned)
    alignment <- data.table::data.table(
        local_year = calendar$year,
        local_month = calendar$month,
        local_day = calendar$day,
        local_hour = calendar$hour,
        utc_time = calendar$utc_time,
        source_utc_lower = as.POSIXct(lower, origin = "1970-01-01", tz = "UTC"),
        source_utc_upper = as.POSIXct(upper, origin = "1970-01-01", tz = "UTC"),
        upper_weight = weight,
        retained = calendar$retained
    )
    list(data = aligned, alignment = alignment)
}

# Check the complete requested calendar, including leap hours that may later
# be omitted. Do not repair negative radiation, supersaturation or missing data.
era_epw__annual <- function(input, site, year, leap_day, precipitation) {
    calendar <- era_epw__calendar(year, site$timezone, leap_day)
    aligned <- era_epw__align_local(input$data, calendar)
    all <- aligned$data
    keep_idx <- collapse::whichv(calendar$retained, TRUE)
    omit_idx <- collapse::whichv(calendar$retained, FALSE)
    omitted <- collapse::ss(all, omit_idx, check = FALSE) |>
        data.table::copy() |>
        data.table::setDT()
    data <- collapse::ss(all, keep_idx, check = FALSE)
    weather <- collapse::ss(
        calendar,
        keep_idx,
        c("year", "month", "day", "hour", "minute"),
        check = FALSE
    ) |>
        data.table::copy() |>
        data.table::setDT()
    for (field in setdiff(EPW_FILE_COLUMNS, names(weather))) {
        spec <- EPW_FILE_FIELD_SPECS[[field]]
        missing_value <- if (field == "data_source") {
            "?9"
        } else if (field == "present_weather_codes") {
            "999999999"
        } else {
            spec$missing_value
        }
        data.table::set(weather, j = field, value = missing_value)
    }
    data.table::set(
        weather,
        j = "dry_bulb_temperature",
        value = data$tas - 273.15
    )
    data.table::set(
        weather,
        j = "dew_point_temperature",
        value = data$tdps - 273.15
    )
    vapour <- era_epw__water_pressure(data$tdps)
    humidity <- 100 * vapour / era_epw__water_pressure(data$tas)
    data.table::set(weather, j = "relative_humidity", value = humidity)
    data.table::set(weather, j = "atmospheric_pressure", value = data$ps)

    # Integrate the same hour used by ERA5. FDIR is horizontal direct energy.
    # There is no fallback partition or redistribution of beam into diffuse.
    geometry <- solar__epw_interval_geometry(
        weather,
        site$latitude,
        site$longitude,
        site$timezone
    )
    projection <- geometry$effective_solar_projection
    if (any(projection <= 0 & data$fdir > 0)) {
        cli::cli_abort(
            "Positive direct-horizontal radiation in an hour without solar projection."
        )
    }
    dni <- numeric(nrow(data))
    daylight <- projection > 0
    dni[daylight] <- data$fdir[daylight] / projection[daylight]
    if (any(dni > geometry$extraterrestrial_direct_normal_radiation + 1e-6)) {
        cli::cli_abort(
            "Derived DNI exceeds the extraterrestrial interval limit."
        )
    }
    data.table::set(
        weather,
        j = "extraterrestrial_horizontal_radiation",
        value = geometry$extraterrestrial_horizontal_radiation
    )
    data.table::set(
        weather,
        j = "extraterrestrial_direct_normal_radiation",
        value = geometry$extraterrestrial_direct_normal_radiation
    )
    data.table::set(
        weather,
        j = "horizontal_infrared_radiation_intensity_from_sky",
        value = data$rlds
    )
    data.table::set(
        weather,
        j = "global_horizontal_radiation",
        value = data$rsds
    )
    data.table::set(
        weather,
        j = "diffuse_horizontal_radiation",
        value = data$rsds - data$fdir
    )
    data.table::set(weather, j = "direct_normal_radiation", value = dni)
    wind <- epwphys__wind_from_components(data$uas, data$vas)
    data.table::set(weather, j = "wind_speed", value = wind$speed)
    data.table::set(weather, j = "wind_direction", value = wind$direction)
    data.table::set(
        weather,
        j = "total_sky_cover",
        value = as.integer(round(data$clt * 10))
    )
    if (precipitation == "total_water_equivalent") {
        data.table::set(weather, j = "liquid_precip_depth", value = data$pr)
        data.table::set(weather, j = "liquid_precip_rate", value = 1)
    }
    fields <- era_epw__fields(precipitation)
    populated <- fields$field[!startsWith(fields$source, "missing")]
    for (field in intersect(populated, names(EPW_FILE_FIELD_SPECS))) {
        value <- weather[[field]]
        spec <- EPW_FILE_FIELD_SPECS[[field]]
        if (
            any(
                !is.finite(value) |
                    value < spec$minimum |
                    value > spec$maximum |
                    value == spec$missing_value
            )
        ) {
            cli::cli_abort(
                "Derived EPW field {.val {field}} violates its documented range."
            )
        }
    }
    # EnergyPlus uses a different below-freezing saturation relation when it
    # interprets RH. Quantify this difference; do not silently clip/rewrite Td.
    engine_vapour <- humidity /
        100 *
        exp(epwphys__psychro_ln_pws(data$tas - 273.15))
    if (any(vapour >= data$ps | engine_vapour >= data$ps)) {
        cli::cli_abort("Vapour pressure must remain below surface pressure.")
    }
    diagnostics <- data.table::data.table(
        utc_time = data$utc_time,
        source_vapour_pressure_Pa = vapour,
        epw_rh_percent = humidity,
        energyplus_vapour_pressure_Pa = engine_vapour,
        # IFS CY41R2 chapter 12 defines Rd = 287.0597 and Rv = 461.5250.
        # Use their ratio for the ERA5 reference; do not silently substitute
        # the ASHRAE constant or EnergyPlus's legacy ratio used below.
        source_humidity_ratio_kg_kg = (287.0597 / 461.5250) *
            vapour /
            (data$ps - vapour),
        # EnergyPlus 9.6 PsyWFnTdbRhPb uses its legacy molecular ratio,
        # denominator guard and minimum humidity ratio. This is diagnostic
        # only: none of these guards modifies the ERA5 data or EPW humidity.
        energyplus_humidity_ratio_kg_kg = pmax(
            1e-5,
            0.62198 * engine_vapour / pmax(data$ps - engine_vapour, 1000)
        ),
        source_precipitation_water_equivalent_mm = data$pr
    )
    data.table::setcolorder(weather, EPW_FILE_COLUMNS)
    list(
        weather = weather[],
        diagnostics = diagnostics,
        omitted = omitted,
        fields = era_epw__fields(precipitation),
        alignment = aligned$alignment
    )
}

# Write a complete new EPW with explicit missing sentinels, then read it through
# the shared EPW parser before publishing. No historical template is copied.
era_epw__write <- function(annual, site, year, leap_day, start_day, path) {
    days <- c(
        "Sunday",
        "Monday",
        "Tuesday",
        "Wednesday",
        "Thursday",
        "Friday",
        "Saturday"
    )
    weekday <- if (start_day == "calendar") {
        days[[as.POSIXlt(sprintf("%d-01-01", year), tz = "UTC")$wday + 1L]]
    } else {
        start_day
    }
    header <- c(
        paste(
            c(
                "LOCATION",
                site$label,
                site$state,
                site$country,
                "ERA5",
                "0",
                site$latitude,
                site$longitude,
                site$timezone,
                site$elevation
            ),
            collapse = ","
        ),
        "DESIGN CONDITIONS,0",
        "TYPICAL/EXTREME PERIODS,0",
        "GROUND TEMPERATURES,0",
        paste0(
            "HOLIDAYS/DAYLIGHT SAVINGS,",
            if (leap_day == "keep") "Yes" else "No",
            ",0,0,0"
        ),
        "COMMENTS 1,ERA5 reanalysis annual weather; see accompanying provenance and diagnostics",
        "COMMENTS 2,Water-based RH; low-temperature EnergyPlus humidity interpretation differs; no DST",
        paste("DATA PERIODS,1,1,Data", weekday, "1/1", "12/31", sep = ",")
    )
    temporary <- tempfile("weather-", tmpdir = dirname(path), fileext = ".epw")
    on.exit(unlink(temporary), add = TRUE)
    writeLines(header, temporary, useBytes = TRUE)
    data.table::fwrite(
        annual$weather,
        temporary,
        append = TRUE,
        col.names = FALSE,
        quote = FALSE,
        na = ""
    )
    recovered <- EpwFile$new(temporary)$data()[, EPW_FILE_COLUMNS, with = FALSE]
    if (
        !isTRUE(all.equal(
            as.data.frame(recovered),
            as.data.frame(annual$weather),
            check.attributes = FALSE,
            tolerance = 1e-12
        ))
    ) {
        cli::cli_abort(
            "Reference EPW did not survive a field-for-field readback."
        )
    }
    if (!file.rename(temporary, path)) {
        cli::cli_abort("Cannot publish reference EPW.")
    }
    invisible(path)
}

# Include both the adapter and shared physics in cache identity. Function text
# is stable across sessions, unlike an environment or a data.table pointer.
era_epw__implementation <- function() {
    functions <- c(
        "era_epw__annual",
        "era_epw__align_local",
        "era_epw__validate_hours",
        "era_epw__calendar",
        "era_epw__fields",
        "era_epw__normalize",
        "era_epw__read_field",
        "era_epw__read_files",
        "era_epw__grid_sources",
        "spatial__region_grid_sources",
        "spatial__make_region_grid_coords",
        "spatial__select_nearest_grid_sources",
        "spatial__select_cell_grid_sources",
        "spatial__find_lat_bounds",
        "spatial__find_lon_bounds",
        "spatial__lon_to_360",
        "tunnel_dist",
        "era_epw__water_pressure",
        "era_epw__write",
        "solar__epw_interval_geometry",
        "epwphys__psychro_ln_pws",
        "epwphys__wind_from_components",
        "solar__spencer_declination",
        "solar__spencer_equation_of_time",
        "solar__cos_zenith",
        "solar__radians",
        "era_epw__site",
        "epw_file_normalize_weather",
        "reanalysis__longitude",
        "physical_units__convert_variable_checked",
        "physical_units__convert_checked",
        "physical_units__variable_spec",
        "physical_units__temporal_kind",
        "physical_units__validate_step",
        "physical_units__alias",
        "physical_units__chr1",
        "physical_units__label"
    )
    env <- environment(era_epw__implementation)
    era_epw__hash(list(
        functions = lapply(functions, function(name) {
            deparse(get(name, envir = env))
        }),
        field_specs = EPW_FILE_FIELD_SPECS,
        columns = EPW_FILE_COLUMNS,
        unit_aliases = PHYSICAL_UNITS_ALIASES,
        unit_quantities = PHYSICAL_UNITS_QUANTITY_ALLOWED,
        unit_variable_specs = PHYSICAL_UNITS_VARIABLE_SPECS
    ))
}

# Reuse only a fully published result whose input identity and every artifact
# hash still match. Failed attempts and damaged artifacts remain on disk.
era_epw__reusable <- function(receipt, key) {
    if (
        is.null(receipt) ||
            !identical(receipt$status, "complete") ||
            !identical(receipt$key, key) ||
            !length(receipt$artifacts)
    ) {
        return(FALSE)
    }
    all(vapply(
        receipt$artifacts,
        function(artifact) {
            file.exists(artifact$path) &&
                identical(checksum_file(artifact$path), artifact$sha256)
        },
        logical(1L)
    ))
}

# Persist an isolated attempt before updating the job's current receipt. An
# interrupted write therefore never marks an incomplete EPW as reusable.
era_epw__job <- function(
    input,
    metadata,
    source,
    year,
    options,
    directory,
    resume
) {
    specification <- list(
        site = metadata,
        year = year,
        product = source@product,
        input_sha256 = input$sha256,
        options = options,
        implementation_sha256 = era_epw__implementation()
    )
    key <- era_epw__hash(specification)
    job <- file.path(
        directory,
        "jobs",
        paste0(
            gsub("[^A-Za-z0-9_-]", "_", metadata$id),
            "-",
            year,
            "-",
            key
        )
    )
    dir.create(job, recursive = TRUE, showWarnings = FALSE)
    receipt_path <- file.path(job, "receipt.json")
    previous <- if (file.exists(receipt_path)) {
        jsonlite::read_json(receipt_path)
    } else {
        NULL
    }
    if (resume && era_epw__reusable(previous, key)) {
        return(data.table::data.table(
            site = metadata$id,
            year = year,
            status = "complete",
            reused = TRUE,
            epw = previous$epw,
            receipt = receipt_path,
            error = NA_character_
        ))
    }
    count <- length(list.dirs(job, recursive = FALSE)) + 1L
    attempt <- file.path(job, sprintf("attempt-%03d", count))
    if (!dir.create(attempt)) {
        cli::cli_abort("Cannot create a new reference-weather attempt.")
    }
    started <- state__now_utc()
    receipt <- c(
        specification,
        list(
            key = key,
            status = "running",
            started_at = format(started, tz = "UTC", usetz = TRUE),
            provenance = input$provenance,
            grid = input$grid,
            native_units = input$native_units,
            R_version = as.character(getRversion()),
            epwshiftr_version = as.character(utils::packageVersion(
                "epwshiftr"
            )),
            humidity_diagnostic = "EnergyPlus 9.6 PsyWFnTdbRhPb; hourly endpoint before timestep interpolation"
        )
    )
    era_epw__json(receipt, file.path(attempt, "receipt.json"))
    tryCatch(
        {
            annual <- era_epw__annual(
                input,
                metadata,
                year,
                options$leap_day,
                options$precipitation
            )
            path <- file.path(attempt, "weather.epw")
            era_epw__write(
                annual,
                metadata,
                year,
                options$leap_day,
                options$start_day,
                path
            )
            data.table::fwrite(annual$fields, file.path(attempt, "fields.csv"))
            data.table::fwrite(
                annual$alignment,
                file.path(attempt, "time-alignment.csv")
            )
            data.table::fwrite(
                annual$diagnostics,
                file.path(attempt, "diagnostics.csv")
            )
            saveRDS(
                annual$omitted,
                file.path(attempt, "omitted-leap-hours.rds"),
                version = 2
            )
            outputs <- file.path(
                attempt,
                c(
                    "weather.epw",
                    "fields.csv",
                    "diagnostics.csv",
                    "time-alignment.csv",
                    "omitted-leap-hours.rds"
                )
            )
            receipt$artifacts <- lapply(outputs, function(x) {
                list(path = x, sha256 = checksum_file(x))
            })
            receipt$epw <- path
            receipt$hours <- nrow(annual$weather)
            receipt$omitted_hours <- nrow(annual$omitted)
            receipt$max_humidity_ratio_difference_kg_kg <- max(abs(
                annual$diagnostics$energyplus_humidity_ratio_kg_kg -
                    annual$diagnostics$source_humidity_ratio_kg_kg
            ))
            receipt$status <- "complete"
        },
        error = function(error) {
            receipt$status <<- "failed"
            receipt$error <<- conditionMessage(error)
        }
    )
    receipt$elapsed_seconds <- as.numeric(difftime(
        state__now_utc(),
        started,
        units = "secs"
    ))
    era_epw__json(receipt, file.path(attempt, "receipt.json"))
    era_epw__json(receipt, receipt_path)
    data.table::data.table(
        site = metadata$id,
        year = year,
        status = receipt$status,
        reused = FALSE,
        epw = state__coalesce(receipt[["epw"]], NA_character_),
        receipt = receipt_path,
        error = state__coalesce(receipt$error, NA_character_)
    )
}

#' Generate annual EPW files from ERA5 reanalysis
#'
#' Create independent annual weather files without a baseline EPW or GCM.
#' Supports hourly ERA5 single-level data and fixed standard timezone offsets,
#' including fractional offsets, without daylight saving time.
#' Fractional offsets interpolate instantaneous T, vapour pressure, pressure,
#' wind components and cloud fraction between UTC endpoints; radiation and
#' precipitation use exact overlap of preceding-hour intervals. Endpoint times
#' and weights are saved in `time-alignment.csv`. Native and interpolated states
#' must both satisfy physical constraints; no saturation clipping is performed.
#'
#' @param source A [shift_era5()] specification for `product = "single_levels"`.
#'   Leave `variables` and `frequency` unset. Its years select local calendar years.
#' @param sites One [shift_site()] or a list of sites. Each site's `metadata`
#'   must provide `timezone` (standard UTC offset in hours) and `elevation`
#'   (metres). Optional `state` and `country` appear in the EPW header.
#' @param dir Directory for source caches, immutable conversion attempts and receipts.
#' @param data Optional local NetCDF path(s), an explicit data bundle, or a named
#'   list of those inputs keyed by site ID. Local input never contacts CDS.
#'   A bundle contains `data` (a data.frame), `units` (a named character vector),
#'   `grid` (latitude/longitude), `interval_seconds = 3600`, and optional
#'   `provenance`. Its columns are `utc_time` (ordered POSIXct validity times),
#'   `tas`, `tdps`, `ps`, `uas`, `vas`, `rsds`, `fdir`, `rlds`,
#'   `clt`, and `pr`. NetCDF input must already use the hourly ERA5
#'   single-level validity-time convention; forecast-step/ensemble dimensions
#'   must be resolved before calling. No implicit accumulation reset is inferred.
#'   With `NULL`, the existing CDS transport retrieves small monthly requests;
#'   this is not a bulk-download accelerator.
#' @param leap_day Keep February 29 (8784 hours in leap years), or drop it for
#'   a 8760-hour calendar. The omitted source hours remain in an artifact.
#' @param start_day `"calendar"` uses the actual January 1 weekday. Alternatively
#'   supply an English weekday, e.g. `"Monday"`, for a fixed simulation schedule.
#' @param precipitation Default `"missing"` leaves EPW liquid precipitation
#'   missing because ERA5 total precipitation does not resolve its phase.
#'   `"total_water_equivalent"` explicitly writes that total into the liquid
#'   precipitation field, with a provenance warning.
#' @param resume Reuse successful results only when inputs, implementation,
#'   options and all output hashes match.
#' @param extraction_method Spatial method for local NetCDF input. Default
#'   `"nearest"` preserves coordinate-wise nearest selection. `"idw"` uses
#'   inverse squared spatial distance to the four nearest available points;
#'   `"bilinear"` interpolates the enclosing cell; `"mean"` averages its four
#'   corners. These three methods require an enclosing 0.25-degree ERA5 cell
#'   and local NetCDF paths for every site. They reject scalar point files,
#'   pre-extracted bundles and automatic downloads. Source domain coverage
#'   determines the available IDW neighbours; retain adequate surrounding data.
#'   Native fields share source coordinates and weights, including zero-weight
#'   points; a missing selected value is not silently omitted or reweighted.
#'   Wind and humidity are derived after extraction. Receipts record the method,
#'   points, distances and weights; interpolated `grid` denotes the target,
#'   with actual source points in `provenance$spatial$sources`.
#'
#' @details
#' Instantaneous variables are assigned at hour end. Radiation and precipitation
#' cover the preceding hour: accumulated radiation in J/m2 is divided by 3600;
#' hourly mean W/m2 and hourly Wh/m2 have the same numeric EPW value.
#' FDIR is direct *horizontal* radiation. Diffuse radiation is SSRD minus FDIR;
#' DNI uses the shared hourly solar projection at the target site's coordinates.
#' Negative energy, inconsistent fields, missing hours and impossible DNI fail
#' that annual job without clipping or substituting weather.
#'
#' Relative humidity uses the ECMWF liquid-water saturation relation, including
#' below freezing. Original dew point is retained. EnergyPlus interprets RH
#' using a different saturation relation below freezing; the accompanying hourly
#' diagnostics quantify the resulting humidity-ratio difference. Thus a complete
#' conversion does not establish moisture equivalence for building simulation.
#' Grid values are not elevation-adjusted to the target site.
#'
#' Unsupported weather fields use documented EPW missing sentinels. Ground
#' temperatures, design conditions, holidays and typical/extreme periods are
#' not fabricated. These and precipitation/snow assumptions must be configured
#' as appropriate in the simulation model. This creates reanalysis annual
#' weather, not observations or a typical meteorological year. Leap-day removal
#' changes calendar continuity; original timestamps and omitted hours remain
#' available. Solar conversion uses each source record's original calendar date.
#'
#' @return A data.table with one row per site/year, status, reuse flag, EPW and
#'   receipt paths, and any error. Partial failures are retained and warned.
#'   `complete` means conversion and EPW readback passed, not building validation.
#' @examples
#' site <- shift_site("example", lon = 113.3, lat = 23.2,
#'     metadata = list(timezone = 8, elevation = 10))
#' \dontrun{
#' shift_epw_reanalysis(shift_era5(1995), site, "reference-weather",
#'     data = c("instantaneous.nc", "accumulated.nc"))
#' }
#' @export
shift_epw_reanalysis <- function(
    source,
    sites,
    dir,
    data = NULL,
    leap_day = c("drop", "keep"),
    start_day = "calendar",
    precipitation = c("missing", "total_water_equivalent"),
    resume = TRUE,
    extraction_method = c("nearest", "idw", "bilinear", "mean")
) {
    if (
        !S7::S7_inherits(source, ShiftReanalysisSpec) ||
            source@dataset != "era5" ||
            source@product != "single_levels"
    ) {
        cli::cli_abort(
            "Reference EPW requires {.fn shift_era5} with product = 'single_levels'."
        )
    }
    if (length(source@variables) || length(source@frequency)) {
        cli::cli_abort(
            "Leave source variables and frequency unset for reference EPW."
        )
    }
    leap_day <- match.arg(leap_day)
    precipitation <- match.arg(precipitation)
    extraction_method <- match.arg(extraction_method)
    checkmate::assert_choice(
        start_day,
        c(
            "calendar",
            "Sunday",
            "Monday",
            "Tuesday",
            "Wednesday",
            "Thursday",
            "Friday",
            "Saturday"
        )
    )
    checkmate::assert_flag(resume)
    checkmate::assert_string(dir, min.chars = 1L)
    if (S7::S7_inherits(sites, ShiftSite)) {
        sites <- list(sites)
    }
    checkmate::assert_list(sites, min.len = 1L)
    metadata <- lapply(sites, era_epw__site)
    ids <- vapply(metadata, "[[", character(1L), "id")
    if (anyDuplicated(ids)) {
        cli::cli_abort("Reference sites must have unique IDs.")
    }
    is_bundle <- is.list(data) && is.data.frame(data$data)
    if (
        !is.null(data) &&
            !is.character(data) &&
            !is_bundle &&
            (!is.list(data) || !all(ids %in% names(data)))
    ) {
        cli::cli_abort(
            "Local inputs must be file paths, a bundle, or a list keyed by site ID."
        )
    }
    if (extraction_method != "nearest") {
        local_paths <- function(x) {
            is.character(x) && length(x) > 0L && !anyNA(x)
        }
        valid <- if (is.character(data)) {
            local_paths(data)
        } else if (is.list(data) && !is_bundle) {
            all(vapply(data[ids], local_paths, logical(1L)))
        } else {
            FALSE
        }
        if (!valid) {
            cli::cli_abort(
                "Interpolated extraction requires local NetCDF paths for every site; no automatic download or pre-extracted bundle is supported."
            )
        }
    }
    dir.create(dir, recursive = TRUE, showWarnings = FALSE)
    directory <- normalizePath(dir, winslash = "/", mustWork = TRUE)
    state__with_lock(
        file.path(directory, ".reference"),
        {
            options <- list(
                leap_day = leap_day,
                start_day = start_day,
                precipitation = precipitation,
                extraction_method = extraction_method
            )
            rows <- vector("list", length(sites) * length(source@years))
            row_index <- 0L
            for (i in seq_along(sites)) {
                selected <- if (is.null(data)) {
                    NULL
                } else if (is.character(data) || is_bundle) {
                    data
                } else {
                    data[[ids[[i]]]]
                }
                input <- tryCatch(
                    {
                        if (is.null(selected) && !is.null(data)) {
                            cli::cli_abort(
                                "Local input is missing for site {.val {ids[[i]]}}."
                            )
                        }
                        if (is.null(selected)) {
                            selected <- era_epw__download(
                                source,
                                sites[[i]],
                                file.path(directory, "source")
                            )
                        }
                        if (is.character(selected)) {
                            selected <- era_epw__read_files(
                                selected,
                                sites[[i]],
                                extraction_method
                            )
                        }
                        era_epw__normalize(selected)
                    },
                    error = identity
                )
                for (year in source@years) {
                    if (inherits(input, "error")) {
                        failure <- list(
                            site = ids[[i]],
                            year = year,
                            status = "failed",
                            error = conditionMessage(input),
                            stage = "source",
                            time = format(
                                state__now_utc(),
                                tz = "UTC",
                                usetz = TRUE
                            )
                        )
                        receipt <- tempfile(
                            "source-failure-",
                            tmpdir = directory,
                            fileext = ".json"
                        )
                        era_epw__json(failure, receipt)
                        row <- data.table::data.table(
                            site = ids[[i]],
                            year = year,
                            status = "failed",
                            reused = FALSE,
                            epw = NA_character_,
                            receipt = receipt,
                            error = failure$error
                        )
                    } else {
                        row <- era_epw__job(
                            input,
                            metadata[[i]],
                            source,
                            year,
                            options,
                            directory,
                            resume
                        )
                    }
                    row_index <- row_index + 1L
                    rows[[row_index]] <- row
                }
            }
            result <- data.table::rbindlist(rows)
            data.table::fwrite(result, file.path(directory, "last-run.csv"))
            if (any(result$status != "complete")) {
                cli::cli_warn(
                    "{sum(result$status != 'complete')} reference EPW job(s) failed; inspect returned errors and receipts."
                )
            }
            result[]
        },
        timeout = 0
    )
}

# vim: fdm=marker :
