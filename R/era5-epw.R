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
# Timezone is never guessed from longitude; elevation may optionally defer to
# static ERA5 geopotential fallback when `allow_missing_elevation = TRUE`.
era_epw__site <- function(site, allow_missing_elevation = FALSE) {
    if (!S7::S7_inherits(site, ShiftSite)) {
        cli::cli_abort("Each site must be constructed with {.fn shift_site}.")
    }
    metadata <- site@metadata
    timezone <- metadata$timezone
    elevation <- metadata$elevation
    if ((is.null(timezone) || is.null(elevation)) && !is.null(site@epw)) {
        epw_loc <- shift_spec__epw_location(site@epw)
        if (is.null(timezone)) {
            timezone <- shift_spec__location_value(
                epw_loc,
                c("time_zone", "timezone")
            )
        }
        if (is.null(elevation)) {
            elevation <- shift_spec__location_value(epw_loc, "elevation")
        }
    }
    checkmate::assert_number(timezone, lower = -12, upper = 14, finite = TRUE)
    if (is.null(elevation)) {
        if (!isTRUE(allow_missing_elevation)) {
            checkmate::assert_number(
                elevation,
                lower = -500,
                upper = 9000,
                finite = TRUE
            )
        }
        elevation_source <- NA_character_
    } else {
        checkmate::assert_number(
            elevation,
            lower = -500,
            upper = 9000,
            finite = TRUE
        )
        elevation_source <- "explicit"
    }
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
        elevation_source = elevation_source,
        state = fields[[2L]],
        country = fields[[3L]]
    )
}

# Select native ERA5 points before temporal or psychrometric transformations.
# Delegates to the shared hyperslab grid selector with coordinate-wise nearest.
era_epw__grid_sources <- function(latitude, longitude, site, method) {
    era__grid_sources(
        latitude = latitude,
        longitude = longitude,
        site = site,
        method = method,
        nearest_convention = "coordinate_wise"
    )
}

# Read at most four rectilinear points without loading the spatial weather
# array. Delegates to the shared hyperslab ERA5 field reader in strict mode.
era_epw__read_field <- function(handle, variable, site, method = "nearest") {
    era__read_field(
        handle = handle,
        variable = variable,
        site = site,
        method = method,
        nearest_convention = "coordinate_wise",
        require_gregorian = TRUE,
        require_coordinates = TRUE,
        allow_extra_dims = FALSE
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
            access = "local_netcdf",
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
    dataset_id <- era5__dataset_id("single_levels", "cds")
    identity <- era_epw__hash(list(dataset = dataset_id, request = request))
    if (!is.null(receipt) && !identical(receipt$input_sha256, identity)) {
        cli::cli_abort("CDS request receipt does not match its input.")
    }
    attempt <- NULL
    on.exit(
        if (!is.null(attempt) && file.exists(receipt_path)) {
            file.copy(
                receipt_path,
                file.path(attempt, "receipt.json"),
                overwrite = TRUE
            )
        },
        add = TRUE
    )
    set_receipt <- function(...) {
        updates <- list(...)
        for (nm in names(updates)) {
            receipt[[nm]] <<- updates[[nm]]
        }
        era_epw__json(receipt, receipt_path)
    }
    cds__retrieve_durable(
        dataset_id = dataset_id,
        request = request,
        target = target,
        state = list(
            status = if (is.null(receipt)) "not_submitted" else receipt$status,
            job = receipt$job,
            expected_sha256 = receipt$output_sha256
        ),
        wait_timeout = state__coalesce(source@options$timeout, 86400),
        poll_interval = state__coalesce(source@options$poll_interval, 5),
        on_corrupt_cache = "redownload",
        on_ambiguous = "abort",
        ambiguous_detail = receipt_path,
        error_mode = "abort",
        callbacks = list(
            before_attempt = function() {
                # Keep interrupted request receipts and corrupt cache bytes as
                # evidence before resuming their original provider locator.
                history <- file.path(directory, "attempts")
                dir.create(history, showWarnings = FALSE)
                attempt <<- file.path(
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
                    file.copy(
                        receipt_path,
                        file.path(attempt, "previous-receipt.json")
                    )
                }
                if (file.exists(target)) {
                    file.copy(target, file.path(attempt, "previous-source.nc"))
                }
            },
            before_submit = function() {
                receipt <<- list(
                    input_sha256 = identity,
                    request = request,
                    status = "submitting",
                    started_at = format(
                        state__now_utc(),
                        "%Y-%m-%dT%H:%M:%SZ",
                        tz = "UTC"
                    )
                )
                era_epw__json(receipt, receipt_path)
            },
            on_submitted = function(submitted) {
                set_receipt(job = submitted, status = "submitted")
                NULL
            },
            on_completed = function(completed) {
                set_receipt(
                    job = completed[c(
                        "dataset_id",
                        "request_id",
                        "monitor_url",
                        "status"
                    )],
                    status = "successful"
                )
            },
            on_downloaded = function(result) {
                set_receipt(
                    status = "downloaded",
                    output_sha256 = result$sha256
                )
            },
            on_failure = function(info) {
                if (
                    identical(info$phase, "submit") &&
                        isTRUE(info$pre_job_rejected)
                ) {
                    set_receipt(
                        status = "failed",
                        error = info$redacted_message
                    )
                } else if (identical(info$phase, "retrieve")) {
                    set_receipt(
                        status = "retrieval_error",
                        error = info$redacted_message
                    )
                }
            }
        )
    )
    target
}

# Acquire ERA5 source data through the unified incrementally extensible store,
# unlocking the fast ARCO time-series path for nearest-point requests and
# keeping gridded CDS for spatial interpolation or explicit access = "cds".
# Explicit local inputs never read credentials or submit a provider request.
era_epw__download <- function(
    source,
    site,
    directory,
    store = NULL,
    extraction_method = "nearest",
    overwrite = FALSE,
    resume = TRUE,
    acquired = NULL
) {
    target_store <- if (!is.null(store)) {
        store
    } else {
        file.path(dirname(directory), "reanalysis-store")
    }
    if (inherits(acquired, "error")) {
        stop(acquired)
    }
    if (is.null(acquired)) {
        acquired <- reanalysis_store__acquire(
            source = source,
            sites = site,
            store = target_store,
            variables = ERA_EPW_VARIABLES,
            extraction_method = extraction_method,
            overwrite = overwrite,
            resume = resume
        )
    } else if (is.data.frame(acquired$failures) && nrow(acquired$failures)) {
        site_fail <- acquired$failures[
            acquired$failures$site_id == site@id,
            ,
            drop = FALSE
        ]
        if (nrow(site_fail)) {
            details <- paste(
                sprintf(
                    "%s (%d-%d): %s",
                    site_fail$variable_id,
                    site_fail$year_start,
                    site_fail$year_end,
                    site_fail$error
                ),
                collapse = "; "
            )
            cli::cli_abort(
                "ERA5 acquisition failed for site {.val {site@id}}: {details}"
            )
        }
    }
    reanalysis_store__read_epw_bundle(
        store = target_store,
        site = site,
        years = source@years,
        product = source@product,
        extraction_method = extraction_method,
        access = acquired$access,
        dataset_id = acquired$dataset_id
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

# Tightly bounded tolerances for ERA5 GRIB/NetCDF float32 packing resolution
# (~0.001-0.003 K on temperature/dewpoint and ~1e-4 W/m2 on hourly accumulated
# radiation divided by 3600 s). Violations exceeding these bounds still abort.
ERA_EPW_PACKING_TOLERANCES <- list(
    tdps_above_tas = 0.01,
    rsds_negative = 1e-3,
    fdir_negative = 1e-3,
    rlds_negative = 1e-3,
    fdir_above_rsds = 1e-3,
    clt_bounds = 1e-6,
    pr_negative = 1e-6
)

# Upper bound (W/m2) for reclassifying tiny sunrise/sunset refraction or
# ephemeris slivers into diffuse radiation when geometric projection is zero
# on an hour adjacent to daylight. Deep-night hours or larger fluxes abort.
ERA_EPW_TWILIGHT_FDIR_MAX <- 0.1

# Upper bound (K) for clamping convex vapour-pressure saturation overshoot
# introduced by linear T/e interpolation across fractional UTC offsets (e.g.,
# Darwin UTC+9.5 during tropical rain showers). Larger overshoots still abort.
ERA_EPW_FRACTIONAL_SAT_MAX <- 0.25

# Clamp only tiny float32/packing quantization artefacts within documented
# tolerances on contributing native hours and return per-field audit summaries.
# Values exceeding tolerances remain untouched so era_epw__validate_hours()
# aborts strictly.
era_epw__sanitize_hours <- function(all) {
    out <- data.table::copy(all)
    data.table::setDT(out)
    tol <- ERA_EPW_PACKING_TOLERANCES
    clamp_nonneg <- function(col, limit) {
        vals <- out[[col]]
        idx <- collapse::whichv(
            is.finite(vals) & vals < 0 & vals >= -limit,
            TRUE
        )
        if (!length(idx)) {
            return(list(hours = 0L, max_delta = 0))
        }
        max_delta <- max(-vals[idx])
        data.table::set(out, i = idx, j = col, value = 0)
        list(hours = as.integer(length(idx)), max_delta = max_delta)
    }
    clamp_above <- function(col, cap_col, limit) {
        vals <- out[[col]]
        caps <- out[[cap_col]]
        delta <- vals - caps
        idx <- collapse::whichv(
            is.finite(vals) & is.finite(caps) & delta > 0 & delta <= limit,
            TRUE
        )
        if (!length(idx)) {
            return(list(hours = 0L, max_delta = 0))
        }
        max_delta <- max(delta[idx])
        data.table::set(out, i = idx, j = col, value = caps[idx])
        list(hours = as.integer(length(idx)), max_delta = max_delta)
    }

    # Clamp tiny negative radiation fluxes first so a slightly negative rsds
    # paired with fdir == 0 does not double-count as fdir > rsds.
    rsds_audit <- clamp_nonneg("rsds", tol$rsds_negative)
    fdir_audit <- clamp_nonneg("fdir", tol$fdir_negative)
    rlds_audit <- clamp_nonneg("rlds", tol$rlds_negative)
    fdir_over_audit <- clamp_above("fdir", "rsds", tol$fdir_above_rsds)
    td_audit <- clamp_above("tdps", "tas", tol$tdps_above_tas)

    clt_vals <- out$clt
    idx_low <- collapse::whichv(
        is.finite(clt_vals) & clt_vals < 0 & clt_vals >= -tol$clt_bounds,
        TRUE
    )
    idx_high <- collapse::whichv(
        is.finite(clt_vals) & clt_vals > 1 & clt_vals <= 1 + tol$clt_bounds,
        TRUE
    )
    clt_max <- 0
    if (length(idx_low)) {
        clt_max <- max(clt_max, max(-clt_vals[idx_low]))
        data.table::set(out, i = idx_low, j = "clt", value = 0)
    }
    if (length(idx_high)) {
        clt_max <- max(clt_max, max(clt_vals[idx_high] - 1))
        data.table::set(out, i = idx_high, j = "clt", value = 1)
    }
    clt_audit <- list(
        hours = as.integer(length(idx_low) + length(idx_high)),
        max_delta = clt_max
    )

    pr_audit <- clamp_nonneg("pr", tol$pr_negative)

    list(
        data = out,
        adjustments = list(
            tdps_above_tas = td_audit,
            rsds_negative = rsds_audit,
            fdir_negative = fdir_audit,
            rlds_negative = rlds_audit,
            fdir_above_rsds = fdir_over_audit,
            clt_bounds = clt_audit,
            pr_negative = pr_audit
        )
    )
}

# Partition each native UTC hour's accumulated shortwave radiation across two
# fractional local-time sub-intervals in proportion to Spencer extraterrestrial
# horizontal radiation on the same local-clock minute grid used by
# solar__epw_interval_geometry(). Conserves total energy and prevents sunlit
# energy from leaking across sunrise/sunset boundaries into dark hours.
era_epw__subinterval_solar_weights <- function(
    lower,
    upper,
    t_end,
    weight,
    latitude,
    longitude,
    timezone
) {
    integrate_sub <- function(utc_start, utc_end) {
        dt_sec <- utc_end - utc_start
        n_steps <- max(1L, as.integer(round(max(dt_sec) / 60)))
        fracs <- (seq_len(n_steps) - 0.5) / n_steps
        lat_rad <- solar__radians(latitude)
        two_pi_365 <- 2 * pi / 365
        lon_tz_offset <- 4 * (longitude - 15 * timezone)
        acc <- numeric(length(utc_start))
        for (f in fracs) {
            t_local <- utc_start + f * dt_sec + timezone * 3600
            lt <- as.POSIXlt(t_local, origin = "1970-01-01", tz = "UTC")
            day_minus_1 <- lt$yday
            clock_hour <- lt$hour + lt$min / 60 + lt$sec / 3600
            gamma <- two_pi_365 * (day_minus_1 + (clock_hour - 12) / 24)
            eccentricity <- 1.000110 +
                0.034221 * cos(gamma) +
                0.001280 * sin(gamma) +
                0.000719 * cos(2 * gamma) +
                0.000077 * sin(2 * gamma)
            declination <- solar__spencer_declination(gamma)
            eot <- solar__spencer_equation_of_time(gamma)
            app_min <- clock_hour * 60 + lon_tz_offset + eot
            hour_angle <- solar__radians(app_min / 4 - 180)
            cz <- solar__cos_zenith(lat_rad, declination, hour_angle)
            acc <- acc + 1367 * eccentricity * pmax(cz, 0)
        }
        (acc / n_steps) * (dt_sec / 3600)
    }

    s_lo_part1 <- integrate_sub(lower - 3600, t_end - 3600)
    s_lo_part2 <- integrate_sub(t_end - 3600, lower)
    s_lo_tot <- s_lo_part1 + s_lo_part2
    w_lo <- data.table::fifelse(
        s_lo_tot > 0,
        s_lo_part2 / s_lo_tot,
        1 - weight
    )

    s_hi_part1 <- integrate_sub(lower, t_end)
    s_hi_part2 <- integrate_sub(t_end, upper)
    s_hi_tot <- s_hi_part1 + s_hi_part2
    w_hi <- data.table::fifelse(
        s_hi_tot > 0,
        s_hi_part1 / s_hi_tot,
        weight
    )

    list(w_lo = w_lo, w_hi = w_hi)
}

# Validate both contributing native hours and resampled local states. Invalid
# endpoints exceeding packing tolerances must abort with field-level details.
era_epw__validate_hours <- function(all) {
    bad_nf <- vapply(
        ERA_EPW_VARIABLES,
        function(v) sum(!is.finite(all[[v]])),
        integer(1L)
    )
    if (any(bad_nf > 0L)) {
        nf_vars <- bad_nf[bad_nf > 0L]
        nf_details <- sprintf("%s (%d hour(s))", names(nf_vars), nf_vars)
        cli::cli_abort(c(
            "Required ERA5 hours contain non-finite weather values.",
            stats::setNames(nf_details, rep("x", length(nf_details)))
        ))
    }
    issues <- character()
    add_issue <- function(label, mask, detail) {
        n <- sum(mask)
        if (n > 0L) {
            issues <<- c(
                issues,
                sprintf("%s (%d hour(s), %s)", label, n, detail)
            )
        }
    }
    td_bad <- all$tdps > all$tas
    if (any(td_bad)) {
        add_issue(
            "tdps > tas",
            td_bad,
            sprintf("max +%.6g K", max(all$tdps[td_bad] - all$tas[td_bad]))
        )
    }
    clt_bad <- all$clt < 0 | all$clt > 1
    if (any(clt_bad)) {
        add_issue(
            "clt outside [0, 1]",
            clt_bad,
            sprintf(
                "range [%.6g, %.6g]",
                min(all$clt[clt_bad]),
                max(all$clt[clt_bad])
            )
        )
    }
    pr_bad <- all$pr < 0
    if (any(pr_bad)) {
        add_issue("pr < 0", pr_bad, sprintf("min %.6g mm", min(all$pr[pr_bad])))
    }
    ps_bad <- all$ps <= 0
    if (any(ps_bad)) {
        add_issue(
            "ps <= 0",
            ps_bad,
            sprintf("min %.6g Pa", min(all$ps[ps_bad]))
        )
    }
    vp_bad <- era_epw__water_pressure(all$tdps) >= all$ps
    if (any(vp_bad)) {
        add_issue(
            "e(tdps) >= ps",
            vp_bad,
            sprintf(
                "max ratio %.6g",
                max(era_epw__water_pressure(all$tdps[vp_bad]) / all$ps[vp_bad])
            )
        )
    }
    rsds_bad <- all$rsds < 0
    if (any(rsds_bad)) {
        add_issue(
            "rsds < 0",
            rsds_bad,
            sprintf("min %.6g W/m2", min(all$rsds[rsds_bad]))
        )
    }
    fdir_bad <- all$fdir < 0
    if (any(fdir_bad)) {
        add_issue(
            "fdir < 0",
            fdir_bad,
            sprintf("min %.6g W/m2", min(all$fdir[fdir_bad]))
        )
    }
    rlds_bad <- all$rlds < 0
    if (any(rlds_bad)) {
        add_issue(
            "rlds < 0",
            rlds_bad,
            sprintf("min %.6g W/m2", min(all$rlds[rlds_bad]))
        )
    }
    fdir_over_bad <- all$fdir > all$rsds
    if (any(fdir_over_bad)) {
        add_issue(
            "fdir > rsds",
            fdir_over_bad,
            sprintf(
                "max +%.6g W/m2",
                max(all$fdir[fdir_over_bad] - all$rsds[fdir_over_bad])
            )
        )
    }
    if (length(issues)) {
        cli::cli_abort(c(
            "ERA5 physical inconsistency: check dew point, cloud, precipitation, pressure and radiation.",
            stats::setNames(issues, rep("x", length(issues)))
        ))
    }
    invisible(TRUE)
}

# Align hourly endpoints to a fixed local offset. For a fractional endpoint,
# instantaneous states interpolate linearly (humidity in vapour-pressure space).
# One-hour accumulated quantities use exact interval overlap weights, with
# shortwave fluxes weighted by extraterrestrial solar projection when site
# coordinates are available so sunlight never leaks into adjacent dark hours.
era_epw__align_local <- function(data, calendar, site = NULL) {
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
    sanitized <- era_epw__sanitize_hours(
        collapse::ss(data, val_idx, check = FALSE)
    )
    era_epw__validate_hours(sanitized$data)
    src <- sanitized$data
    i_local <- collapse::fmatch(i, val_idx)
    j_local <- if (has_fractional) collapse::fmatch(j, val_idx) else i_local
    aligned <- collapse::ss(src, i_local, check = FALSE) |>
        data.table::copy() |>
        data.table::setDT()
    frac_sat_audit <- list(hours = 0L, max_delta = 0)
    if (has_fractional) {
        w1 <- 1 - weight
        interpolate <- function(value) {
            collapse::ss(value, i_local, check = FALSE) *
                w1 +
                collapse::ss(value, j_local, check = FALSE) * weight
        }
        sw_vars <- c("rsds", "fdir")
        linear_vars <- setdiff(ERA_EPW_VARIABLES, c("tdps", sw_vars))
        for (variable in linear_vars) {
            data.table::set(
                aligned,
                j = variable,
                value = interpolate(src[[variable]])
            )
        }
        if (
            !is.null(site) &&
                is.finite(site$latitude) &&
                is.finite(site$longitude) &&
                is.finite(site$timezone)
        ) {
            sw_weights <- era_epw__subinterval_solar_weights(
                lower = lower,
                upper = upper,
                t_end = time,
                weight = weight,
                latitude = site$latitude,
                longitude = site$longitude,
                timezone = site$timezone
            )
            for (variable in sw_vars) {
                data.table::set(
                    aligned,
                    j = variable,
                    value = collapse::ss(
                        src[[variable]],
                        i_local,
                        check = FALSE
                    ) *
                        sw_weights$w_lo +
                        collapse::ss(src[[variable]], j_local, check = FALSE) *
                            sw_weights$w_hi
                )
            }
        } else {
            for (variable in sw_vars) {
                data.table::set(
                    aligned,
                    j = variable,
                    value = interpolate(src[[variable]])
                )
            }
        }
        vapour <- interpolate(era_epw__water_pressure(src$tdps))
        sat_vapour <- era_epw__water_pressure(aligned$tas)
        q <- log(vapour / 611.21)
        dewpoint <- (17.502 * 273.16 - q * 32.19) / (17.502 - q)
        # Because saturation vapour pressure e_s(T) is strictly convex, linear
        # interpolation of two valid near-saturated endpoints with T1 != T2 can
        # yield e > e_s(T_mid) (Jensen's inequality). Clamp only bounded
        # convexity overshoots (<= ERA_EPW_FRACTIONAL_SAT_MAX K) to saturation
        # and record them in the receipt audit; larger overshoots still abort.
        ov_delta_all <- dewpoint - aligned$tas
        overshoot <- (ov_delta_all > 0 &
            ov_delta_all <= ERA_EPW_FRACTIONAL_SAT_MAX) |
            (vapour == sat_vapour)
        if (any(overshoot)) {
            idx_ov <- collapse::whichv(overshoot, TRUE)
            ov_delta <- pmax(0, ov_delta_all[idx_ov])
            pos_ov <- ov_delta > 0
            if (any(pos_ov)) {
                frac_sat_audit <- list(
                    hours = as.integer(sum(pos_ov)),
                    max_delta = max(ov_delta[pos_ov])
                )
            }
            dewpoint[idx_ov] <- aligned$tas[idx_ov]
        }
        data.table::set(aligned, j = "tdps", value = dewpoint)
    }
    data.table::set(aligned, j = "utc_time", value = calendar$utc_time)
    era_epw__validate_hours(aligned)
    adjustments <- c(
        sanitized$adjustments,
        list(fractional_interpolation_saturation_clamped = frac_sat_audit)
    )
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
    list(data = aligned, alignment = alignment, adjustments = adjustments)
}

# Check the complete requested calendar, including leap hours that may later
# be omitted. Only documented ERA5 float32 packing noise is clamped audibly.
era_epw__annual <- function(input, site, year, leap_day, precipitation) {
    calendar <- era_epw__calendar(year, site$timezone, leap_day)
    aligned <- era_epw__align_local(input$data, calendar, site = site)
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
    # Only tiny twilight-boundary refraction slivers (<= ERA_EPW_TWILIGHT_FDIR_MAX
    # adjacent to daylight) reclassify into diffuse; deep night or larger fluxes abort.
    geometry <- solar__epw_interval_geometry(
        weather,
        site$latitude,
        site$longitude,
        site$timezone
    )
    projection <- geometry$effective_solar_projection
    fdir_eff <- data$fdir
    zero_proj_fdir <- projection <= 0 & fdir_eff > 0
    twilight_audit <- list(hours = 0L, max_delta = 0)
    if (any(zero_proj_fdir)) {
        n_hr <- length(projection)
        adj_daylight <- c(projection[[n_hr]] > 0, projection[-n_hr] > 0) |
            c(projection[-1L] > 0, projection[[1L]] > 0)
        twilight_ok <- zero_proj_fdir &
            adj_daylight &
            fdir_eff <= ERA_EPW_TWILIGHT_FDIR_MAX
        hard_bad <- zero_proj_fdir & !twilight_ok
        if (any(hard_bad)) {
            cli::cli_abort(
                "Positive direct-horizontal radiation in an hour without solar projection ({sum(hard_bad)} hour(s), max {signif(max(fdir_eff[hard_bad]), 4)} W/m2)."
            )
        }
        twi_idx <- collapse::whichv(twilight_ok, TRUE)
        twilight_audit <- list(
            hours = as.integer(length(twi_idx)),
            max_delta = max(fdir_eff[twi_idx])
        )
        # Reclassify tiny sunrise/sunset refraction slivers into diffuse so
        # GHI = rsds is conserved exactly while DNI stays zero when proj == 0.
        fdir_eff[twi_idx] <- 0
    }
    dni <- numeric(nrow(data))
    daylight <- projection > 0
    dni[daylight] <- fdir_eff[daylight] / projection[daylight]
    if (any(dni > geometry$extraterrestrial_direct_normal_radiation + 1e-6)) {
        over <- which(
            dni > geometry$extraterrestrial_direct_normal_radiation + 1e-6
        )
        cli::cli_abort(
            "Derived DNI exceeds the extraterrestrial interval limit ({length(over)} hour(s), max +{signif(max(dni[over] - geometry$extraterrestrial_direct_normal_radiation[over]), 4)} W/m2)."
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
        value = data$rsds - fdir_eff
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
    adjustments <- c(
        aligned$adjustments,
        list(twilight_zero_projection_fdir = twilight_audit)
    )
    list(
        weather = weather[],
        diagnostics = diagnostics,
        omitted = omitted,
        fields = era_epw__fields(precipitation),
        alignment = aligned$alignment,
        adjustments = adjustments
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
        "era_epw__sanitize_hours",
        "era_epw__subinterval_solar_weights",
        "era_epw__validate_hours",
        "era_epw__calendar",
        "era_epw__fields",
        "era_epw__normalize",
        "era_epw__read_field",
        "era_epw__read_files",
        "era_epw__grid_sources",
        "era__read_field",
        "era__grid_sources",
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
        unit_variable_specs = PHYSICAL_UNITS_VARIABLE_SPECS,
        packing_tolerances = ERA_EPW_PACKING_TOLERANCES,
        twilight_fdir_max = ERA_EPW_TWILIGHT_FDIR_MAX,
        fractional_sat_max = ERA_EPW_FRACTIONAL_SAT_MAX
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

# Extract path-independent raw asset SHA-256 hashes from ERA5 input provenance.
# era_epw__extract_asset_shas {{{
era_epw__extract_asset_shas <- function(provenance) {
    if (!is.list(provenance)) {
        return(NULL)
    }
    shas <- character()
    if (!is.null(provenance$files)) {
        if (is.data.frame(provenance$files)) {
            shas <- c(shas, as.character(provenance$files$sha256))
        } else if (is.list(provenance$files)) {
            shas <- c(
                shas,
                vapply(
                    provenance$files,
                    function(item) {
                        if (is.list(item) && !is.null(item$sha256)) {
                            as.character(item$sha256[[1L]])
                        } else {
                            NA_character_
                        }
                    },
                    character(1L)
                )
            )
        }
    }
    if (!is.null(provenance$asset_sha256)) {
        shas <- c(
            shas,
            as.character(unlist(provenance$asset_sha256, use.names = FALSE))
        )
    }
    shas <- shas[!is.na(shas) & nzchar(shas)]
    if (!length(shas)) {
        return(NULL)
    }
    sort(unique(tolower(shas)))
}
# }}}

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
    elev_src <- state__coalesce(metadata$elevation_source, "explicit")
    provenance <- if (is.list(input$provenance)) {
        input$provenance
    } else {
        list()
    }
    provenance$elevation_source <- elev_src
    receipt <- c(
        specification,
        list(
            key = key,
            status = "running",
            started_at = format(started, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
            elevation_source = elev_src,
            provenance = provenance,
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
            epw_sha256 <- receipt$artifacts[[1L]]$sha256
            epw_file_size <- as.numeric(
                file.info(path, extra_cols = FALSE)$size
            )
            recovered_epw <- EpwFile$new(path)
            epw_qa <- morph_writer__qa_epw(
                recovered_epw,
                readback_verified = TRUE
            )
            epw_qa_json <- morph_writer__qa_json(epw_qa)
            epw_product_id <- product_id__reanalysis_epw(
                site_id = metadata$id,
                year = year,
                dataset = source@dataset,
                product = source@product,
                extraction_method = options$extraction_method,
                leap_day = options$leap_day,
                start_day = options$start_day,
                precipitation = options$precipitation,
                elevation_source = elev_src,
                elevation = metadata$elevation,
                timezone = metadata$timezone,
                latitude = metadata$latitude,
                longitude = metadata$longitude,
                grid_lat = input$grid$latitude,
                grid_lon = input$grid$longitude,
                asset_sha256 = era_epw__extract_asset_shas(provenance),
                geopotential_asset_sha256 = if (
                    is.list(provenance$geopotential)
                ) {
                    provenance$geopotential$asset_sha256
                } else {
                    NULL
                },
                input_sha256 = input$sha256
            )
            receipt$product_id <- epw_product_id
            receipt$epw <- path
            receipt$output_sha256 <- epw_sha256
            receipt$file_size <- epw_file_size
            receipt$qa_status <- epw_qa$qa_status
            receipt$readback_verified <- isTRUE(epw_qa$readback_verified)
            receipt$qa_json <- epw_qa_json
            receipt$hours <- nrow(annual$weather)
            receipt$omitted_hours <- nrow(annual$omitted)
            receipt$quantization_adjustments <- annual$adjustments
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
#' wind components and cloud fraction between UTC endpoints; accumulated
#' longwave radiation and precipitation use exact overlap of preceding-hour
#' intervals, while shortwave fluxes (`rsds`, `fdir`) are split across
#' sub-intervals in proportion to extraterrestrial solar projection so daylight
#' energy does not leak into dark hours. Endpoint times and linear overlap
#' weights are saved in `time-alignment.csv`. Tightly bounded ERA5
#' float32/packing artefacts, bounded convex saturation overshoots from
#' fractional interpolation, and tiny twilight-boundary refraction slivers are
#' clamped audibly and recorded in `receipt$quantization_adjustments`; any
#' larger violation aborts strictly.
#'
#' @param source A [shift_era5()] specification for `product = "single_levels"`.
#'   Leave `variables` and `frequency` unset. Its years select local calendar years.
#' @param sites One [shift_site()], a list of sites, or a `ShiftSites`
#'   collection. Each site's `metadata` (or attached EPW header) must provide
#'   `timezone` (standard UTC offset in hours). `elevation` (metres) is used
#'   when supplied (`elevation_source = "explicit"`); when omitted during
#'   remote/store acquisition, static ERA5 `geopotential` (`z / 9.80665`) is
#'   cached once per grid cell and recorded with
#'   `elevation_source = "era5_geopotential"`. Optional `state` and `country`
#'   appear in the EPW header.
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
#'   With `NULL`, `extraction_method = "nearest"` with `access = "auto"` or
#'   `"arco"` uses the ARCO time-series path persisted into `store`; gridded
#'   spatial interpolation (`"idw"`, `"bilinear"`, `"mean"`) or explicit
#'   `access = "cds"` uses gridded CDS.
#' @param leap_day Keep February 29 (8784 hours in leap years), or drop it for
#'   a 8760-hour calendar. The omitted source hours remain in an artifact.
#' @param start_day `"calendar"` uses the actual January 1 weekday. Alternatively
#'   supply an English weekday, e.g. `"Monday"`, for a fixed simulation schedule.
#' @param precipitation Default `"total_water_equivalent"` writes ERA5 total
#'   precipitation into EPW liquid precipitation depth (with provenance noting
#'   unresolved precipitation phase). `"missing"` leaves EPW liquid
#'   precipitation missing.
#' @param resume Reuse successful results only when inputs, implementation,
#'   options and all output hashes match.
#' @param extraction_method Spatial extraction method. Default
#'   `"nearest"` preserves coordinate-wise nearest selection and unlocks the
#'   fast ARCO time-series route. `"idw"`, `"bilinear"`, and `"mean"` require an
#'   enclosing 0.25-degree ERA5 cell (local NetCDF paths or gridded CDS; never
#'   pre-extracted bundles or ARCO point time series).
#' @param store Optional [esg_store()] or directory path for the unified
#'   incrementally extensible ERA5 store. Defaults to `<dir>/reanalysis-store`
#'   so isolated runs remain self-contained, while passing a shared store reuses
#'   ERA5 downloads across [shift_extract()], [shift_epw_reanalysis()], and
#'   [shift_epw_future()] with zero duplicate downloads.
#' @param elevation_source Policy for resolving site elevation when omitted from
#'   `site@metadata` and any attached EPW header. Default `"era5_geopotential"`
#'   falls back to static ERA5 `geopotential` (`z / 9.80665`) cached per grid
#'   cell in `store`; `"explicit"` strictly requires explicit or EPW-derived
#'   elevation without consulting ERA5 geopotential. The resolved source is
#'   recorded in `receipt$provenance$elevation_source`.
#'
#' @details
#' Instantaneous variables are assigned at hour end. Radiation and precipitation
#' cover the preceding hour: accumulated radiation in J/m2 is divided by 3600;
#' hourly mean W/m2 and hourly Wh/m2 have the same numeric EPW value.
#' FDIR is direct *horizontal* radiation. Diffuse radiation is SSRD minus FDIR;
#' DNI uses the shared hourly solar projection at the target site's coordinates.
#' Violations exceeding the documented float32/packing and twilight tolerances,
#' missing hours, deep-night direct radiation, and impossible DNI fail that
#' annual job strictly; any within-tolerance clamps are audited in
#' `receipt$quantization_adjustments`.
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
    precipitation = c("total_water_equivalent", "missing"),
    resume = TRUE,
    extraction_method = c("nearest", "idw", "bilinear", "mean"),
    store = NULL,
    elevation_source = c("era5_geopotential", "explicit")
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
    elevation_source <- match.arg(elevation_source)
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
    sites <- reanalysis_store__normalize_sites(sites)
    metadata <- lapply(
        sites,
        era_epw__site,
        allow_missing_elevation = identical(
            elevation_source,
            "era5_geopotential"
        )
    )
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
        if (!is.null(data)) {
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
                    "Interpolated extraction requires local NetCDF paths for every site; pre-extracted bundles are not supported."
                )
            }
        } else if (identical(source@access, "arco")) {
            cli::cli_abort(
                "Interpolated extraction requires gridded CDS access (`access = 'cds'` or `'auto'`) or local NetCDF paths, not ARCO point time series."
            )
        }
    }
    dir.create(dir, recursive = TRUE, showWarnings = FALSE)
    directory <- normalizePath(dir, winslash = "/", mustWork = TRUE)
    target_store <- if (is.null(store)) {
        file.path(directory, "reanalysis-store")
    } else {
        reanalysis_store__base_dir(store)
    }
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
            geopotential_info <- vector("list", length(sites))
            row_index <- 0L
            resolve_elevation <- function(idx, allow_network) {
                geo <- reanalysis_store__geopotential(
                    store = target_store,
                    lat = sites[[idx]]@lat,
                    lon = sites[[idx]]@lon,
                    product = source@product,
                    source = source,
                    allow_network = allow_network
                )
                checkmate::assert_number(
                    geo$elevation_m,
                    lower = -500,
                    upper = 9000,
                    finite = TRUE
                )
                geo
            }
            geopotential_errors <- vector("list", length(sites))
            prefetched <- NULL
            if (is.null(data)) {
                eligible_mask <- logical(length(sites))
                for (i in seq_along(sites)) {
                    if (is.null(metadata[[i]]$elevation)) {
                        geo_res <- tryCatch(
                            resolve_elevation(i, allow_network = TRUE),
                            error = identity
                        )
                        if (inherits(geo_res, "error")) {
                            geopotential_errors[[i]] <- geo_res
                            next
                        }
                        metadata[[i]]$elevation <- geo_res$elevation_m
                        metadata[[
                            i
                        ]]$elevation_source <- geo_res$elevation_source
                        geopotential_info[[i]] <- geo_res
                    }
                    eligible_mask[[i]] <- TRUE
                }
                eligible_idx <- which(eligible_mask)
                if (length(eligible_idx)) {
                    # Acquire all eligible sites together across one bounded
                    # worker pool so multi-site runs avoid per-site tail stalls
                    # and continue sibling sites if one slice fails.
                    prefetched <- tryCatch(
                        reanalysis_store__acquire(
                            source = source,
                            sites = sites[eligible_idx],
                            store = target_store,
                            variables = ERA_EPW_VARIABLES,
                            extraction_method = extraction_method,
                            resume = resume,
                            allow_partial = TRUE
                        ),
                        error = identity
                    )
                }
            }
            for (i in seq_along(sites)) {
                if (is.null(metadata[[i]]$elevation) && !is.null(data)) {
                    # Offline local inputs require explicit site elevation (or a
                    # cached geopotential entry in `store`) up front.
                    geo <- resolve_elevation(i, allow_network = FALSE)
                    metadata[[i]]$elevation <- geo$elevation_m
                    metadata[[i]]$elevation_source <- geo$elevation_source
                    geopotential_info[[i]] <- geo
                }
                selected <- if (is.null(data)) {
                    NULL
                } else if (is.character(data) || is_bundle) {
                    data
                } else {
                    data[[ids[[i]]]]
                }
                input <- tryCatch(
                    {
                        if (inherits(geopotential_errors[[i]], "error")) {
                            stop(geopotential_errors[[i]])
                        }
                        if (is.null(selected) && !is.null(data)) {
                            cli::cli_abort(
                                "Local input is missing for site {.val {ids[[i]]}}."
                            )
                        }
                        if (is.null(selected)) {
                            selected <- era_epw__download(
                                source,
                                sites[[i]],
                                file.path(directory, "source"),
                                store = target_store,
                                extraction_method = extraction_method,
                                resume = resume,
                                acquired = prefetched
                            )
                        } else if (is.character(selected)) {
                            selected <- era_epw__read_files(
                                selected,
                                sites[[i]],
                                extraction_method
                            )
                        } else if (is.list(selected)) {
                            prov <- if (is.list(selected$provenance)) {
                                selected$provenance
                            } else {
                                list()
                            }
                            if (is.null(prov$access)) {
                                prov$access <- "local_bundle"
                            }
                            selected$provenance <- prov
                        }
                        if (
                            is.list(selected) &&
                                identical(
                                    metadata[[i]]$elevation_source,
                                    "era5_geopotential"
                                ) &&
                                is.list(geopotential_info[[i]])
                        ) {
                            geo <- geopotential_info[[i]]
                            prov <- if (is.list(selected$provenance)) {
                                selected$provenance
                            } else {
                                list()
                            }
                            prov$geopotential <- list(
                                asset_sha256 = state__nonempty_chr1(
                                    geo$asset_sha256,
                                    default = NULL
                                ),
                                grid_lat = if (!is.null(geo$grid_lat)) {
                                    as.numeric(geo$grid_lat[[1L]])
                                } else {
                                    NULL
                                },
                                grid_lon = if (!is.null(geo$grid_lon)) {
                                    as.numeric(geo$grid_lon[[1L]])
                                } else {
                                    NULL
                                }
                            )
                            selected$provenance <- prov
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
                                "%Y-%m-%dT%H:%M:%SZ",
                                tz = "UTC"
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
