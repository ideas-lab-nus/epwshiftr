#' @include shift-stage.R source-reanalysis.R
NULL

# ERA reanalysis to CF weather input
# Translate public and method-declared frequency labels to the temporal bins
# that ERA normalization can construct from hourly source values.
# era__frequency_kind {{{
era__frequency_kind <- function(frequency) {
    checkmate::assert_string(frequency, min.chars = 1L)
    normalized <- tolower(frequency)
    if (normalized %in% c("hour", "1hr", "1hrpt")) {
        return(list(
            label = if (normalized == "hour") "1hr" else frequency,
            kind = "subdaily",
            hours = 1L,
            point = grepl("pt$", normalized)
        ))
    }
    if (grepl("^[0-9]+hr(pt)?$", normalized)) {
        hours <- as.integer(sub("hr.*$", "", normalized))
        return(list(
            label = frequency,
            kind = "subdaily",
            hours = hours,
            point = grepl("pt$", normalized)
        ))
    }
    if (normalized %in% c("day", "daily")) {
        return(list(label = "day", kind = "day", hours = 24L, point = FALSE))
    }
    if (normalized %in% c("mon", "month", "monthly")) {
        return(list(
            label = "mon",
            kind = "mon",
            hours = NA_integer_,
            point = FALSE
        ))
    }
    cli::cli_abort(
        "ERA normalization does not support frequency {.val {frequency}}."
    )
}
# }}}

# Resolve the observed-reference requirement from the canonical recipe rather
# than copying variable lists into the ERA provider adapter.
# reanalysis__requirement {{{
reanalysis__requirement <- function(recipe) {
    specification <- morpher__recipe_spec(recipe)
    requirement <- specification@required_inputs[["observed_reference"]]
    if (is.null(requirement)) {
        requirement <- specification@optional_inputs[["observed_reference"]]
    }
    requirement
}
# }}}

# Select one satisfiable observed variable alternative and preserve its method
# order so persisted plans do not change with provider response ordering.
# reanalysis__variables {{{
reanalysis__variables <- function(spec, recipe) {
    requirement <- reanalysis__requirement(recipe)
    if (is.null(requirement)) {
        return(character())
    }
    manifest <- era5__variable_manifest()
    supported <- manifest[get(spec@product) %in% TRUE, variable_id]
    alternatives <- requirement@variable_sets
    if (!length(alternatives)) {
        cli::cli_abort(
            "The observed-reference contract does not declare source variables."
        )
    }
    # An explicit provider selection may intentionally choose a later method
    # alternative, so satisfiability must be checked before applying the
    # registry's deterministic first-alternative preference.
    candidates <- Filter(
        function(variables) {
            variables <- as.character(variables)
            all(variables %in% supported) &&
                (is.null(spec@variables) || all(variables %in% spec@variables))
        },
        alternatives
    )
    selected <- if (length(candidates)) {
        as.character(candidates[[1L]])
    } else {
        NULL
    }
    if (is.null(selected)) {
        cli::cli_abort(
            "ERA5 cannot satisfy any observed-reference variable alternative for this method."
        )
    }
    if (!is.null(spec@variables)) {
        unknown <- setdiff(spec@variables, supported)
        if (length(unknown)) {
            cli::cli_abort(
                "ERA5 does not provide or derive selected CF variable(s): {.val {unknown}}."
            )
        }
        return(unique(c(selected, spec@variables)))
    }
    selected
}
# }}}

# Resolve variable-specific output frequencies from an explicit ERA override
# or the observed-reference role contract.
# reanalysis__frequencies {{{
reanalysis__frequencies <- function(spec, recipe, variables) {
    requirement <- reanalysis__requirement(recipe)
    if (!length(variables) || is.null(requirement)) {
        return(character())
    }
    supplied <- spec@frequency
    if (!is.null(supplied)) {
        supplied_names <- names(supplied)
        supplied <- as.character(unlist(supplied, use.names = TRUE))
        names(supplied) <- supplied_names
        if (is.null(names(supplied))) {
            return(stats::setNames(
                rep(supplied[[1L]], length(variables)),
                variables
            ))
        }
        missing <- setdiff(variables, names(supplied))
        if (length(missing)) {
            cli::cli_abort(
                "Variable-specific ERA5 frequencies are missing {.val {missing}}."
            )
        }
        return(supplied[variables])
    }

    mapped <- requirement@variable_frequencies
    output <- stats::setNames(rep(NA_character_, length(variables)), variables)
    for (variable in variables) {
        value <- mapped[[variable]]
        if (is.null(value)) {
            value <- requirement@frequencies
        }
        if (!length(value)) {
            cli::cli_abort(
                "Observed variable {.val {variable}} has no frequency contract."
            )
        }
        output[[variable]] <- as.character(value[[1L]])
    }
    output
}
# }}}

# Enumerate NetCDF variable names through the public RNetCDF inquiry API.
# era__netcdf_variables {{{
era__netcdf_variables <- function(handle) {
    info <- RNetCDF::file.inq.nc(handle)
    if (!info$nvars) {
        return(character())
    }
    vapply(
        0:(info$nvars - 1L),
        function(id) {
            RNetCDF::var.inq.nc(handle, id)$name
        },
        character(1L)
    )
}
# }}}

# Read an optional NetCDF attribute without masking errors from required
# coordinate or data reads.
# era__netcdf_attribute {{{
era__netcdf_attribute <- function(handle, variable, attribute, default = NULL) {
    tryCatch(
        RNetCDF::att.get.nc(handle, variable, attribute),
        error = function(error) default
    )
}
# }}}

# Read one NetCDF coordinate variable and retain a numeric vector. Coordinates
# with unsupported string encodings fail at the adapter boundary.
# era__netcdf_coordinate {{{
era__netcdf_coordinate <- function(handle, name) {
    value <- RNetCDF::var.get.nc(handle, name, collapse = TRUE)
    if (!is.numeric(value)) {
        cli::cli_abort(
            "ERA NetCDF coordinate {.val {name}} must be numeric."
        )
    }
    as.numeric(value)
}
# }}}

# Parse both current `time` and legacy `valid_time` CF axes while rejecting
# files that do not state a reproducible time unit.
# era__netcdf_time {{{
era__netcdf_time <- function(handle, names) {
    time_name <- intersect(c("time", "valid_time"), names)
    if (!length(time_name)) {
        cli::cli_abort("ERA NetCDF result does not contain a time coordinate.")
    }
    time_name <- time_name[[1L]]
    units <- era__netcdf_attribute(handle, time_name, "units")
    if (is.null(units) || !nzchar(as.character(units))) {
        cli::cli_abort("ERA NetCDF time coordinate does not declare CF units.")
    }
    calendar <- era__netcdf_attribute(
        handle,
        time_name,
        "calendar",
        default = "standard"
    )
    list(
        name = time_name,
        value = parse_cf_time(
            era__netcdf_coordinate(handle, time_name),
            as.character(units),
            as.character(calendar)
        )
    )
}
# }}}

# Select native ERA5 source points before temporal or psychrometric transforms.
# Nearest selection supports either coordinate-wise indexing (reference EPW) or
# 3D chord distance (CF adapter); interpolated methods require a complete 0.25-
# degree enclosing cell.
# era__grid_sources {{{
era__grid_sources <- function(
    latitude,
    longitude,
    site,
    method = "nearest",
    nearest_convention = c("coordinate_wise", "tunnel_dist")
) {
    checkmate::assert_choice(method, c("nearest", "idw", "bilinear", "mean"))
    nearest_convention <- match.arg(nearest_convention)
    if (identical(method, "nearest")) {
        if (identical(nearest_convention, "tunnel_dist")) {
            return(spatial__region_grid_sources(
                "nearest",
                latitude,
                longitude,
                site@lat,
                reanalysis__longitude(site@lon)
            ))
        }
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
# }}}

# Read at most four rectilinear points using bounded NetCDF hyperslab slicing.
# Extra non-time/non-spatial dimensions either abort (strict default) or
# collapse to the first finite slice in coordinate order per valid time.
# era__read_field {{{
era__read_field <- function(
    handle,
    variable,
    site,
    method = "nearest",
    nearest_convention = c("coordinate_wise", "tunnel_dist"),
    require_gregorian = TRUE,
    require_coordinates = TRUE,
    allow_extra_dims = FALSE
) {
    nearest_convention <- match.arg(nearest_convention)
    names <- era__netcdf_variables(handle)
    manifest <- era5__variable_manifest()
    aliases <- manifest$aliases[[match(variable, manifest$variable_id)]]
    found <- intersect(aliases, names)
    if (length(found) != 1L) {
        cli::cli_abort("Expected exactly one ERA5 field for {.val {variable}}.")
    }
    time <- era__netcdf_time(handle, names)
    if (isTRUE(require_gregorian)) {
        calendar <- as.character(era__netcdf_attribute(
            handle,
            time$name,
            "calendar",
            "standard"
        ))
        if (!calendar %in% c("standard", "gregorian", "proleptic_gregorian")) {
            cli::cli_abort("ERA5 reference EPW requires a Gregorian calendar.")
        }
    }
    lat_name <- intersect(c("latitude", "lat"), names)
    lon_name <- intersect(c("longitude", "lon"), names)
    if (
        length(lat_name) > 1L ||
            length(lon_name) > 1L ||
            (isTRUE(require_coordinates) &&
                (length(lat_name) != 1L || length(lon_name) != 1L))
    ) {
        cli::cli_abort(
            "ERA5 files must declare latitude and longitude coordinates."
        )
    }
    latitude <- if (length(lat_name) == 1L) {
        era__netcdf_coordinate(handle, lat_name)
    } else {
        as.numeric(site@lat)
    }
    longitude <- reanalysis__longitude(
        if (length(lon_name) == 1L) {
            era__netcdf_coordinate(handle, lon_name)
        } else {
            as.numeric(site@lon)
        }
    )
    if (any(!is.finite(c(latitude, longitude)))) {
        cli::cli_abort("Non-finite ERA5 grid coordinates.")
    }
    sources <- era__grid_sources(
        latitude,
        longitude,
        site,
        method = method,
        nearest_convention = nearest_convention
    )
    info <- RNetCDF::var.inq.nc(handle, found)
    if (!length(info$dimids) || collapse::allNA(info$dimids)) {
        cli::cli_abort("ERA5 field lacks its validity-time dimension.")
    }
    dims <- lapply(info$dimids, function(id) RNetCDF::dim.inq.nc(handle, id))
    dn <- vapply(dims, "[[", character(1L), "name")
    counts <- vapply(dims, function(x) as.integer(x$length), integer(1L))
    starts <- rep(1L, length(dn))
    # RNetCDF represents a scalar's dimids with NA, not integer(0).
    # Use ndims to distinguish a scalar coordinate from an unresolved axis.
    dimensions <- function(name) {
        if (!length(name)) {
            return(integer())
        }
        var_info <- RNetCDF::var.inq.nc(handle, name)
        if (var_info$ndims == 0L) integer() else var_info$dimids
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
    extra_indices <- integer(length(dn))
    n_extra <- 0L
    for (index in seq_along(dn)) {
        dimid <- info$dimids[[index]]
        if (dimid %in% lat_dims) {
            counts[[index]] <- 1L
        } else if (dimid %in% lon_dims) {
            counts[[index]] <- 1L
        } else if (index != ti && counts[[index]] != 1L) {
            if (!isTRUE(allow_extra_dims) || !identical(method, "nearest")) {
                cli::cli_abort(
                    "Ambiguous ERA5 dimension {.val {dn[[index]]}}; select one version/member first."
                )
            }
            n_extra <- n_extra + 1L
            extra_indices[[n_extra]] <- index
        }
    }
    extra_indices <- extra_indices[seq_len(n_extra)]
    if (length(extra_indices)) {
        # ERA5 results can retain two expver slices near the ERA5/ERA5T
        # boundary. Slice only the nearest point and pick the first finite
        # value in extra-coordinate order for each valid time.
        starts[info$dimids %in% lat_dims] <- sources$ind_lat[[1L]]
        starts[info$dimids %in% lon_dims] <- sources$ind_lon[[1L]]
        raw_slice <- RNetCDF::var.get.nc(
            handle,
            found,
            start = starts,
            count = counts,
            collapse = FALSE,
            unpack = TRUE
        )
        kept_dims <- sort(c(ti, extra_indices))
        dim(raw_slice) <- counts[kept_dims]
        time_pos <- match(ti, kept_dims)
        extra_pos <- setdiff(seq_along(kept_dims), time_pos)
        perm <- c(time_pos, extra_pos)
        if (!identical(perm, seq_along(kept_dims))) {
            raw_slice <- aperm(raw_slice, perm)
        }
        extra_names <- dn[kept_dims[extra_pos]]
        extra_coords <- lapply(seq_along(extra_names), function(k) {
            nm <- extra_names[[k]]
            if (nm %in% names) {
                era__netcdf_coordinate(handle, nm)
            } else {
                seq_len(counts[[kept_dims[extra_pos[[k]]]]])
            }
        })
        mat <- matrix(as.numeric(raw_slice), nrow = length(time$value))[,
            do.call(order, do.call(expand.grid, extra_coords)),
            drop = FALSE
        ]
        values <- rep(NA_real_, length(time$value))
        for (col_idx in seq_len(ncol(mat))) {
            need <- !is.finite(values)
            if (!any(need)) {
                break
            }
            fill <- need & is.finite(mat[, col_idx])
            values[fill] <- mat[fill, col_idx]
        }
    } else {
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
    }
    list(
        data = data.table::data.table(utc_time = time$value, value = values),
        units = as.character(era__netcdf_attribute(handle, found, "units", "")),
        variable = found,
        grid = if (identical(method, "nearest")) {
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
# }}}

# Read one requested ERA source field and select the nearest returned grid
# centre via bounded hyperslab slicing. The full CDS request may return a small
# cell while the ARCO-backed time-series service normally returns one point.
# era__read_netcdf {{{
era__read_netcdf <- function(path, source_variable, site) {
    checkmate::assert_string(path, min.chars = 1L)
    checkmate::assert_string(source_variable, min.chars = 1L)
    if (!file.exists(path)) {
        cli::cli_abort("ERA NetCDF result is missing: {.path {path}}.")
    }
    handle <- RNetCDF::open.nc(path)
    on.exit(RNetCDF::close.nc(handle), add = TRUE)
    field <- era__read_field(
        handle = handle,
        variable = source_variable,
        site = site,
        method = "nearest",
        nearest_convention = "tunnel_dist",
        require_gregorian = FALSE,
        require_coordinates = FALSE,
        allow_extra_dims = TRUE
    )
    data <- field$data[is.finite(field$data$value)]
    if (!nrow(data)) {
        cli::cli_abort(
            "ERA NetCDF result contains no finite {.val {source_variable}} values."
        )
    }
    data.table::setorderv(data, "utc_time")
    if (collapse::any_duplicated(data$utc_time)) {
        data <- data[!duplicated(data$utc_time)]
    }
    source_row <- field$grid_sources
    data.table::set(data, j = "grid_lat", value = source_row$grid_lat[[1L]])
    data.table::set(data, j = "grid_lon", value = source_row$grid_lon[[1L]])
    data.table::set(
        data,
        j = "grid_dist_km",
        value = source_row$grid_dist_km[[1L]]
    )
    list(
        data = data[],
        units = field$units,
        variable = field$variable,
        path = normalizePath(path, winslash = "/", mustWork = TRUE)
    )
}
# }}}

# Convert one raw ERA source field to the CF-compatible units consumed by
# existing weather method contracts. Accumulation-to-flux conversions require an
# explicit step_seconds from the caller or source$step_seconds (never guessed).
# era__convert_source {{{
era__convert_source <- function(source, source_variable, step_seconds = NULL) {
    data <- data.table::copy(source$data)
    step_seconds <- if (is.null(step_seconds)) {
        source$step_seconds
    } else {
        step_seconds
    }
    converted <- physical_units__convert_variable(
        value = data$value,
        units = source$units,
        variable = source_variable,
        step_seconds = step_seconds
    )
    data.table::set(data, j = "value", value = converted$value)
    data[]
}
# }}}

# Tightly bounded tolerances for ERA5 GRIB/NetCDF float32 packing resolution.
# Units are explicit per field:
# - tdps_above_tas: K (dew-point overshoot above dry-bulb temperature)
# - rsds_negative, fdir_negative, rlds_negative, fdir_above_rsds: W/m^2
# - clt_bounds: cloud-cover fraction [0, 1] (scaled by clt_scale for %)
# - pr_negative: mm (= kg/m^2) per hourly step (scaled by pr_scale for flux)
# Violations exceeding these bounds are left untouched so downstream validation
# aborts strictly.
ERA_PACKING_TOLERANCES <- list(
    tdps_above_tas = 0.01,
    rsds_negative = 1e-3,
    fdir_negative = 1e-3,
    rlds_negative = 1e-3,
    fdir_above_rsds = 1e-3,
    clt_bounds = 1e-6,
    pr_negative = 1e-6
)

# Return a copy of an hourly ERA5 table with tiny float32/GRIB packing artefacts
# clamped within ERA_PACKING_TOLERANCES, together with per-field audit counts
# and maximum deltas. Callers supply unit scales for cloud cover (clt_scale = 1
# for [0, 1] fraction or 100 for [0, 100]%) and precipitation (pr_scale = 1 for
# mm/step or 1 / step_seconds for kg m-2 s-1). Values exceeding tolerances are
# preserved untouched so strict physical validation aborts downstream.
# era__sanitize_packing_table {{{
era__sanitize_packing_table <- function(data, clt_scale = 1, pr_scale = 1) {
    out <- data.table::copy(data)
    data.table::setDT(out)
    tol <- ERA_PACKING_TOLERANCES
    zero_audit <- list(hours = 0L, max_delta = 0)
    clamp_nonneg <- function(col, limit) {
        if (!col %in% names(out)) {
            return(zero_audit)
        }
        vals <- out[[col]]
        idx <- collapse::whichv(
            is.finite(vals) & vals < 0 & vals >= -limit,
            TRUE
        )
        if (!length(idx)) {
            return(zero_audit)
        }
        max_delta <- max(-vals[idx])
        data.table::set(out, i = idx, j = col, value = 0)
        list(hours = as.integer(length(idx)), max_delta = max_delta)
    }
    clamp_above <- function(col, cap_col, limit) {
        if (!all(c(col, cap_col) %in% names(out))) {
            return(zero_audit)
        }
        vals <- out[[col]]
        caps <- out[[cap_col]]
        delta <- vals - caps
        idx <- collapse::whichv(
            is.finite(vals) & is.finite(caps) & delta > 0 & delta <= limit,
            TRUE
        )
        if (!length(idx)) {
            return(zero_audit)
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

    clt_audit <- zero_audit
    if ("clt" %in% names(out)) {
        clt_vals <- out$clt
        clt_tol <- tol$clt_bounds * clt_scale
        idx_low <- collapse::whichv(
            is.finite(clt_vals) & clt_vals < 0 & clt_vals >= -clt_tol,
            TRUE
        )
        idx_high <- collapse::whichv(
            is.finite(clt_vals) &
                clt_vals > clt_scale &
                clt_vals <= clt_scale + clt_tol,
            TRUE
        )
        clt_max <- 0
        if (length(idx_low)) {
            clt_max <- max(clt_max, max(-clt_vals[idx_low]))
            data.table::set(out, i = idx_low, j = "clt", value = 0)
        }
        if (length(idx_high)) {
            clt_max <- max(clt_max, max(clt_vals[idx_high] - clt_scale))
            data.table::set(out, i = idx_high, j = "clt", value = clt_scale)
        }
        clt_audit <- list(
            hours = as.integer(length(idx_low) + length(idx_high)),
            max_delta = clt_max
        )
    }

    pr_audit <- clamp_nonneg("pr", tol$pr_negative * pr_scale)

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
# }}}

# Format an info diagnostic whenever hourly ERA5 packing sanitization clamped
# one or more float32 quantization artefacts; returns NULL when untouched.
# reanalysis__packing_diagnostic {{{
reanalysis__packing_diagnostic <- function(adjustments) {
    if (is.null(adjustments) || !is.list(adjustments)) {
        return(NULL)
    }
    hit_names <- names(adjustments)[vapply(
        adjustments,
        function(x) is.list(x) && isTRUE(x$hours > 0L),
        logical(1L)
    )]
    if (!length(hit_names)) {
        return(NULL)
    }
    parts <- vapply(
        hit_names,
        function(nm) {
            sprintf(
                "%s (%d h, max %.2e)",
                nm,
                as.integer(adjustments[[nm]]$hours),
                as.numeric(adjustments[[nm]]$max_delta)
            )
        },
        character(1L)
    )
    shift_stage__diagnostic(
        "observed reference",
        "info",
        "reanalysis_packing_tolerance_clamped",
        sprintf(
            "Clamped ERA5 float32 packing noise within documented tolerances: %s.",
            paste(parts, collapse = "; ")
        ),
        action = "Values exceeding packing tolerances are still rejected strictly."
    )
}
# }}}

# Combine primitive ERA source fields, sanitize bounded float32 packing noise,
# validate physical bounds strictly, and derive the canonical humidity and wind
# variables required by weather transformations.
# era__canonical_hourly {{{
era__canonical_hourly <- function(raw, variables, step_seconds = 3600) {
    step_check <- physical_units__validate_step(
        step_seconds,
        context = "hourly ERA normalization"
    )
    if (!isTRUE(step_check$ok)) {
        cli::cli_abort("{step_check$message}")
    }
    if ("rsdsdiff" %in% variables) {
        era__validate_diffuse_sources(raw)
    }
    converted <- lapply(names(raw), function(variable) {
        data <- era__convert_source(
            raw[[variable]],
            variable,
            step_seconds = step_check$value
        )
        # Full ERA5 single-level radiation is labelled by interval end in
        # either energy or hourly-mean flux units. Align both representations
        # to interval starts before matching instantaneous reference fields.
        if (
            "rsdsdiff" %in% variables && variable %in% c("rsds", "fdir", "rlds")
        ) {
            data.table::set(data, j = "utc_time", value = data$utc_time - 3600)
        }
        data.table::setnames(data, "value", variable)
        collapse::get_vars(data, c("utc_time", variable))
    })
    names(converted) <- names(raw)
    common <- if (length(converted) == 1L) {
        data.table::copy(converted[[1L]]) |> data.table::setDT()
    } else if (
        !collapse::any_duplicated(converted[[1L]]$utc_time) &&
            all(vapply(
                converted[-1L],
                function(d) identical(d$utc_time, converted[[1L]]$utc_time),
                logical(1L)
            ))
    ) {
        out_dt <- do.call(
            collapse::add_vars,
            c(
                list(converted[[1L]]),
                unname(lapply(converted[-1L], collapse::get_vars, 2L))
            )
        ) |>
            data.table::copy() |>
            data.table::setDT()
        data.table::setorderv(out_dt, "utc_time")
        out_dt
    } else {
        out_dt <- Reduce(
            function(left, right) {
                collapse::join(
                    left,
                    right,
                    on = "utc_time",
                    how = "inner",
                    multiple = TRUE,
                    sort = FALSE,
                    verbose = 0L
                )
            },
            converted
        ) |>
            data.table::copy() |>
            data.table::setDT()
        data.table::setorderv(out_dt, "utc_time")
        out_dt
    }
    if (!nrow(common)) {
        cli::cli_abort("ERA source fields have no common timestamps.")
    }
    first_grid <- raw[[1L]]$data
    grid_lat <- first_grid$grid_lat[[1L]]
    grid_lon <- first_grid$grid_lon[[1L]]
    grid_dist_km <- first_grid$grid_dist_km[[1L]]

    sanitized <- era__sanitize_packing_table(
        common,
        clt_scale = 100,
        pr_scale = 1 / step_check$value
    )
    common <- sanitized$data

    # Enforce strict physical bounds on every present column after packing
    # sanitization so above-tolerance violations never slip into daily/monthly
    # aggregation or humidity derivation.
    if ("rsdsdiff" %in% variables) {
        # Subtraction is valid only for matched horizontal interval means.
        diffuse <- common$rsds - common$fdir
        if (
            any(!is.finite(diffuse)) ||
                any(diffuse < 0) ||
                any(common$fdir < 0) ||
                any(common$rsds < 0)
        ) {
            cli::cli_abort(
                "ERA5 shortwave fields contain invalid negative flux or FDIR exceeds SSRD."
            )
        }
        data.table::set(common, j = "rsdsdiff", value = diffuse)
    } else if (
        ("rsds" %in%
            names(common) &&
            any(is.finite(common$rsds) & common$rsds < 0)) ||
            ("fdir" %in%
                names(common) &&
                any(is.finite(common$fdir) & common$fdir < 0))
    ) {
        cli::cli_abort(
            "ERA5 shortwave fields contain invalid negative flux or FDIR exceeds SSRD."
        )
    }
    if (
        "rlds" %in%
            names(common) &&
            any(is.finite(common$rlds) & common$rlds < 0)
    ) {
        cli::cli_abort(
            "ERA5 longwave radiation contains invalid negative flux."
        )
    }
    if ("pr" %in% names(common) && any(is.finite(common$pr) & common$pr < 0)) {
        cli::cli_abort("ERA5 precipitation contains invalid negative values.")
    }
    if (
        "clt" %in%
            names(common) &&
            any(is.finite(common$clt) & (common$clt < 0 | common$clt > 100))
    ) {
        cli::cli_abort("ERA5 cloud cover is outside [0, 100]%.")
    }
    if (
        all(c("tdps", "tas") %in% names(common)) &&
            any(
                is.finite(common$tdps) &
                    is.finite(common$tas) &
                    common$tdps > common$tas
            )
    ) {
        cli::cli_abort(
            "ERA5 dew point temperature exceeds air temperature beyond packing tolerance."
        )
    }

    if (any(c("hurs", "huss") %in% variables)) {
        # tdps <= tas has been strictly validated above; pmin(100, ...) only
        # guards sub-ULP rounding when tdps == tas.
        relative <- pmin(
            100,
            pmax(
                0,
                100 *
                    exp(
                        epwphys__psychro_ln_pws(common$tdps - 273.15) -
                            epwphys__psychro_ln_pws(common$tas - 273.15)
                    )
            )
        )
        if ("hurs" %in% variables) {
            data.table::set(common, j = "hurs", value = relative)
        }
        if ("huss" %in% variables) {
            data.table::set(
                common,
                j = "huss",
                value = epwphys__huss_from_rh_si(
                    common$tas - 273.15,
                    relative,
                    common$ps
                )
            )
        }
    }
    if ("sfcWind" %in% variables) {
        data.table::set(
            common,
            j = "sfcWind",
            value = sqrt(common$uas^2 + common$vas^2)
        )
    }
    # Daily extrema are derived later from the hourly temperature field.
    for (variable in intersect(c("tasmin", "tasmax"), variables)) {
        data.table::set(common, j = variable, value = common$tas)
    }
    missing <- setdiff(variables, names(common))
    if (length(missing)) {
        cli::cli_abort(
            "ERA normalization did not produce CF variable(s): {.val {missing}}."
        )
    }
    list(
        data = collapse::get_vars(common, c("utc_time", variables)) |>
            data.table::copy() |>
            data.table::setDT(),
        grid = list(
            lon = grid_lon,
            lat = grid_lat,
            distance_km = grid_dist_km,
            elevation_m = NA_real_
        ),
        adjustments = sanitized$adjustments
    )
}
# }}}

# Require the same complete hourly accumulation intervals and grid cell before
# subtracting ERA5 SSRD and FDIR. A missing timestamp must never be inner-joined
# away or interpreted as a longer accumulation interval.
era__validate_diffuse_sources <- function(raw) {
    if (!all(c("rsds", "fdir") %in% names(raw))) {
        cli::cli_abort("ERA5 diffuse radiation requires both SSRD and FDIR.")
    }
    global <- raw$rsds$data
    direct <- raw$fdir$data
    keys <- c("utc_time", "grid_lat", "grid_lon")
    if (
        !all(keys %in% names(global)) ||
            !all(keys %in% names(direct)) ||
            !identical(
                global[, keys, with = FALSE],
                direct[, keys, with = FALSE]
            ) ||
            nrow(global) < 2L ||
            any(diff(as.numeric(global$utc_time)) != 3600)
    ) {
        cli::cli_abort(
            "ERA5 SSRD and FDIR must have identical complete hourly intervals and grid coordinates."
        )
    }
    for (variable in c("rsds", "fdir")) {
        unit_canon <- physical_units__alias(raw[[variable]]$units)
        if (is.na(unit_canon) || !unit_canon %in% c("J/m^2", "W/m^2")) {
            cli::cli_abort("ERA5 shortwave units must be J m-2 or W m-2.")
        }
    }
    invisible(TRUE)
}

# Resolve the fixed standard-time offset that defines calendar aggregation for
# one EPW site. This value also participates in persistent reanalysis IDs.
# era__site_timezone {{{
era__site_timezone <- function(site) {
    epw <- shift_spec__resolve_epw(site)
    morpher__epw_location_numeric(
        epw,
        c("time_zone", "timezone", "N4_time_zone"),
        default = 0
    )
}
# }}}

# Convert UTC hourly data to the EPW fixed standard offset before any daily or
# monthly grouping, then attach the same CF coordinate columns used by CMIP6.
# era__aggregate_variable {{{
era__aggregate_variable <- function(
    data,
    variable,
    frequency,
    timezone,
    years,
    lon,
    lat
) {
    specification <- era__frequency_kind(frequency)
    local_seconds <- as.numeric(data$utc_time) + timezone * 3600
    values <- data[[variable]]
    agg_fn <- if (identical(variable, "tasmin")) {
        collapse::fmin
    } else if (identical(variable, "tasmax")) {
        collapse::fmax
    } else {
        collapse::fmean
    }

    if (!length(local_seconds)) {
        agg_sec <- numeric(0L)
        agg_val <- numeric(0L)
    } else if (identical(specification$kind, "subdaily")) {
        if (isTRUE(specification$point)) {
            hour <- as.integer((local_seconds %% 86400) %/% 3600)
            keep_pt <- collapse::whichv(hour %% specification$hours, 0L)
            agg_sec <- local_seconds[keep_pt]
            agg_val <- values[keep_pt]
        } else {
            block_seconds <- specification$hours * 3600
            block <- floor(local_seconds / block_seconds)
            g <- collapse::GRP(
                block,
                sort = TRUE,
                return.groups = FALSE,
                return.order = FALSE
            )
            agg_sec <- collapse::fmin(
                local_seconds,
                g,
                use.g.names = FALSE,
                na.rm = FALSE
            )
            agg_val <- agg_fn(values, g, use.g.names = FALSE, na.rm = TRUE)
        }
    } else if (identical(specification$kind, "day")) {
        day_id <- as.integer(floor(local_seconds / 86400))
        g <- collapse::GRP(
            day_id,
            sort = TRUE,
            return.groups = TRUE,
            return.order = FALSE
        )
        agg_sec <- as.numeric(g$groups[[1L]]) * 86400 + 43200
        agg_val <- agg_fn(values, g, use.g.names = FALSE, na.rm = TRUE)
    } else {
        day_id <- as.integer(floor(local_seconds / 86400))
        ym_parts <- cf_time_gregorian_offset2date(day_id + 719163L)
        ym <- ym_parts$year * 12L + (ym_parts$month - 1L)
        g <- collapse::GRP(
            ym,
            sort = TRUE,
            return.groups = TRUE,
            return.order = FALSE
        )
        ym_g <- g$groups[[1L]]
        g_year <- ym_g %/% 12L
        g_month <- ym_g %% 12L + 1L
        agg_sec <- as.numeric(
            cf_time_gregorian_date2offset(list(
                year = g_year,
                month = g_month,
                day = rep.int(15L, length(g_year))
            )) -
                719163L
        ) *
            86400 +
            43200
        agg_val <- agg_fn(values, g, use.g.names = FALSE, na.rm = TRUE)
    }

    if (length(agg_sec)) {
        agg_year <- cf_time_gregorian_offset2date(
            as.integer(floor(agg_sec / 86400)) + 719163L
        )$year
        keep <- agg_year %iin% as.integer(years)
        keep <- keep[is.finite(agg_val[keep])]
        agg_sec <- agg_sec[keep]
        agg_val <- agg_val[keep]
    }
    output_time <- as.POSIXct(agg_sec, origin = "1970-01-01", tz = "UTC")
    fields <- as.POSIXlt(output_time, tz = "UTC")
    calendar_fields <- collapse::qDF(list(
        year = fields$year + 1900L,
        month = fields$mon + 1L,
        day = fields$mday,
        hour = fields$hour,
        minute = fields$min,
        second = fields$sec
    ))
    coordinates <- cf_time__coordinates(calendar_fields, "standard")
    n_out <- length(output_time)
    unit_val <- era5__variable_manifest()[
        variable_id == variable,
        units
    ][[1L]]
    output <- data.table::data.table(
        variable_id = rep.int(variable, n_out),
        frequency = rep.int(specification$label, n_out),
        time = output_time,
        lon = rep.int(lon, n_out),
        lat = rep.int(lat, n_out),
        units = rep.int(unit_val, n_out),
        time_basis = rep.int("epw_local_standard", n_out),
        utc_offset_hours = rep.int(timezone, n_out),
        value = as.numeric(agg_val)
    )
    for (name in names(coordinates)) {
        data.table::set(output, j = name, value = coordinates[[name]])
    }
    data.table::setcolorder(
        output,
        c(
            "variable_id",
            "frequency",
            "time",
            CF_TIME_COORDINATE_COLUMNS,
            "lon",
            "lat",
            "units",
            "time_basis",
            "utc_offset_hours",
            "value"
        )
    )
    output[]
}
# }}}

# Normalize all requested variables and frequencies to the long CF weather
# representation consumed by ShiftClimate and EpwMorpher.
# era__normalize {{{
era__normalize <- function(raw, variables, frequencies, site, years) {
    hourly <- era__canonical_hourly(raw, variables)
    timezone <- era__site_timezone(site)
    rows <- lapply(variables, function(variable) {
        era__aggregate_variable(
            hourly$data,
            variable = variable,
            frequency = frequencies[[variable]],
            timezone = timezone,
            years = years,
            lon = site@lon,
            lat = site@lat
        )
    })
    list(
        data = data.table::rbindlist(rows, use.names = TRUE, fill = TRUE),
        grid = hourly$grid,
        timezone = timezone,
        adjustments = hourly$adjustments
    )
}
# }}}

# All references use the current identity generation; existing v1 caches are
# intentionally invalidated, including references without diffuse radiation.
# Build stable provider, file, and plan IDs before network access so complete
# observed references can be resumed without submitting another CDS job.
# reanalysis__identities {{{
reanalysis__identities <- function(
    spec,
    site,
    variables,
    frequencies,
    access,
    timezone = NULL,
    extraction_method = "nearest"
) {
    if (is.null(timezone)) {
        timezone <- era__site_timezone(site)
    }
    hash_args <- list(
        "reanalysis-v2-interval-start",
        spec@dataset,
        spec@product,
        paste(spec@years, collapse = ","),
        site@id,
        reanalysis__longitude(site@lon),
        site@lat,
        timezone,
        paste(names(frequencies), frequencies, sep = "=", collapse = ";"),
        access
    )
    if (!identical(extraction_method, "nearest")) {
        hash_args <- c(hash_args, list(extraction_method))
    }
    request_id <- do.call(state__hash, hash_args)
    file_keys <- stats::setNames(
        vapply(
            variables,
            function(variable) {
                state__hash("reanalysis-file-v1", request_id, variable)
            },
            character(1L)
        ),
        variables
    )
    plan_ids <- stats::setNames(
        vapply(
            variables,
            function(variable) {
                state__hash(
                    "reanalysis-plan-v1",
                    request_id,
                    file_keys[[variable]],
                    variable,
                    frequencies[[variable]]
                )
            },
            character(1L)
        ),
        variables
    )
    list(query_id = request_id, file_keys = file_keys, plan_ids = plan_ids)
}
# }}}

# Verify that every requested extraction plan has un-pruned extraction_result
# rows and intact extract artifacts on disk matching catalog sizes/checksums.
# reanalysis__plans_artifacts_valid {{{
reanalysis__plans_artifacts_valid <- function(store, plan_ids) {
    plan_ids <- collapse::funique(state__chr_nonempty(plan_ids), sort = FALSE)
    if (!length(plan_ids)) {
        return(list(ok = FALSE, results = NULL))
    }
    conn <- store__conn(store)
    existing_res <- store_catalog__read_in(
        conn,
        "extraction_result",
        "plan_id",
        plan_ids
    )
    existing_res <- store_catalog__normalize_storage_state(
        existing_res,
        default_state = "internal",
        include_export = FALSE
    )
    if (
        !nrow(existing_res) ||
            !all(plan_ids %in% existing_res[["plan_id"]]) ||
            any(existing_res[["storage_state"]] == "pruned")
    ) {
        return(list(ok = FALSE, results = NULL))
    }
    art_ids <- state__chr_nonempty(existing_res[["artifact_id"]])
    if (length(art_ids) != nrow(existing_res)) {
        return(list(ok = FALSE, results = NULL))
    }
    uniq_aids <- collapse::funique(art_ids, sort = FALSE)
    val <- tryCatch(
        store$validate(artifact_id = uniq_aids),
        error = function(error) NULL
    )
    if (
        is.null(val) ||
            !nrow(val) ||
            !all(uniq_aids %in% val[["artifact_id"]]) ||
            any(val[["status"]] == "pruned") ||
            !all(val[["exists"]] %in% TRUE) ||
            !all(val[["size_ok"]] %in% TRUE) ||
            !all(val[["checksum_ok"]] %in% TRUE)
    ) {
        return(list(ok = FALSE, results = NULL))
    }
    rel_paths <- state__chr_nonempty(existing_res[["output_path"]])
    if (length(rel_paths) != nrow(existing_res)) {
        return(list(ok = FALSE, results = NULL))
    }
    abs_paths <- vapply(
        collapse::funique(rel_paths, sort = FALSE),
        store_abs_path,
        character(1L),
        root = store$path,
        USE.NAMES = FALSE
    )
    if (
        !length(abs_paths) ||
            !all(file.exists(abs_paths) & !dir.exists(abs_paths))
    ) {
        return(list(ok = FALSE, results = NULL))
    }
    list(ok = TRUE, results = existing_res, abs_paths = abs_paths)
}
# }}}

# Restore a complete provider-normalized reference without reading or
# downloading its raw ERA files again.
# reanalysis__existing_climate {{{
reanalysis__existing_climate <- function(
    store,
    spec,
    site,
    periods,
    variables,
    frequencies,
    access,
    identities
) {
    coverage <- tryCatch(
        store$coverage(plan_id = unname(identities$plan_ids)),
        error = function(error) data.table::data.table()
    )
    if (
        nrow(coverage) != length(identities$plan_ids) ||
            !all(coverage$complete %in% TRUE)
    ) {
        return(NULL)
    }
    art_check <- reanalysis__plans_artifacts_valid(
        store,
        unname(identities$plan_ids)
    )
    if (!isTRUE(art_check$ok)) {
        return(NULL)
    }
    shift_stage__new(
        ShiftClimate,
        "climate",
        store_path = store$path,
        ids = list(
            query_id = identities$query_id,
            plan_id = unname(identities$plan_ids)
        ),
        meta = list(
            site = site,
            periods = periods,
            variables = variables,
            coverage = coverage,
            source = spec,
            access = access,
            reused = TRUE
        ),
        diagnostics = shift_stage__diagnostics_from_coverage(coverage)
    )
}
# }}}

# Construct one full-width file catalog row for provider-normalized source data
# so existing ShiftClimate joins and artifact inspectors remain reusable.
# reanalysis__file_row {{{
reanalysis__file_row <- function(
    store,
    spec,
    variable,
    frequency,
    dataset_id,
    path,
    artifact_id,
    identities,
    grid,
    data,
    checksum = NULL
) {
    now <- state__now_utc()
    file_key <- identities$file_keys[[variable]]
    path_abs <- store_abs_path(path, store$path)
    root_prefix <- paste0(sub("/+$", "", store_normalize_path(store$path)), "/")
    local_path <- if (startsWith(path_abs, root_prefix)) {
        store_rel_path(path, store$path)
    } else {
        NA_character_
    }
    file_checksum <- if (
        !is.null(checksum) && !is.na(checksum) && nzchar(checksum)
    ) {
        as.character(checksum)
    } else {
        store_hash_file(path, "sha256")
    }
    data.frame(
        file_key = file_key,
        query_id = identities$query_id,
        esgf_id = NA_character_,
        dataset_id = dataset_id,
        master_id = NA_character_,
        instance_id = sprintf("%s.%s", spec@dataset, variable),
        version = toupper(spec@dataset),
        title = sprintf("%s %s", toupper(spec@dataset), variable),
        filename = basename(path),
        tracking_id = NA_character_,
        checksum = file_checksum,
        checksum_type = "sha256",
        size = as.numeric(file.info(path)$size),
        latest = TRUE,
        replica = FALSE,
        retracted = FALSE,
        deprecated = FALSE,
        data_node = "cds.climate.copernicus.eu",
        activity_id = "reanalysis",
        institution_id = "ECMWF",
        source_id = toupper(spec@dataset),
        experiment_id = "observation",
        variant_label = "reanalysis",
        frequency = frequency,
        table_id = dataset_id,
        variable_id = variable,
        grid_label = sprintf("%.3f_%.3f", grid$lat, grid$lon),
        datetime_start = min(data$time),
        datetime_end = max(data$time),
        actual_time_start = min(data$time),
        actual_time_end = max(data$time),
        url_opendap = NA_character_,
        url_download = NA_character_,
        local_path = local_path,
        local_artifact_id = artifact_id,
        created_at = now,
        stringsAsFactors = FALSE
    )
}
# }}}

# Compute a deterministic SHA-256 lineage fingerprint across every contributing
# source variable and partition/file for a normalized reanalysis output variable.
# Prefers stable original asset SHA-256 digests when present so cold NetCDF
# ingestion and warm hourly Parquet cache reads share one provenance identity.
# reanalysis__source_lineage {{{
reanalysis__source_lineage <- function(raw, source_variables) {
    svs <- sort(unique(as.character(source_variables)))
    per_var <- stats::setNames(vector("list", length(svs)), svs)
    path_hashes <- character()
    for (sv in svs) {
        src <- raw[[sv]]
        if (is.null(src)) {
            per_var[[sv]] <- character()
            next
        }
        asset_hashes <- if (!is.null(src$asset_sha256)) {
            sort(unique(tolower(state__chr_nonempty(src$asset_sha256))))
        } else {
            character()
        }
        if (length(asset_hashes) > 0L) {
            per_var[[sv]] <- asset_hashes
            next
        }
        p_vec <- collapse::funique(
            state__chr_nonempty(c(src$parquet_paths, src$path)),
            sort = FALSE
        )
        if (!length(p_vec)) {
            per_var[[sv]] <- character()
            next
        }
        hashes <- character(length(p_vec))
        for (i in seq_along(p_vec)) {
            p_i <- p_vec[[i]]
            h_i <- if (p_i %in% names(path_hashes)) {
                path_hashes[[p_i]]
            } else if (file.exists(p_i) && !dir.exists(p_i)) {
                val <- tolower(store_hash_file(p_i, "sha256"))
                path_hashes[[p_i]] <- val
                val
            } else {
                NA_character_
            }
            hashes[[i]] <- h_i
        }
        per_var[[sv]] <- sort(unique(state__chr_nonempty(hashes)))
    }
    parts <- vapply(
        svs,
        function(sv) paste0(sv, "=", paste(per_var[[sv]], collapse = ",")),
        character(1L),
        USE.NAMES = FALSE
    )
    list(
        fingerprint = state__hash(
            "era5-source-lineage-v1",
            paste(parts, collapse = "|")
        ),
        sources = per_var,
        path_hashes = path_hashes
    )
}
# }}}

# Normalize candidate reanalysis extract rows identically to
# store_extract__write_partitions() so reuse checks compare exact output
# payloads before deciding whether retained Parquet partitions remain valid.
# reanalysis__prepare_extract_rows {{{
reanalysis__prepare_extract_rows <- function(rows, row_meta) {
    dt <- data.table::copy(data.table::as.data.table(rows))
    for (col in names(row_meta)) {
        data.table::set(dt, j = col, value = row_meta[[col]])
    }
    partition_year <- if ("cf_year" %in% names(dt)) {
        as.integer(dt$cf_year)
    } else {
        as.integer(format(dt$time, "%Y", tz = "UTC"))
    }
    data.table::set(dt, j = "year", value = partition_year)
    if (nrow(dt) && anyNA(dt$year)) {
        dt <- collapse::ss(
            dt,
            collapse::whichNA(dt$year, invert = TRUE),
            check = FALSE
        )
    }
    order_cols <- intersect(c("year", "time"), names(dt))
    if (nrow(dt) && length(order_cols)) {
        data.table::setorderv(dt, order_cols)
    }
    dt
}
# }}}

# Verify that validated on-disk Parquet extract rows match expected newly
# normalized extract rows column-for-column (ignoring caller query_id).
# reanalysis__extract_payload_matches {{{
reanalysis__extract_payload_matches <- function(existing_dt, expected_dt) {
    if (!is.data.frame(existing_dt) || !is.data.frame(expected_dt)) {
        return(FALSE)
    }
    if (nrow(existing_dt) != nrow(expected_dt)) {
        return(FALSE)
    }
    exp_names <- names(expected_dt)
    if (!setequal(names(existing_dt), exp_names)) {
        return(FALSE)
    }
    if (!nrow(expected_dt)) {
        return(TRUE)
    }
    ex <- data.table::copy(data.table::as.data.table(existing_dt))
    order_cols <- intersect(c("year", "time"), exp_names)
    if (length(order_cols)) {
        data.table::setorderv(ex, order_cols)
    }
    cmp_cols <- setdiff(exp_names, "query_id")
    for (col in cmp_cols) {
        a <- ex[[col]]
        b <- expected_dt[[col]]
        na_a <- is.na(a)
        na_b <- is.na(b)
        if (!identical(na_a, na_b)) {
            return(FALSE)
        }
        if (all(na_a)) {
            next
        }
        keep <- !na_a
        if (inherits(a, "POSIXt") || inherits(b, "POSIXt")) {
            ta <- as.numeric(as.POSIXct(a[keep], tz = "UTC"))
            tb <- as.numeric(as.POSIXct(b[keep], tz = "UTC"))
            if (
                !isTRUE(all.equal(
                    ta,
                    tb,
                    tolerance = 1e-6,
                    check.attributes = FALSE
                ))
            ) {
                return(FALSE)
            }
        } else if (is.numeric(a) && is.numeric(b)) {
            if (
                !isTRUE(all.equal(
                    as.numeric(a[keep]),
                    as.numeric(b[keep]),
                    tolerance = 1e-12,
                    check.attributes = FALSE
                ))
            ) {
                return(FALSE)
            }
        } else {
            if (!identical(as.character(a[keep]), as.character(b[keep]))) {
                return(FALSE)
            }
        }
    }
    TRUE
}
# }}}

# Return TRUE only when an existing ERA5 extract partition has complete
# coverage, valid un-pruned extract artifacts on disk, and on-disk Parquet
# payload matching the newly normalized extract rows.
# reanalysis__extract_reusable {{{
reanalysis__extract_reusable <- function(
    store,
    plan_id,
    expected_rows
) {
    existing_cov <- tryCatch(
        store$coverage(plan_id = plan_id),
        error = function(error) data.table::data.table()
    )
    if (nrow(existing_cov) != 1L || !isTRUE(existing_cov$complete[[1L]])) {
        return(FALSE)
    }
    art_check <- reanalysis__plans_artifacts_valid(store, plan_id)
    if (!isTRUE(art_check$ok)) {
        return(FALSE)
    }
    conn <- store__conn(store)
    abs_paths <- art_check$abs_paths
    sql_paths <- paste(ddb_literal(conn, abs_paths), collapse = ", ")
    existing_dt <- tryCatch(
        ddb_query(
            conn,
            sprintf(
                "SELECT * FROM read_parquet([%s], hive_partitioning = false)",
                sql_paths
            )
        ),
        error = function(error) NULL
    )
    reanalysis__extract_payload_matches(existing_dt, expected_rows)
}
# }}}

# Persist normalized reanalysis rows through the same plan/result/artifact
# tables and Parquet writer used by CMIP6 extraction.
# reanalysis__persist {{{
reanalysis__persist <- function(
    store,
    spec,
    site,
    periods,
    normalized,
    variables,
    frequencies,
    access,
    dataset_id,
    raw,
    identities,
    overwrite = FALSE,
    extraction_method = "nearest",
    resume = TRUE
) {
    store__check_open(store)
    n_vars <- length(variables)
    plan_ids <- character(n_vars)
    reused_var <- rep.int(FALSE, n_vars)
    jobs <- stats::setNames(vector("list", n_vars), variables)
    file_rows <- vector("list", n_vars)
    plan_rows <- vector("list", n_vars)
    result_rows <- vector("list", n_vars)
    grid_source_rows <- vector("list", n_vars)
    prep_rows <- vector("list", n_vars)
    lineages <- vector("list", n_vars)
    src_vars_list <- vector("list", n_vars)
    sources_list <- vector("list", n_vars)
    priv <- store__private(store)

    # Pass 1: preflight reuse eligibility and overwrite conflicts across all
    # variables before publishing any Parquet or artifact rows so a conflict on
    # a later variable never leaves earlier variables partially materialized.
    for (idx in seq_along(variables)) {
        variable <- variables[[idx]]
        source_variables <- era5__source_variables(variable, spec@product)
        source_variable <- source_variables[[1L]]
        source <- raw[[source_variable]]
        file_key <- identities$file_keys[[variable]]
        rows <- normalized$data[normalized$data$variable_id == variable]
        now <- state__now_utc()
        plan <- data.frame(
            plan_id = identities$plan_ids[[variable]],
            query_id = identities$query_id,
            file_key = file_key,
            site_id = site@id,
            variable_id = variable,
            lon = site@lon,
            lat = site@lat,
            method = extraction_method,
            time_start = min(rows$time),
            time_stop = max(rows$time),
            status = "done",
            available_time_count = data.table::uniqueN(rows$time),
            attempt_count = 1L,
            last_error = NA_character_,
            created_at = now,
            updated_at = now,
            stringsAsFactors = FALSE
        )
        grid_label <- sprintf(
            "%.3f_%.3f",
            normalized$grid$lat,
            normalized$grid$lon
        )
        row_meta <- list(
            plan_id = plan$plan_id[[1L]],
            file_key = file_key,
            query_id = identities$query_id,
            site_id = site@id,
            source_id = toupper(spec@dataset),
            experiment_id = "observation",
            variant_label = "reanalysis",
            table_id = dataset_id,
            variable = variable,
            grid_label = grid_label,
            method = extraction_method
        )
        prepared_rows <- reanalysis__prepare_extract_rows(rows, row_meta)
        can_reuse <- isTRUE(resume) &&
            !isTRUE(overwrite) &&
            reanalysis__extract_reusable(
                store = store,
                plan_id = plan$plan_id[[1L]],
                expected_rows = prepared_rows
            )
        plan_ids[[idx]] <- plan$plan_id
        jobs[[idx]] <- unname(vapply(
            raw[source_variables],
            function(value) as.character(value$request_id),
            character(1L)
        ))
        if (isTRUE(can_reuse)) {
            reused_var[[idx]] <- TRUE
            next
        }

        lineage <- reanalysis__source_lineage(raw, source_variables)
        cached_sha <- if (source$path %in% names(lineage$path_hashes)) {
            lineage$path_hashes[[source$path]]
        } else {
            NULL
        }
        file <- reanalysis__file_row(
            store,
            spec,
            variable,
            frequencies[[variable]],
            dataset_id,
            source$path,
            NA_character_,
            identities,
            normalized$grid,
            prepared_rows,
            checksum = cached_sha
        )
        if (!isTRUE(overwrite)) {
            out_path <- store_extract__output_path(
                priv,
                data.table::as.data.table(plan),
                data.table::as.data.table(file),
                project = toupper(spec@dataset)
            )
            if (file.exists(out_path)) {
                cli::cli_abort(
                    "Parquet file already exists and `overwrite = FALSE`: {.path {out_path}}."
                )
            }
        }
        file_rows[[idx]] <- file
        plan_rows[[idx]] <- plan
        prep_rows[[idx]] <- prepared_rows
        lineages[[idx]] <- lineage
        src_vars_list[[idx]] <- source_variables
        sources_list[[idx]] <- source
    }

    # Pass 2: materialize partitions and register source artifacts only for
    # non-reused variables after every conflict check above succeeded.
    write_idx <- which(!reused_var)
    root_prefix <- paste0(
        sub("/+$", "", store_normalize_path(store$path)),
        "/"
    )
    for (idx in write_idx) {
        variable <- variables[[idx]]
        plan <- plan_rows[[idx]]
        file <- file_rows[[idx]]
        source <- sources_list[[idx]]
        source_variables <- src_vars_list[[idx]]
        file_key <- identities$file_keys[[variable]]
        is_parquet <- grepl("[.]parquet$", source$path, ignore.case = TRUE)
        source_abs <- store_abs_path(source$path, store$path)
        results <- store__write_extract_partitions(
            store,
            prep_rows[[idx]],
            data.table::as.data.table(plan),
            data.table::as.data.table(file),
            overwrite = overwrite,
            project = toupper(spec@dataset),
            source_lineage = lineages[[idx]]
        )
        artifact_id <- if (startsWith(source_abs, root_prefix)) {
            store$register_artifact(
                kind = if (isTRUE(is_parquet)) "extract" else "netcdf",
                path = source$path,
                role = if (isTRUE(is_parquet)) "source" else "download",
                project = toupper(spec@dataset),
                query_id = identities$query_id,
                file_key = file_key,
                source_url = sprintf(
                    "https://cds.climate.copernicus.eu/datasets/%s",
                    dataset_id
                ),
                metadata = list(
                    provider = spec@provider,
                    dataset = spec@dataset,
                    product = spec@product,
                    access = access,
                    request_ids = jobs[[idx]],
                    source_variables = source_variables,
                    source_paths = unname(vapply(
                        raw[source_variables],
                        `[[`,
                        character(1L),
                        "path"
                    ))
                )
            )
        } else {
            NA_character_
        }
        file$local_artifact_id <- artifact_id
        grid_source <- data.frame(
            source_row_id = state__hash(plan$plan_id, "grid", 1L),
            plan_id = plan$plan_id,
            file_key = file_key,
            query_id = identities$query_id,
            variable_id = variable,
            method = extraction_method,
            source_index = 1L,
            role = extraction_method,
            grid_lon = normalized$grid$lon,
            grid_lat = normalized$grid$lat,
            grid_elevation_m = normalized$grid$elevation_m,
            grid_dist_km = normalized$grid$distance_km,
            weight = 1,
            created_at = plan$created_at[[1L]],
            stringsAsFactors = FALSE
        )
        file_rows[[idx]] <- file
        result_rows[[idx]] <- as.data.frame(results)
        grid_source_rows[[idx]] <- grid_source
    }
    if (length(write_idx)) {
        tx_spec <- function(table, column, rows_list, keys = NULL) {
            rows_df <- as.data.frame(data.table::rbindlist(
                rows_list,
                use.names = TRUE,
                fill = TRUE
            ))
            list(
                table = table,
                column = column,
                keys = if (is.null(keys)) unique(rows_df[[column]]) else keys,
                rows = rows_df
            )
        }
        store_catalog__replace_rows_tx(
            store,
            list(
                tx_spec("file_catalog", "file_key", file_rows[write_idx]),
                tx_spec("extraction_plan", "plan_id", plan_rows[write_idx]),
                tx_spec(
                    "extraction_result",
                    "plan_id",
                    result_rows[write_idx],
                    keys = unique(plan_ids[write_idx])
                ),
                tx_spec(
                    "extraction_grid_source",
                    "source_row_id",
                    grid_source_rows[write_idx]
                )
            ),
            store = store
        )
    }
    coverage <- store$coverage(plan_id = plan_ids)
    diagnostics <- shift_stage__bind_diagnostics(
        shift_stage__diagnostics_from_coverage(coverage),
        shift_stage__diagnostic(
            "observed reference",
            "info",
            "reanalysis_grid_selection",
            sprintf(
                "Selected %s grid centre %.4f, %.4f (%.2f km from the EPW site).",
                toupper(spec@dataset),
                normalized$grid$lat,
                normalized$grid$lon,
                normalized$grid$distance_km
            ),
            action = "No altitude correction was applied."
        ),
        if (is.na(normalized$grid$elevation_m)) {
            shift_stage__diagnostic(
                "observed reference",
                "info",
                "reanalysis_grid_elevation_unavailable",
                paste(
                    "The selected reanalysis product did not include grid",
                    "elevation; it is recorded as missing."
                ),
                action = "Supply an explicit elevation policy in a future workflow if correction is required."
            )
        },
        reanalysis__packing_diagnostic(normalized$adjustments)
    )
    shift_stage__new(
        ShiftClimate,
        "climate",
        store_path = store$path,
        ids = list(query_id = identities$query_id, plan_id = plan_ids),
        meta = list(
            site = site,
            periods = periods,
            variables = variables,
            frequencies = frequencies,
            coverage = coverage,
            source = spec,
            access = access,
            dataset_id = dataset_id,
            jobs = jobs,
            grid = normalized$grid,
            timezone = normalized$timezone,
            reused = FALSE
        ),
        diagnostics = diagnostics
    )
}
# }}}

# Build an immutable shared-cache path for one exact reanalysis request. Child
# stores retain their own registered artifacts, while identical method/model
# runs can reuse the provider download safely.
# reanalysis__cache_path {{{
reanalysis__cache_path <- function(
    dataset_id,
    request,
    spec,
    access,
    source_variable,
    requested_years
) {
    file.path(
        cache__option("dir.cache", cache__default_dir()),
        "reanalysis",
        spec@dataset,
        spec@product,
        access,
        source_variable,
        sprintf(
            "%d-%d-%s.nc",
            min(requested_years),
            max(requested_years),
            substr(state__hash(dataset_id, request), 1L, 12L)
        )
    )
}
# }}}

# Materialize one cached provider file inside a child store. A hard link avoids
# duplicate bytes on the same filesystem; the atomic copy fallback preserves
# portability and never exposes a partially copied NetCDF file.
# reanalysis__materialize_source {{{
reanalysis__materialize_source <- function(source, target, overwrite = FALSE) {
    source <- normalizePath(source, winslash = "/", mustWork = TRUE)
    target <- normalizePath(target, winslash = "/", mustWork = FALSE)
    if (identical(source, target)) {
        return(source)
    }
    if (file.exists(target) && !isTRUE(overwrite)) {
        return(normalizePath(target, winslash = "/", mustWork = TRUE))
    }
    dir.create(dirname(target), recursive = TRUE, showWarnings = FALSE)
    temporary <- tempfile(
        pattern = paste0(basename(target), "-"),
        tmpdir = dirname(target)
    )
    on.exit(unlink(temporary, force = TRUE), add = TRUE)
    linked <- suppressWarnings(file.link(source, temporary))
    if (
        !isTRUE(linked) &&
            !file.copy(
                source,
                temporary,
                overwrite = TRUE,
                copy.mode = TRUE,
                copy.date = TRUE
            )
    ) {
        cli::cli_abort("Could not materialize the cached reanalysis source.")
    }
    if (file.exists(target)) {
        unlink(target, force = TRUE)
    }
    if (!file.rename(temporary, target)) {
        cli::cli_abort(
            "Could not move the cached reanalysis source into the store."
        )
    }
    normalizePath(target, winslash = "/", mustWork = TRUE)
}
# }}}

# Retrieve an exact reanalysis request once under a cross-process lock, then
# attach the immutable result to the current child store as an ordinary source
# artifact. Credentials and tokens are never written to the cache path.
# reanalysis__retrieve_cached {{{
reanalysis__retrieve_cached <- function(
    retrieve,
    dataset_id,
    request,
    target,
    spec,
    access,
    source_variable,
    requested_years,
    reporter = NULL,
    overwrite = FALSE
) {
    if (file.exists(target) && !isTRUE(overwrite)) {
        return(list(
            path = normalizePath(target, winslash = "/", mustWork = TRUE),
            job = NULL,
            reused = TRUE
        ))
    }
    cache_target <- reanalysis__cache_path(
        dataset_id,
        request,
        spec,
        access,
        source_variable,
        requested_years
    )
    dir.create(dirname(cache_target), recursive = TRUE, showWarnings = FALSE)
    lock_timeout <- suppressWarnings(as.numeric(spec@options$timeout))
    if (
        !length(lock_timeout) || !is.finite(lock_timeout) || lock_timeout <= 0
    ) {
        lock_timeout <- 86400
    }
    retrieved <- cds__retrieve_durable(
        dataset_id = dataset_id,
        request = request,
        target = cache_target,
        overwrite = overwrite,
        lock_path = cache_target,
        lock_timeout = max(30, lock_timeout),
        executor = function(dataset_id, request, target) {
            do.call(
                retrieve,
                c(
                    list(
                        dataset_id,
                        request,
                        target,
                        reporter = reporter,
                        overwrite = overwrite
                    ),
                    spec@options
                )
            )
        }
    )
    list(
        path = reanalysis__materialize_source(
            retrieved$path,
            target,
            overwrite = overwrite
        ),
        job = retrieved$job,
        reused = retrieved$reused
    )
}
# }}}

# Materialize an ERA5 source only when a method actually consumes the observed
# reference role. Dry-run plans therefore remain network-free after CMIP model
# discovery, while execution produces an ordinary ShiftClimate stage.
# Execute one self-contained ERA5 calibration variable fetch + NetCDF read
# inside a mirai worker (or in-process with the live reporter when serial).
# reanalysis__worker_materialize_var {{{
reanalysis__worker_materialize_var <- function(job, reporter = NULL) {
    retrieved <- reanalysis__retrieve_cached(
        cds__retrieve,
        job$dataset_id,
        job$request,
        job$target,
        job$spec,
        job$access,
        job$source_variable,
        job$requested_years,
        reporter = reporter,
        overwrite = job$overwrite
    )
    read <- era__read_netcdf(retrieved$path, job$source_variable, job$site)
    read$path <- retrieved$path
    read$request_id <- if (is.null(retrieved$job)) {
        NA_character_
    } else {
        retrieved$job$request_id
    }
    read$provider_variable <- era5__variable_manifest()[
        variable_id == job$source_variable,
        era_variable
    ][[1L]]
    read$requested_years <- job$requested_years
    list(retrieved = retrieved, read = read)
}
# }}}

# reanalysis__materialize {{{
reanalysis__materialize <- function(
    x,
    recipe,
    site,
    spec,
    overwrite = FALSE,
    resume = TRUE,
    reporter = NULL,
    reanalysis_store = NULL
) {
    if (!S7::S7_inherits(spec, ShiftReanalysisSpec)) {
        cli::cli_abort("`spec` must be a {.cls ShiftReanalysisSpec}.")
    }
    if (!identical(spec@dataset, "era5")) {
        cli::cli_abort(
            "Reanalysis dataset {.val {spec@dataset}} is not available."
        )
    }
    variables <- reanalysis__variables(spec, recipe)
    frequencies <- reanalysis__frequencies(spec, recipe, variables)
    access <- era5__resolve_access(spec, variables)
    dataset_id <- era5__dataset_id(spec@product, access)
    periods <- shift_spec__periods_from_years(
        spec@years,
        period = "observed",
        arg = "calibration$years"
    )
    store <- shift_inspect__store(x)
    explicit_reanalysis_store <- shift_stage__coalesce(
        reanalysis_store,
        if (S7::S7_inherits(x, ShiftStage)) x@meta$reanalysis_store else NULL
    )
    inferred_root <- reanalysis_store__infer_batch_root(store$path)
    read_stores <- unique(unlist(
        lapply(
            list(store$path, explicit_reanalysis_store, inferred_root),
            function(s) {
                if (is.null(s)) NULL else reanalysis_store__base_dir(s)
            }
        ),
        use.names = FALSE
    ))
    write_store <- shift_stage__coalesce(
        explicit_reanalysis_store,
        shift_stage__coalesce(inferred_root, store$path)
    )
    identities <- reanalysis__identities(
        spec,
        site,
        variables,
        frequencies,
        access
    )
    if (isTRUE(resume) && !isTRUE(overwrite)) {
        existing <- reanalysis__existing_climate(
            store,
            spec,
            site,
            periods,
            variables,
            frequencies,
            access,
            identities
        )
        if (!is.null(existing)) {
            return(existing)
        }
    }

    source_variables <- era5__source_variables(variables, spec@product)
    n_vars <- length(source_variables)
    raw <- stats::setNames(vector("list", n_vars), source_variables)
    missing_jobs <- vector("list", n_vars)
    n_missing <- 0L
    for (index in seq_len(n_vars)) {
        source_variable <- source_variables[[index]]
        request <- era5__request(spec, source_variable, site, access)
        padding_years <- attr(request, "requested_years", exact = TRUE)
        requested_years <- if (is.null(padding_years)) {
            spec@years
        } else {
            as.integer(padding_years)
        }
        target <- file.path(
            store$path,
            "sources",
            "reanalysis",
            spec@dataset,
            access,
            source_variable,
            sprintf(
                "%d-%d-%s.nc",
                min(requested_years),
                max(requested_years),
                substr(state__hash(request), 1L, 12L)
            )
        )
        if (!is.null(reporter)) {
            reporter$unit_started(
                sprintf("ERA5 %s", source_variable),
                current = index,
                total = n_vars,
                details = list(
                    unit_type = "reanalysis_variable",
                    variable = source_variable,
                    access = access
                )
            )
        }
        # Cross-stage reuse: hydrate directly from verified hourly UTC Parquet
        # partitions in the child store or shared root reanalysis store with
        # zero network calls (including coordinate-matched site aliases).
        hit_store <- NULL
        if (isTRUE(resume) && !isTRUE(overwrite)) {
            for (cand_store in read_stores) {
                if (
                    reanalysis_store__has_series(
                        store = cand_store,
                        site = site,
                        variable_id = source_variable,
                        years = spec@years,
                        product = spec@product,
                        extraction_method = "nearest"
                    )
                ) {
                    hit_store <- cand_store
                    break
                }
            }
        }
        if (!is.null(hit_store)) {
            read <- reanalysis_store__read_cf_raw(
                store = hit_store,
                site = site,
                source_variable = source_variable,
                years = spec@years,
                product = spec@product,
                extraction_method = "nearest"
            )
            raw[[source_variable]] <- read
            if (!is.null(reporter)) {
                reporter$unit_completed(
                    sprintf("Prepared ERA5 %s", source_variable),
                    current = index,
                    total = n_vars,
                    outcome = "skipped"
                )
            }
            next
        }
        n_missing <- n_missing + 1L
        missing_jobs[[n_missing]] <- list(
            index = index,
            dataset_id = dataset_id,
            request = request,
            target = target,
            spec = spec,
            access = access,
            source_variable = source_variable,
            requested_years = requested_years,
            site = site,
            overwrite = isTRUE(overwrite)
        )
    }

    if (n_missing > 0L) {
        missing_jobs <- missing_jobs[seq_len(n_missing)]
        collect_var <- function(job, value) {
            read <- value$read
            retrieved <- value$retrieved
            raw[[job$source_variable]] <<- read
            # Persist newly read hourly UTC data into the unified reanalysis
            # store (shared root store when running inside a batch) so sibling
            # children and downstream stages reuse it without re-downloading.
            if (
                job$source_variable %in% names(REANALYSIS_STORE_CANONICAL_UNITS)
            ) {
                tryCatch(
                    reanalysis_store__ingest_series(
                        store = write_store,
                        site = site,
                        variable_id = job$source_variable,
                        years = spec@years,
                        field_data = read$data,
                        units = read$units,
                        product = spec@product,
                        access = access,
                        extraction_method = "nearest",
                        asset_sha256 = checksum_file(retrieved$path),
                        overwrite = TRUE
                    ),
                    error = function(e) NULL
                )
            }
            if (!is.null(reporter)) {
                reporter$unit_completed(
                    sprintf("Prepared ERA5 %s", job$source_variable),
                    current = job$index,
                    total = n_vars,
                    outcome = if (isTRUE(retrieved$reused)) {
                        "skipped"
                    } else {
                        "completed"
                    },
                    details = list(
                        unit_type = "reanalysis_variable",
                        variable = job$source_variable,
                        access = access
                    )
                )
            }
        }
        resolved_workers <- shift_execution__reanalysis_workers()
        effective_workers <- min(resolved_workers, n_missing)
        if (effective_workers == 1L) {
            for (job in missing_jobs) {
                if (!is.null(reporter)) {
                    reporter$check_cancel("reanalysis")
                }
                collect_var(
                    job,
                    reanalysis__worker_materialize_var(job, reporter = reporter)
                )
            }
        } else {
            source__apply(
                jobs = missing_jobs,
                read = reanalysis__worker_materialize_var,
                collect = collect_var,
                reporter = reporter,
                workers = effective_workers,
                prefix = "epwshiftr-reanalysis"
            )
        }
    }
    normalized <- era__normalize(
        raw,
        variables,
        frequencies,
        site,
        spec@years
    )
    reanalysis__persist(
        store,
        spec,
        site,
        periods,
        normalized,
        variables,
        frequencies,
        access,
        dataset_id,
        raw,
        identities,
        overwrite = overwrite,
        resume = resume
    )
}
# }}}

# vim: fdm=marker :
