# Subset-Blocks Spatial Resampling & EpwMorpher Materialization Adapter:
# bridges locally persisted raw 2x2 native GCM grid neighborhoods
# (`subset_blocks` + `subset_neighborhoods` + `subset_sources`) to point-level
# tables (`shift_data()`) and standard `EsgStore` extraction artifacts
# (`file_catalog`, `extraction_plan`, `extraction_result`,
# `extraction_grid_source`) consumed by `EpwMorpher` and `shift_epw_future()`.

# Compute spatial resampling weights over a stored 2x2 enclosing neighborhood
# using the same formulas as spatial__region_grid_sources(). Results match
# dataset$read_region() bit-for-bit for "nearest", "bilinear", and "mean";
# "idw" computes inverse-distance-squared weights over the 4 stored enclosing
# corners (matching read_region() wherever those 4 corners are the 4 globally
# nearest grid points).
# subset_adapter__corner_weights {{{
subset_adapter__corner_weights <- function(
    corners,
    lat,
    lon,
    method = c("nearest", "idw", "bilinear", "mean")
) {
    method <- match.arg(method)
    checkmate::assert_data_frame(corners, min.rows = 1L)
    checkmate::assert_number(lat, lower = -90, upper = 90, finite = TRUE)
    checkmate::assert_number(lon, lower = -180, upper = 360, finite = TRUE)

    dt <- data.table::as.data.table(data.table::copy(corners))
    dt <- unique(
        dt[,
            intersect(
                c("ind_lat", "ind_lon", "grid_lat", "grid_lon", "role"),
                names(dt)
            ),
            with = FALSE
        ],
        by = c("ind_lat", "ind_lon")
    )
    if (!nrow(dt)) {
        cli::cli_abort("Stored neighborhood contains no grid corners.")
    }
    target_lon <- dataset__normalize_lon_for_grid(lon, dt$grid_lon)

    if (method %in% c("nearest", "idw")) {
        # Preserve the exact (ind_lat, ind_lon) grid tie order used by
        # spatial__make_region_grid_coords() before selecting nearest cells.
        data.table::setorderv(dt, c("ind_lat", "ind_lon"))
        return(spatial__select_nearest_grid_sources(
            dt[, c("ind_lat", "ind_lon", "grid_lat", "grid_lon"), with = FALSE],
            method = method,
            lat = lat,
            target_lon = target_lon
        ))
    }

    role_order <- c("lower_left", "lower_right", "upper_left", "upper_right")
    if ("role" %in% names(dt) && all(role_order %in% dt$role)) {
        ord <- match(role_order, dt$role)
        sources <- data.table::copy(dt[ord])
    } else {
        # Reconstruct enclosing corners if legacy rows lack explicit role names.
        unique_lats <- sort(unique(as.numeric(dt$grid_lat)))
        unique_lons <- unique(as.numeric(dt$grid_lon))
        if (length(unique_lats) != 2L || length(unique_lons) != 2L) {
            cli::cli_abort(
                "Bilinear and mean resampling require a complete 2x2 enclosing neighborhood."
            )
        }
        lon_bounds <- spatial__find_lon_bounds(
            unique_lons,
            target_lon,
            cyclic = TRUE
        )
        south_lat <- unique_lats[[1L]]
        north_lat <- unique_lats[[2L]]
        west_lon <- lon_bounds$west_lon
        east_lon <- lon_bounds$east_lon
        want <- data.table::data.table(
            grid_lat = c(south_lat, south_lat, north_lat, north_lat),
            grid_lon = c(west_lon, east_lon, west_lon, east_lon),
            role = role_order
        )
        sources <- collapse::join(
            want,
            dt[, c("ind_lat", "ind_lon", "grid_lat", "grid_lon"), with = FALSE],
            on = c("grid_lat", "grid_lon"),
            how = "left",
            verbose = 0L,
            overid = 2L
        )
        if (anyNA(sources$ind_lat) || anyNA(sources$ind_lon)) {
            cli::cli_abort(
                "Bilinear and mean resampling require all four enclosing corners."
            )
        }
    }

    data.table::set(sources, j = "source_index", value = seq_len(nrow(sources)))
    data.table::set(
        sources,
        j = "grid_dist_km",
        value = tunnel_dist(
            sources$grid_lat,
            sources$grid_lon,
            lat,
            target_lon
        )
    )
    if (identical(method, "mean")) {
        data.table::set(sources, j = "weight", value = rep(0.25, nrow(sources)))
        return(sources)
    }

    # Compute signed circular offset relative to the cell's west meridian so a
    # coordinate-matched site sitting up to tol (~1e-6 deg) west of x1 (or just
    # west of 0 deg) clamps cleanly to 0 instead of wrapping by +360 deg.
    x1 <- spatial__lon_to_360(sources$grid_lon[[1L]])
    x2 <- spatial__lon_to_360(sources$grid_lon[[2L]])
    target_x <- spatial__lon_to_360(target_lon)
    width <- (x2 - x1) %% 360
    y1 <- as.numeric(sources$grid_lat[[1L]])
    y2 <- as.numeric(sources$grid_lat[[3L]])
    if (width == 0 || y2 == y1) {
        cli::cli_abort(
            "Cannot compute bilinear weights for a zero-area grid cell."
        )
    }
    dx <- ((target_x - x1 + 180) %% 360) - 180
    tol <- 1e-5
    if (dx < -tol || dx > width + tol || lat < y1 - tol || lat > y2 + tol) {
        cli::cli_abort(
            "Target coordinate ({lat}, {lon}) lies outside the stored 2x2 enclosing cell."
        )
    }
    wx_east <- min(max(dx / width, 0), 1)
    wx_west <- 1 - wx_east
    wy_north <- min(max((lat - y1) / (y2 - y1), 0), 1)
    wy_south <- 1 - wy_north
    data.table::set(
        sources,
        j = "weight",
        value = c(
            wx_west * wy_south,
            wx_east * wy_south,
            wx_west * wy_north,
            wx_east * wy_north
        )
    )
    sources
}
# }}}

# Interpolate raw 2x2 neighborhood values for one source_key and one site using
# collapse::fsum(..., na.rm = FALSE) so NA propagation matches read_region().
# subset_adapter__interpolate_one {{{
subset_adapter__interpolate_one <- function(
    values,
    corners,
    lat,
    lon,
    method = c("nearest", "idw", "bilinear", "mean")
) {
    method <- match.arg(method)
    weights_tbl <- subset_adapter__corner_weights(
        corners = corners,
        lat = lat,
        lon = lon,
        method = method
    )
    if (!nrow(values)) {
        out <- data.table::data.table()
        attr(out, "grid_sources") <- weights_tbl
        return(out)
    }
    joined <- collapse::join(
        values,
        weights_tbl[,
            c("ind_lat", "ind_lon", "weight", "source_index"),
            with = FALSE
        ],
        on = c("ind_lat", "ind_lon"),
        how = "inner",
        overid = 2L,
        verbose = 0L,
        multiple = TRUE,
        sort = FALSE
    )
    if (!nrow(joined)) {
        out <- data.table::data.table()
        attr(out, "grid_sources") <- weights_tbl
        return(out)
    }
    expected_corners <- nrow(weights_tbl)
    t_grp <- collapse::GRP(
        joined$time_index,
        sort = TRUE,
        return.groups = TRUE,
        return.order = FALSE
    )
    # Require every weighted corner to be present at a time step before
    # summing, matching dataset$read_region() NA propagation semantics.
    counts <- collapse::fnobs(
        joined$value,
        g = t_grp,
        use.g.names = FALSE
    )
    agg_val <- collapse::fsum(
        as.numeric(joined$value) * as.numeric(joined$weight),
        g = t_grp,
        na.rm = FALSE,
        use.g.names = FALSE
    )
    incomplete_step <- counts < expected_corners
    if (any(incomplete_step)) {
        agg_val[incomplete_step] <- NA_real_
    }
    first_rows <- collapse::ss(joined, t_grp$group.starts, check = FALSE)
    keep_cols <- intersect(
        c(
            "source_key",
            "variable",
            "time",
            "time_bound_start",
            "time_bound_end",
            CF_TIME_COORDINATE_COLUMNS,
            "units"
        ),
        names(first_rows)
    )
    out <- data.table::copy(first_rows[, keep_cols, with = FALSE])
    data.table::set(out, j = "lon", value = rep(as.numeric(lon), nrow(out)))
    data.table::set(out, j = "lat", value = rep(as.numeric(lat), nrow(out)))
    data.table::set(out, j = "method", value = rep(method, nrow(out)))
    data.table::set(out, j = "value", value = as.numeric(agg_val))
    attr(out, "grid_sources") <- weights_tbl
    out[]
}
# }}}

# Normalize a site filter (character site_ids, ShiftSite, ShiftSites, list, or
# data.frame) into explicit IDs and/or coordinates for matching subset_links.
# subset_adapter__normalize_site_filter {{{
subset_adapter__normalize_site_filter <- function(sites) {
    if (is.null(sites)) {
        return(NULL)
    }
    if (is.character(sites)) {
        checkmate::assert_character(
            sites,
            any.missing = FALSE,
            min.len = 1L
        )
        return(data.table::data.table(
            site_id = sites,
            lon = NA_real_,
            lat = NA_real_
        ))
    }
    site_list <- reanalysis_store__normalize_sites(sites)
    data.table::data.table(
        site_id = vapply(site_list, function(s) s@id, character(1L)),
        lon = vapply(site_list, function(s) as.numeric(s@lon), numeric(1L)),
        lat = vapply(site_list, function(s) as.numeric(s@lat), numeric(1L))
    )
}
# }}}

# Match requested sites to persisted subset_links rows by site_id + coordinate
# verification first, then by circular-longitude coordinate equality (<= 1e-6
# deg) so renamed sites (e.g., Stage 1 TMY EPWs) reuse stored neighborhoods with
# zero remote calls while preventing reused site_ids at different coordinates
# from extrapolating out of the wrong 2x2 cell.
# subset_adapter__match_links {{{
subset_adapter__match_links <- function(links, site_filter, tol = 1e-6) {
    if (!nrow(links)) {
        return(links)
    }
    if (is.null(site_filter) || !nrow(site_filter)) {
        return(links)
    }
    matched_parts <- vector("list", nrow(site_filter))
    n_matched <- 0L
    for (i in seq_len(nrow(site_filter))) {
        req_id <- site_filter$site_id[[i]]
        req_lon <- site_filter$lon[[i]]
        req_lat <- site_filter$lat[[i]]
        has_coords <- !is.na(req_lon) && !is.na(req_lat)
        if (has_coords) {
            coord_ok <- reanalysis_store__coords_equal(
                links$lat,
                links$lon,
                req_lat,
                req_lon,
                tol = tol
            )
            hit <- which(links$site_id == req_id & coord_ok)
            if (!length(hit)) {
                hit <- which(coord_ok)
            }
        } else {
            hit <- which(links$site_id == req_id)
        }
        if (length(hit)) {
            part <- data.table::copy(links[hit])
            data.table::set(part, j = "requested_site_id", value = req_id)
            data.table::set(
                part,
                j = "requested_lon",
                value = if (is.na(req_lon)) part$lon else req_lon
            )
            data.table::set(
                part,
                j = "requested_lat",
                value = if (is.na(req_lat)) part$lat else req_lat
            )
            # Deduplicate aliases sharing coordinates so one requested site
            # never emits 2x duplicate rows across identical neighborhoods.
            part <- unique(
                part,
                by = c(
                    "source_key",
                    "requested_site_id",
                    "lon",
                    "lat",
                    "time_start",
                    "time_stop"
                )
            )
            n_matched <- n_matched + 1L
            matched_parts[[n_matched]] <- part
        }
    }
    if (!n_matched) {
        return(links[0L])
    }
    data.table::rbindlist(matched_parts[seq_len(n_matched)], use.names = TRUE)
}
# }}}

# Compute the actual covered calendar year bounds for completed link rows by
# intersecting each link's requested [time_start, time_stop] with the physical
# file span recorded in subset_sources (datetime_start/end or DRS filename).
# subset_adapter__link_year_bounds {{{
subset_adapter__link_year_bounds <- function(ml_ok, sources_tbl) {
    req_start <- as.integer(substr(ml_ok$time_start, 1L, 4L))
    req_stop <- as.integer(substr(ml_ok$time_stop, 1L, 4L))
    pos <- collapse::fmatch(ml_ok$source_key, sources_tbl$source_key)
    file_start <- rep(NA_integer_, nrow(ml_ok))
    file_stop <- rep(NA_integer_, nrow(ml_ok))
    matched <- collapse::whichNA(pos, invert = TRUE)
    if (length(matched)) {
        dt_s <- sources_tbl$datetime_start[pos[matched]]
        dt_e <- sources_tbl$datetime_end[pos[matched]]
        s_yr <- suppressWarnings(as.integer(substr(dt_s, 1L, 4L)))
        e_yr <- suppressWarnings(as.integer(substr(dt_e, 1L, 4L)))
        miss <- is.na(s_yr) | is.na(e_yr)
        if (any(miss) && "filename" %in% names(sources_tbl)) {
            drs <- opendap__file_periods(sources_tbl$filename[pos[matched[
                miss
            ]]])
            s_yr[miss] <- drs$file_start_year
            e_yr[miss] <- drs$file_stop_year
        }
        file_start[matched] <- s_yr
        file_stop[matched] <- e_yr
    }
    eff_start <- data.table::fifelse(
        is.na(file_start),
        req_start,
        pmax(req_start, file_start)
    )
    eff_stop <- data.table::fifelse(
        is.na(file_stop),
        req_stop,
        pmin(req_stop, file_stop)
    )
    list(start = eff_start, stop = eff_stop)
}
# }}}

# Enforce strict frequency matching between stored subset_sources and a
# transform's declared source_frequencies. Never silently resample day <-> mon.
# subset_adapter__check_frequency {{{
subset_adapter__check_frequency <- function(
    sources,
    expected_frequencies,
    context = "morph"
) {
    if (
        is.null(sources) ||
            !nrow(sources) ||
            is.null(expected_frequencies) ||
            !length(expected_frequencies)
    ) {
        return(invisible(TRUE))
    }
    expected_vec <- as.character(expected_frequencies)
    expected_names <- names(expected_frequencies)
    if (!is.null(expected_names) && all(nzchar(expected_names))) {
        mismatches <- character(length(expected_vec))
        n_mis <- 0L
        for (i in seq_along(expected_vec)) {
            var_id <- expected_names[[i]]
            exp_freq <- expected_vec[[i]]
            rows <- sources[
                sources$variable_id == var_id &
                    !is.na(sources$frequency) &
                    nzchar(sources$frequency)
            ]
            if (!nrow(rows)) {
                next
            }
            avail <- sort(unique(rows$frequency))
            if (!exp_freq %in% avail) {
                n_mis <- n_mis + 1L
                mismatches[[n_mis]] <- sprintf(
                    "%s (stored: %s; required by %s: %s)",
                    var_id,
                    paste(avail, collapse = "/"),
                    context,
                    exp_freq
                )
            }
        }
        mismatches <- mismatches[seq_len(n_mis)]
    } else {
        mismatches <- character()
        exp_set <- unique(expected_vec)
        rows <- sources[!is.na(sources$frequency) & nzchar(sources$frequency)]
        if (nrow(rows)) {
            avail <- sort(unique(rows$frequency))
            if (!any(avail %in% exp_set)) {
                mismatches <- sprintf(
                    "stored frequency %s does not match required %s",
                    paste(avail, collapse = "/"),
                    paste(exp_set, collapse = "/")
                )
            }
        }
    }
    if (length(mismatches)) {
        hint <- if (
            any(sources$frequency == "day", na.rm = TRUE) &&
                "mon" %in% expected_vec
        ) {
            "Use a daily transform such as `daily_transform(...)`, or collect monthly (`frequency = \"mon\"`) CMIP6 data into the store."
        } else if (
            any(sources$frequency == "mon", na.rm = TRUE) &&
                "day" %in% expected_vec
        ) {
            "Use a monthly transform such as `monthly_transform(...)`, or collect daily (`frequency = \"day\"`) CMIP6 data into the store."
        } else {
            "Collect CMIP6 data at the exact frequency required by the selected transform."
        }
        cli::cli_abort(
            c(
                "Stored CMIP6 frequency does not match the transform requirement; epwshiftr never silently resamples between frequencies.",
                "x" = paste(mismatches, collapse = "; "),
                "i" = hint
            ),
            class = "epwshiftr_frequency_mismatch"
        )
    }
    invisible(TRUE)
}
# }}}

# Return TRUE when store is an EsgStore with a live DuckDB connection.
# subset_adapter__store_open {{{
subset_adapter__store_open <- function(store) {
    inherits(store, "EsgStore") &&
        tryCatch(
            isTRUE(ddb_is_valid(store__conn(store))),
            error = function(e) FALSE
        )
}
# }}}

# Read stored subset_blocks data as either raw 2x2 native grid neighborhoods or
# spatially interpolated point series with full CMIP6 DRS metadata attached.
# subset_adapter__read_table {{{
subset_adapter__read_table <- function(
    store,
    sites = NULL,
    variables = NULL,
    experiments = NULL,
    models = NULL,
    members = NULL,
    grids = NULL,
    frequencies = NULL,
    source_keys = NULL,
    time = NULL,
    spatial = c("raw_neighborhood", "nearest", "bilinear", "idw", "mean"),
    case_id = NULL,
    n = Inf
) {
    spatial <- match.arg(spatial)
    is_open_store <- subset_adapter__store_open(store)
    store_path <- if (inherits(store, "EsgStore")) {
        store$path
    } else {
        path.expand(as.character(store[[1L]]))
    }
    db_path <- file.path(store_path, "manifest.duckdb")
    if (!is_open_store && !file.exists(db_path)) {
        return(data.table::data.table())
    }
    conn <- if (is_open_store) {
        store__conn(store)
    } else {
        ddb_connect(db_path, read_only = TRUE)
    }
    if (!is_open_store) {
        on.exit(ddb_disconnect(conn), add = TRUE)
    }
    tables <- ddb_list_tables(conn)
    if (
        !all(
            c("subset_blocks", "subset_links", "subset_neighborhoods") %in%
                tables
        )
    ) {
        return(data.table::data.table())
    }

    links <- subset_read__links(conn, case_id = case_id)
    if (!nrow(links)) {
        return(data.table::data.table())
    }
    site_filter <- subset_adapter__normalize_site_filter(sites)
    links <- subset_adapter__match_links(links, site_filter)
    if (!nrow(links)) {
        return(data.table::data.table())
    }
    if (!is.null(source_keys)) {
        links <- links[links$source_key %in% as.character(source_keys)]
    }
    if (!nrow(links)) {
        return(data.table::data.table())
    }

    all_sk <- collapse::funique(collapse::na_rm(links$source_key), sort = FALSE)
    sources <- subset_store__read_sources(conn, all_sk)
    if (nrow(sources)) {
        keep <- rep(TRUE, nrow(sources))
        if (!is.null(variables)) {
            keep <- keep & sources$variable_id %in% as.character(variables)
        }
        if (!is.null(experiments)) {
            keep <- keep & sources$experiment_id %in% as.character(experiments)
        }
        if (!is.null(models)) {
            keep <- keep & sources$source_id %in% as.character(models)
        }
        if (!is.null(members)) {
            keep <- keep & sources$variant_label %in% as.character(members)
        }
        if (!is.null(grids)) {
            keep <- keep & sources$grid_label %in% as.character(grids)
        }
        if (!is.null(frequencies)) {
            keep <- keep & sources$frequency %in% as.character(frequencies)
        }
        sources <- sources[keep]
        links <- links[links$source_key %in% sources$source_key]
    } else if (
        !is.null(experiments) ||
            !is.null(models) ||
            !is.null(members) ||
            !is.null(grids) ||
            !is.null(frequencies)
    ) {
        return(data.table::data.table())
    }
    if (!nrow(links)) {
        return(data.table::data.table())
    }

    sk <- collapse::funique(collapse::na_rm(links$source_key), sort = FALSE)
    blocks <- subset_store__read_source_rows(conn, "subset_blocks", sk)
    if (!nrow(blocks)) {
        return(data.table::data.table())
    }
    membership <- unique(subset_store__read_source_rows(
        conn,
        "subset_neighborhoods",
        sk
    ))
    neighborhoods <- collapse::join(
        links,
        membership,
        on = c("source_key", "lon" = "target_lon", "lat" = "target_lat"),
        how = "inner",
        multiple = TRUE,
        suffix = c(".x", ".y"),
        keep.col.order = FALSE,
        verbose = 0L,
        overid = 2L
    )
    if (!nrow(neighborhoods)) {
        return(data.table::data.table())
    }
    selections <- unique(neighborhoods[,
        c("source_key", "ind_lat", "ind_lon", "time_start", "time_stop"),
        with = FALSE
    ])
    block_read <- subset_read__blocks(
        conn,
        blocks,
        selections,
        wanted_variables = variables,
        time = time
    )
    raw_vals <- block_read$values
    if (!nrow(raw_vals)) {
        return(data.table::data.table())
    }

    # Build deduplicated site-source pairing preserving requested site identity.
    has_req <- "requested_site_id" %in% names(neighborhoods)
    site_key_cols <- c(
        "source_key",
        "site_id",
        "lon",
        "lat",
        if (has_req) c("requested_site_id", "requested_lon", "requested_lat")
    )
    site_pairs <- unique(neighborhoods[, site_key_cols, with = FALSE])

    if (identical(spatial, "raw_neighborhood")) {
        corner_map <- unique(neighborhoods[,
            c(
                site_key_cols,
                "ind_lat",
                "ind_lon",
                "role"
            ),
            with = FALSE
        ])
        data.table::setnames(corner_map, "role", "corner_role")
        out <- collapse::join(
            raw_vals,
            corner_map,
            on = c("source_key", "ind_lat", "ind_lon"),
            how = "inner",
            multiple = TRUE,
            suffix = c(".x", ".y"),
            keep.col.order = FALSE,
            verbose = 0L,
            overid = 2L
        )
        if (has_req) {
            data.table::set(out, j = "site_id", value = out$requested_site_id)
            data.table::set(out, j = "lon", value = out$requested_lon)
            data.table::set(out, j = "lat", value = out$requested_lat)
            data.table::set(
                out,
                j = c("requested_site_id", "requested_lon", "requested_lat"),
                value = NULL
            )
        }
        if (nrow(sources)) {
            meta_cols <- intersect(
                c(
                    "source_key",
                    "source_id",
                    "experiment_id",
                    "variant_label",
                    "grid_label",
                    "table_id",
                    "frequency",
                    "variable_id"
                ),
                names(sources)
            )
            out <- collapse::join(
                out,
                sources[, meta_cols, with = FALSE],
                on = "source_key",
                how = "left",
                verbose = 0L,
                overid = 2L
            )
        }
        if ("variable" %in% names(out) && !"variable_id" %in% names(out)) {
            data.table::set(out, j = "variable_id", value = out$variable)
        }
        if (is.finite(n) && nrow(out) > n) {
            out <- out[seq_len(as.integer(n))]
        }
        return(out[])
    }

    # Spatial point interpolation per (source_key, site) using exact weights.
    g_raw <- collapse::GRP(raw_vals$source_key, sort = FALSE)
    raw_keys <- g_raw$groups[[1L]]
    raw_splits <- collapse::gsplit(
        seq_len(nrow(raw_vals)),
        g_raw,
        use.g.names = FALSE
    )
    pieces <- vector("list", nrow(site_pairs))
    n_pieces <- 0L
    remaining <- n
    for (i in seq_len(nrow(site_pairs))) {
        if (is.finite(remaining) && remaining <= 0) {
            break
        }
        pair <- site_pairs[i]
        sk_i <- pair$source_key[[1L]]
        pos <- collapse::fmatch(sk_i, raw_keys)
        if (is.na(pos)) {
            next
        }
        sk_vals <- collapse::ss(raw_vals, raw_splits[[pos]], check = FALSE)
        corners <- membership[
            membership$source_key == sk_i &
                membership$target_lon == pair$lon[[1L]] &
                membership$target_lat == pair$lat[[1L]]
        ]
        if (!nrow(corners)) {
            next
        }
        eff_lon <- if (has_req) pair$requested_lon[[1L]] else pair$lon[[1L]]
        eff_lat <- if (has_req) pair$requested_lat[[1L]] else pair$lat[[1L]]
        eff_id <- if (has_req) {
            pair$requested_site_id[[1L]]
        } else {
            pair$site_id[[1L]]
        }
        interp <- subset_adapter__interpolate_one(
            values = sk_vals,
            corners = corners,
            lat = eff_lat,
            lon = eff_lon,
            method = spatial
        )
        if (!nrow(interp)) {
            next
        }
        data.table::set(
            interp,
            j = "site_id",
            value = rep(eff_id, nrow(interp))
        )
        if (is.finite(remaining) && nrow(interp) > remaining) {
            interp <- interp[seq_len(as.integer(remaining))]
        }
        n_pieces <- n_pieces + 1L
        pieces[[n_pieces]] <- interp
        remaining <- remaining - nrow(interp)
    }
    if (!n_pieces) {
        return(data.table::data.table())
    }
    out <- data.table::rbindlist(
        pieces[seq_len(n_pieces)],
        use.names = TRUE,
        fill = TRUE
    )
    if (nrow(sources)) {
        meta_cols <- intersect(
            c(
                "source_key",
                "source_id",
                "experiment_id",
                "variant_label",
                "grid_label",
                "table_id",
                "frequency",
                "variable_id"
            ),
            names(sources)
        )
        out <- collapse::join(
            out,
            sources[, meta_cols, with = FALSE],
            on = "source_key",
            how = "left",
            verbose = 0L,
            overid = 2L
        )
    }
    if ("variable" %in% names(out) && !"variable_id" %in% names(out)) {
        data.table::set(out, j = "variable_id", value = out$variable)
    }
    out[]
}
# }}}

# Resolve whether a source store (or parent root store) holds verified,
# complete subset_blocks covering a site + CMIP6 demand, and materialize the
# spatially resampled point series into target_store's standard extraction
# tables (`file_catalog`, `extraction_plan`, `extraction_result`,
# `extraction_grid_source`) so EpwMorpher consumes them with zero remote I/O.
# subset_adapter__materialize_to_store {{{
subset_adapter__materialize_to_store <- function(
    source_store,
    target_store,
    site,
    experiments = NULL,
    variables = NULL,
    expected_frequencies = NULL,
    years = NULL,
    models = NULL,
    members = NULL,
    grids = NULL,
    source_keys = NULL,
    spatial_method = c("nearest", "idw", "bilinear", "mean"),
    overwrite = FALSE,
    query_id = NULL,
    tol = 1e-6
) {
    spatial_method <- match.arg(spatial_method)
    checkmate::assert_flag(overwrite)
    if (!S7::S7_inherits(site, ShiftSite)) {
        cli::cli_abort("`site` must be a {.cls ShiftSite}.")
    }

    src_path <- if (inherits(source_store, "EsgStore")) {
        source_store$path
    } else {
        path.expand(as.character(source_store[[1L]]))
    }
    db_path <- file.path(src_path, "manifest.duckdb")
    empty_res <- list(
        plan_ids = character(),
        query_id = NA_character_,
        matched_keys = character(),
        sources = data.table::data.table(),
        complete = FALSE
    )
    if (!file.exists(db_path)) {
        return(empty_res)
    }
    same_store <- inherits(target_store, "EsgStore") &&
        identical(
            store_normalize_path(src_path),
            store_normalize_path(target_store$path)
        )
    src_open <- subset_adapter__store_open(source_store)
    src_conn <- if (same_store) {
        store__conn(target_store)
    } else if (src_open) {
        store__conn(source_store)
    } else {
        ddb_connect(db_path, read_only = TRUE)
    }
    owns_conn <- !same_store && !src_open
    if (owns_conn) {
        on.exit(ddb_disconnect(src_conn), add = TRUE)
    }
    tables <- ddb_list_tables(src_conn)
    if (
        !all(
            c(
                "subset_blocks",
                "subset_links",
                "subset_neighborhoods",
                "subset_demands"
            ) %in%
                tables
        )
    ) {
        return(empty_res)
    }

    links <- subset_read__links(src_conn)
    if (!nrow(links)) {
        return(empty_res)
    }
    site_filter <- data.table::data.table(
        site_id = site@id,
        lon = as.numeric(site@lon),
        lat = as.numeric(site@lat)
    )
    matched_links <- subset_adapter__match_links(links, site_filter, tol = tol)
    if (!nrow(matched_links)) {
        return(empty_res)
    }
    if (!is.null(source_keys)) {
        matched_links <- matched_links[
            matched_links$source_key %in% as.character(source_keys)
        ]
    }
    if (!nrow(matched_links)) {
        return(empty_res)
    }

    sk_all <- collapse::funique(
        collapse::na_rm(matched_links$source_key),
        sort = FALSE
    )
    sources <- subset_store__read_sources(src_conn, sk_all)
    if (!nrow(sources)) {
        return(empty_res)
    }
    keep <- rep(TRUE, nrow(sources))
    if (!is.null(experiments)) {
        keep <- keep & sources$experiment_id %in% as.character(experiments)
    }
    if (!is.null(variables)) {
        keep <- keep & sources$variable_id %in% as.character(variables)
    }
    if (!is.null(models)) {
        keep <- keep & sources$source_id %in% as.character(models)
    }
    if (!is.null(members)) {
        keep <- keep & sources$variant_label %in% as.character(members)
    }
    if (!is.null(grids)) {
        keep <- keep & sources$grid_label %in% as.character(grids)
    }
    sources <- sources[keep]
    if (!nrow(sources)) {
        return(empty_res)
    }

    # Strict frequency check BEFORE filtering by frequency so an incompatible
    # stored frequency (e.g., day stored when monthly transform requested)
    # produces a clear, actionable error instead of silent resampling.
    if (!is.null(expected_frequencies)) {
        subset_adapter__check_frequency(
            sources = sources,
            expected_frequencies = expected_frequencies,
            context = "transform"
        )
        exp_vec <- as.character(expected_frequencies)
        exp_names <- names(expected_frequencies)
        if (!is.null(exp_names) && all(nzchar(exp_names))) {
            var_freq_ok <- vapply(
                seq_len(nrow(sources)),
                function(i) {
                    v <- sources$variable_id[[i]]
                    f <- sources$frequency[[i]]
                    if (!v %in% exp_names) {
                        return(TRUE)
                    }
                    identical(f, exp_vec[[match(v, exp_names)]])
                },
                logical(1L)
            )
            sources <- sources[var_freq_ok]
        } else {
            sources <- sources[sources$frequency %in% exp_vec]
        }
    }
    if (!nrow(sources)) {
        return(empty_res)
    }

    matched_links <- matched_links[
        matched_links$source_key %in% sources$source_key
    ]
    sk <- collapse::funique(matched_links$source_key, sort = FALSE)

    # Verify native coverage & block integrity in source_store.
    blocks <- subset_store__read_source_rows(src_conn, "subset_blocks", sk)
    if (!nrow(blocks)) {
        return(empty_res)
    }
    membership <- unique(subset_store__read_source_rows(
        src_conn,
        "subset_neighborhoods",
        sk
    ))
    demands <- subset_store__read_source_rows(src_conn, "subset_demands", sk)
    valid_mask <- vapply(
        seq_len(nrow(blocks)),
        function(i) opendap__block_valid(blocks[i]),
        logical(1L)
    )
    valid_blocks <- blocks[valid_mask]
    if (!nrow(valid_blocks)) {
        return(empty_res)
    }
    cov <- opendap__coverage(
        matched_links,
        demands,
        membership,
        valid_blocks
    )
    complete_links <- matched_links[cov$complete]
    if (!nrow(complete_links)) {
        return(empty_res)
    }

    time_range <- NULL
    if (!is.null(years)) {
        yrs <- sort(unique(as.integer(years)))
        time_range <- c(
            sprintf("%04d-01-01T00:00:00Z", min(yrs)),
            sprintf("%04d-12-31T23:59:59Z", max(yrs))
        )
    }

    neighborhoods <- collapse::join(
        complete_links,
        membership,
        on = c("source_key", "lon" = "target_lon", "lat" = "target_lat"),
        how = "inner",
        multiple = TRUE,
        suffix = c(".x", ".y"),
        keep.col.order = FALSE,
        verbose = 0L,
        overid = 2L
    )
    selections <- unique(neighborhoods[,
        c("source_key", "ind_lat", "ind_lon", "time_start", "time_stop"),
        with = FALSE
    ])
    block_read <- subset_read__blocks(
        src_conn,
        valid_blocks,
        selections,
        time = time_range
    )
    raw_vals <- block_read$values
    if (!nrow(raw_vals)) {
        return(empty_res)
    }

    store__check_open(target_store)
    q_id <- shift_stage__coalesce(
        query_id,
        state__hash(
            "subset-adapter-query-v1",
            sort(unique(sources$source_key)),
            site@id,
            spatial_method
        )
    )
    now <- state__now_utc()
    content_tbl <- subset_store__read_source_rows(
        src_conn,
        "subset_content",
        sk
    )
    cand_tbl <- if ("subset_candidates" %in% tables) {
        subset_store__read_source_rows(
            src_conn,
            "subset_candidates",
            sk
        )
    } else {
        data.table::data.table()
    }
    verified_tbl <- opendap__load_verified_replicas(src_conn, sk)
    plan_fields <- names(ddb_query(
        store__conn(target_store),
        "SELECT * FROM extraction_plan WHERE FALSE"
    ))
    has_plan_calendar <- "calendar" %in% plan_fields
    # Materialize one extraction_plan + extraction_result per source_key.
    active_keys <- collapse::funique(raw_vals$source_key, sort = FALSE)
    g_raw <- collapse::GRP(raw_vals$source_key, sort = FALSE)
    raw_keys <- g_raw$groups[[1L]]
    raw_splits <- collapse::gsplit(
        seq_len(nrow(raw_vals)),
        g_raw,
        use.g.names = FALSE
    )

    n_keys <- length(active_keys)
    plan_ids <- character(n_keys)
    file_rows <- vector("list", n_keys)
    plan_rows <- vector("list", n_keys)
    result_rows <- vector("list", n_keys)
    grid_source_rows <- vector("list", n_keys)
    keep_out <- logical(n_keys)

    for (idx in seq_len(n_keys)) {
        sk_i <- active_keys[[idx]]
        src_row <- sources[sources$source_key == sk_i][1L]
        link_row <- complete_links[complete_links$source_key == sk_i][1L]
        pos <- collapse::fmatch(sk_i, raw_keys)
        sk_vals <- collapse::ss(raw_vals, raw_splits[[pos]], check = FALSE)
        if (!is.null(years)) {
            yrs_int <- as.integer(years)
            sk_vals <- sk_vals[sk_vals$cf_year %in% yrs_int]
        }
        if (!nrow(sk_vals)) {
            next
        }
        corners <- membership[
            membership$source_key == sk_i &
                membership$target_lon == link_row$lon[[1L]] &
                membership$target_lat == link_row$lat[[1L]]
        ]
        if (!nrow(corners)) {
            next
        }
        interp <- subset_adapter__interpolate_one(
            values = sk_vals,
            corners = corners,
            lat = as.numeric(site@lat),
            lon = as.numeric(site@lon),
            method = spatial_method
        )
        if (!nrow(interp)) {
            next
        }
        weights_tbl <- attr(interp, "grid_sources", exact = TRUE)
        c_row <- content_tbl[content_tbl$source_key == sk_i]
        chk <- if (nrow(c_row)) c_row$checksum[[1L]] else NA_character_
        chk_type <- if (nrow(c_row)) {
            c_row$checksum_type[[1L]]
        } else {
            NA_character_
        }
        sz <- if (nrow(c_row)) {
            suppressWarnings(as.numeric(c_row$size[[1L]]))
        } else {
            NA_real_
        }

        # Scope file_key to (query_id, source_key) so distinct shift_morph()
        # materializations on the same store never overwrite each other's rows.
        file_key <- paste0(
            "subset:",
            substr(state__hash(q_id, sk_i), 1L, 16L)
        )
        t_start <- min(interp$time, na.rm = TRUE)
        t_stop <- max(interp$time, na.rm = TRUE)
        plan_id <- state__hash(
            "subset-extract-plan-v1",
            q_id,
            file_key,
            site@id,
            src_row$variable_id[[1L]],
            as.numeric(site@lon),
            as.numeric(site@lat),
            spatial_method,
            as.numeric(t_start),
            as.numeric(t_stop)
        )

        # Idempotent fast path: if target_store already has a complete plan
        # with verified Parquet files, reuse without rewriting.
        if (!isTRUE(overwrite)) {
            existing_cov <- tryCatch(
                target_store$coverage(plan_id = plan_id),
                error = function(e) data.table::data.table()
            )
            if (
                nrow(existing_cov) == 1L && isTRUE(existing_cov$complete[[1L]])
            ) {
                plan_ids[[idx]] <- plan_id
                keep_out[[idx]] <- TRUE
                next
            }
        }

        src_dataset_id <- if (
            "dataset_id" %in%
                names(src_row) &&
                !is.na(src_row$dataset_id[[1L]]) &&
                nzchar(src_row$dataset_id[[1L]])
        ) {
            as.character(src_row$dataset_id[[1L]])
        } else {
            paste(
                src_row$source_id[[1L]],
                src_row$experiment_id[[1L]],
                src_row$variant_label[[1L]],
                src_row$table_id[[1L]],
                src_row$variable_id[[1L]],
                src_row$grid_label[[1L]],
                sep = "."
            )
        }
        src_instance_id <- if (
            "instance_id" %in%
                names(src_row) &&
                !is.na(src_row$instance_id[[1L]]) &&
                nzchar(src_row$instance_id[[1L]])
        ) {
            as.character(src_row$instance_id[[1L]])
        } else {
            src_row$logical_id[[1L]]
        }
        src_tracking_id <- if (
            "tracking_id" %in%
                names(src_row) &&
                !is.na(src_row$tracking_id[[1L]]) &&
                nzchar(src_row$tracking_id[[1L]])
        ) {
            as.character(src_row$tracking_id[[1L]])
        } else {
            NA_character_
        }
        if (
            is.na(src_tracking_id) &&
                !is.null(verified_tbl) &&
                nrow(verified_tbl) &&
                "tracking_id" %in% names(verified_tbl)
        ) {
            v_rows <- verified_tbl[verified_tbl$source_key == sk_i]
            v_tids <- as.character(v_rows$tracking_id)
            v_tids <- v_tids[!is.na(v_tids) & nzchar(v_tids)]
            if (length(v_tids)) {
                src_tracking_id <- v_tids[[1L]]
            }
        }
        src_calendar <- if (
            "calendar" %in%
                names(src_row) &&
                !is.na(src_row$calendar[[1L]]) &&
                nzchar(src_row$calendar[[1L]])
        ) {
            as.character(src_row$calendar[[1L]])
        } else if ("cf_calendar" %in% names(interp)) {
            cals <- unique(as.character(interp$cf_calendar))
            cals <- cals[!is.na(cals) & nzchar(cals)]
            if (length(cals)) cals[[1L]] else NA_character_
        } else {
            NA_character_
        }

        b_rows <- valid_blocks[valid_blocks$source_key == sk_i]
        ca_rows <- if (nrow(cand_tbl)) {
            rows_ca <- cand_tbl[cand_tbl$source_key == sk_i]
            if (nrow(rows_ca) && "priority" %in% names(rows_ca)) {
                rows_ca <- rows_ca[order(rows_ca$priority, na.last = TRUE)]
            }
            rows_ca
        } else {
            data.table::data.table()
        }
        v_rows <- if (!is.null(verified_tbl) && nrow(verified_tbl)) {
            verified_tbl[verified_tbl$source_key == sk_i]
        } else {
            data.table::data.table()
        }
        acq_method <- if ("acquisition_method" %in% names(src_row)) {
            tolower(state__nonempty_chr1(
                src_row$acquisition_method[[1L]],
                default = ""
            ))
        } else {
            ""
        }
        b_url <- if (nrow(b_rows) && "url" %in% names(b_rows)) {
            state__nonempty_chr1(
                state__chr_nonempty(trimws(as.character(b_rows$url))),
                default = NA_character_
            )
        } else {
            NA_character_
        }
        v_url <- if (nrow(v_rows) && "url" %in% names(v_rows)) {
            state__nonempty_chr1(
                state__chr_nonempty(trimws(as.character(v_rows$url))),
                default = NA_character_
            )
        } else {
            NA_character_
        }
        ca_url <- if (nrow(ca_rows) && "url" %in% names(ca_rows)) {
            state__nonempty_chr1(
                state__chr_nonempty(trimws(as.character(ca_rows$url))),
                default = NA_character_
            )
        } else {
            NA_character_
        }
        src_url_opendap <- if (
            !identical(acq_method, "http") && !is.na(b_url)
        ) {
            b_url
        } else if (!is.na(v_url)) {
            v_url
        } else if (!is.na(ca_url)) {
            ca_url
        } else {
            NA_character_
        }
        b_node <- if (nrow(b_rows) && "data_node" %in% names(b_rows)) {
            state__nonempty_chr1(
                state__chr_nonempty(trimws(as.character(b_rows$data_node))),
                default = NA_character_
            )
        } else {
            NA_character_
        }
        ca_node <- NA_character_
        if (nrow(ca_rows) && "data_node" %in% names(ca_rows)) {
            if (!is.na(src_url_opendap) && "url" %in% names(ca_rows)) {
                ca_hit <- ca_rows[as.character(ca_rows$url) == src_url_opendap]
                if (nrow(ca_hit)) {
                    ca_node <- state__nonempty_chr1(
                        state__chr_nonempty(trimws(as.character(
                            ca_hit$data_node
                        ))),
                        default = NA_character_
                    )
                }
            }
            if (is.na(ca_node)) {
                ca_node <- state__nonempty_chr1(
                    state__chr_nonempty(trimws(as.character(
                        ca_rows$data_node
                    ))),
                    default = NA_character_
                )
            }
        }
        src_data_node <- if (!is.na(b_node)) {
            b_node
        } else if (!is.na(ca_node)) {
            ca_node
        } else {
            u_for_host <- if (!is.na(src_url_opendap)) {
                src_url_opendap
            } else {
                state__nonempty_chr1(
                    state__chr_nonempty(trimws(state__chr(
                        src_row$url_download
                    ))),
                    default = NA_character_
                )
            }
            if (
                !is.na(u_for_host) &&
                    grepl("^https?://", u_for_host, ignore.case = TRUE)
            ) {
                h <- tryCatch(
                    query_result__url_host(u_for_host),
                    error = function(e) NA_character_
                )
                state__nonempty_chr1(
                    trimws(state__chr(h)),
                    default = NA_character_
                )
            } else {
                NA_character_
            }
        }

        file_df <- data.frame(
            file_key = file_key,
            query_id = q_id,
            esgf_id = NA_character_,
            dataset_id = src_dataset_id,
            master_id = src_row$logical_id[[1L]],
            instance_id = src_instance_id,
            version = src_row$version[[1L]],
            title = src_row$filename[[1L]],
            filename = src_row$filename[[1L]],
            tracking_id = src_tracking_id,
            checksum = chk,
            checksum_type = chk_type,
            size = sz,
            latest = TRUE,
            replica = FALSE,
            retracted = FALSE,
            deprecated = FALSE,
            data_node = src_data_node,
            activity_id = src_row$activity_id[[1L]],
            institution_id = src_row$institution_id[[1L]],
            source_id = src_row$source_id[[1L]],
            experiment_id = src_row$experiment_id[[1L]],
            variant_label = src_row$variant_label[[1L]],
            frequency = src_row$frequency[[1L]],
            table_id = src_row$table_id[[1L]],
            variable_id = src_row$variable_id[[1L]],
            grid_label = src_row$grid_label[[1L]],
            datetime_start = t_start,
            datetime_end = t_stop,
            actual_time_start = t_start,
            actual_time_end = t_stop,
            url_opendap = src_url_opendap,
            url_download = src_row$url_download[[1L]],
            local_path = NA_character_,
            local_artifact_id = NA_character_,
            created_at = now,
            stringsAsFactors = FALSE
        )
        plan_df <- data.frame(
            plan_id = plan_id,
            query_id = q_id,
            file_key = file_key,
            site_id = site@id,
            variable_id = src_row$variable_id[[1L]],
            lon = as.numeric(site@lon),
            lat = as.numeric(site@lat),
            method = spatial_method,
            time_start = t_start,
            time_stop = t_stop,
            status = "done",
            available_time_count = as.integer(nrow(interp)),
            attempt_count = 1L,
            last_error = NA_character_,
            created_at = now,
            updated_at = now,
            stringsAsFactors = FALSE
        )
        if (isTRUE(has_plan_calendar)) {
            plan_df$calendar <- src_calendar
        }
        row_meta <- list(
            plan_id = plan_id,
            file_key = file_key,
            query_id = q_id,
            site_id = site@id,
            source_id = src_row$source_id[[1L]],
            experiment_id = src_row$experiment_id[[1L]],
            variant_label = src_row$variant_label[[1L]],
            frequency = src_row$frequency[[1L]],
            table_id = src_row$table_id[[1L]],
            variable_id = src_row$variable_id[[1L]],
            variable = src_row$variable_id[[1L]],
            grid_label = src_row$grid_label[[1L]],
            method = spatial_method
        )
        for (col in names(row_meta)) {
            data.table::set(
                interp,
                j = col,
                value = rep(row_meta[[col]], nrow(interp))
            )
        }
        if ("source_key" %in% names(interp)) {
            data.table::set(interp, j = "source_key", value = NULL)
        }
        results <- store__write_extract_partitions(
            target_store,
            interp,
            data.table::as.data.table(plan_df),
            data.table::as.data.table(file_df),
            overwrite = overwrite,
            project = "CMIP6"
        )
        gs_df <- data.frame(
            source_row_id = vapply(
                seq_len(nrow(weights_tbl)),
                function(k) state__hash(plan_id, "grid", k),
                character(1L)
            ),
            plan_id = rep(plan_id, nrow(weights_tbl)),
            file_key = rep(file_key, nrow(weights_tbl)),
            query_id = rep(q_id, nrow(weights_tbl)),
            variable_id = rep(src_row$variable_id[[1L]], nrow(weights_tbl)),
            method = rep(spatial_method, nrow(weights_tbl)),
            source_index = as.integer(weights_tbl$source_index),
            role = as.character(weights_tbl$role),
            grid_lon = as.numeric(weights_tbl$grid_lon),
            grid_lat = as.numeric(weights_tbl$grid_lat),
            grid_elevation_m = rep(NA_real_, nrow(weights_tbl)),
            grid_dist_km = as.numeric(weights_tbl$grid_dist_km),
            weight = as.numeric(weights_tbl$weight),
            created_at = rep(now, nrow(weights_tbl)),
            stringsAsFactors = FALSE
        )

        plan_ids[[idx]] <- plan_id
        file_rows[[idx]] <- file_df
        plan_rows[[idx]] <- plan_df
        result_rows[[idx]] <- as.data.frame(results)
        grid_source_rows[[idx]] <- gs_df
        keep_out[[idx]] <- TRUE
    }

    written_idx <- which(vapply(file_rows, Negate(is.null), logical(1L)))
    if (length(written_idx)) {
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
            target_store,
            list(
                tx_spec("file_catalog", "file_key", file_rows[written_idx]),
                tx_spec("extraction_plan", "plan_id", plan_rows[written_idx]),
                tx_spec(
                    "extraction_result",
                    "plan_id",
                    result_rows[written_idx],
                    keys = unique(plan_ids[written_idx])
                ),
                tx_spec(
                    "extraction_grid_source",
                    "source_row_id",
                    grid_source_rows[written_idx]
                )
            ),
            store = target_store
        )
    }

    final_plan_ids <- unique(plan_ids[keep_out & nzchar(plan_ids)])
    list(
        plan_ids = final_plan_ids,
        query_id = q_id,
        matched_keys = active_keys[keep_out],
        sources = sources[sources$source_key %in% active_keys[keep_out]],
        complete = length(final_plan_ids) > 0L
    )
}
# }}}

# Open a manifest DuckDB connection read-only with bounded retries for
# transient cross-process lock release during background worker shutdown.
# subset_adapter__connect_read_only {{{
subset_adapter__connect_read_only <- function(
    db_path,
    timeout = 10,
    interval = 0.1
) {
    checkmate::assert_string(db_path, min.chars = 1L)
    checkmate::assert_number(timeout, lower = 0, finite = TRUE)
    checkmate::assert_number(interval, lower = 0.01, finite = TRUE)
    started <- Sys.time()
    repeat {
        conn <- tryCatch(
            ddb_connect(db_path, read_only = TRUE),
            error = identity
        )
        if (!inherits(conn, "error")) {
            return(conn)
        }
        elapsed <- as.numeric(difftime(Sys.time(), started, units = "secs"))
        if (!shift_run_store__manifest_locked(conn) || elapsed >= timeout) {
            stop(conn)
        }
        Sys.sleep(interval)
    }
}
# }}}

# Check whether a store's persisted subset_blocks completely cover a Stage 3
# shift_epw_future() batch (models, scenarios, reference historical years,
# transform variables, frequencies, and all sites by ID or <= 1e-6 deg coords).
# Enforces strict frequency matching so incompatible local frequencies fail
# explicitly instead of being resampled silently.
# subset_adapter__batch_discovery {{{
subset_adapter__batch_discovery <- function(
    store_root,
    climate,
    transforms,
    periods,
    references,
    sites,
    tol = 1e-6
) {
    db_path <- file.path(store_root, "manifest.duckdb")
    if (!file.exists(db_path)) {
        return(NULL)
    }
    conn <- subset_adapter__connect_read_only(db_path)
    on.exit(ddb_disconnect(conn), add = TRUE)
    tables <- ddb_list_tables(conn)
    if (
        !all(
            c(
                "subset_sources",
                "subset_blocks",
                "subset_links",
                "subset_neighborhoods",
                "subset_demands"
            ) %in%
                tables
        )
    ) {
        return(NULL)
    }
    sources <- subset_store__read_sources(conn)
    if (!nrow(sources)) {
        return(NULL)
    }
    links <- subset_read__links(conn)
    if (!nrow(links)) {
        return(NULL)
    }

    # Filter sources to the requested climate model/member/grid constraints.
    keep <- rep(TRUE, nrow(sources))
    if (length(climate@model)) {
        keep <- keep & sources$source_id %in% climate@model
    }
    if (length(climate@member)) {
        keep <- keep & sources$variant_label %in% climate@member
    }
    if (length(climate@grid)) {
        keep <- keep & sources$grid_label %in% climate@grid
    }
    scoped_sources <- sources[keep]
    if (!nrow(scoped_sources)) {
        return(NULL)
    }

    # Verify site coordinate coverage across all requested sites.
    site_objs <- sites$site
    n_sites <- length(site_objs)
    site_matched_keys <- vector("list", n_sites)
    for (si in seq_len(n_sites)) {
        s <- site_objs[[si]]
        sf <- data.table::data.table(
            site_id = s@id,
            lon = as.numeric(s@lon),
            lat = as.numeric(s@lat)
        )
        ml <- subset_adapter__match_links(links, sf, tol = tol)
        if (!nrow(ml)) {
            return(NULL)
        }
        site_matched_keys[[si]] <- collapse::funique(
            collapse::na_rm(ml$source_key),
            sort = FALSE
        )
    }
    common_site_keys <- Reduce(intersect, site_matched_keys)
    scoped_sources <- scoped_sources[
        scoped_sources$source_key %in% common_site_keys
    ]
    if (!nrow(scoped_sources)) {
        return(NULL)
    }

    # Verify native block completeness for candidate source_keys once.
    sk <- unique(scoped_sources$source_key)
    blocks <- subset_store__read_source_rows(conn, "subset_blocks", sk)
    if (!nrow(blocks)) {
        return(NULL)
    }
    valid_mask <- vapply(
        seq_len(nrow(blocks)),
        function(i) opendap__block_valid(blocks[i]),
        logical(1L)
    )
    valid_blocks <- blocks[valid_mask]
    if (!nrow(valid_blocks)) {
        return(NULL)
    }
    membership <- unique(subset_store__read_source_rows(
        conn,
        "subset_neighborhoods",
        sk
    ))
    demands <- subset_store__read_source_rows(conn, "subset_demands", sk)

    complete_sk <- unique(valid_blocks$source_key)
    scoped_sources <- scoped_sources[scoped_sources$source_key %in% complete_sk]
    if (!nrow(scoped_sources)) {
        return(NULL)
    }

    future_years <- sort(unique(as.integer(periods$year)))
    by_transform <- stats::setNames(
        vector("list", length(transforms)),
        names(transforms)
    )

    for (t_idx in seq_along(transforms)) {
        tr <- transforms[[t_idx]]
        t_key <- names(transforms)[[t_idx]]
        recipe <- transform__recipe(tr)
        req_vars <- epw_morph_variables(recipe)
        reqs <- morpher__variable_requirements(recipe)
        exp_freqs <- shift_spec__transform_cmip6_frequencies(
            tr,
            morpher__input_variables(recipe)
        )
        # Check strict frequency match on relevant scenario + variable sources.
        ref_spec <- references[[t_idx]]$reference
        needs_hist <- S7::S7_inherits(ref_spec, ShiftReferenceSpec) &&
            identical(ref_spec@mode, "historical")
        hist_exp <- if (needs_hist) ref_spec@experiment else character()
        hist_years <- if (needs_hist) {
            sort(unique(as.integer(ref_spec@periods$year)))
        } else {
            integer()
        }
        wanted_exps <- unique(c(climate@scenarios, hist_exp))
        all_recipe_vars <- unique(c(
            req_vars,
            unlist(reqs, use.names = FALSE)
        ))
        rel_sources <- scoped_sources[
            scoped_sources$experiment_id %in%
                wanted_exps &
                scoped_sources$variable_id %in% all_recipe_vars
        ]
        if (!nrow(rel_sources)) {
            return(NULL)
        }
        # Strict frequency enforcement (never silently resample day <-> mon).
        subset_adapter__check_frequency(
            sources = rel_sources,
            expected_frequencies = exp_freqs,
            context = paste0(tr@scale, "/", tr@method)
        )

        # Keep only sources matching the exact required frequency per variable.
        freq_ok <- vapply(
            seq_len(nrow(rel_sources)),
            function(i) {
                v <- rel_sources$variable_id[[i]]
                f <- rel_sources$frequency[[i]]
                if (!v %in% names(exp_freqs)) {
                    return(TRUE)
                }
                identical(f, unname(exp_freqs[[v]]))
            },
            logical(1L)
        )
        rel_sources <- rel_sources[freq_ok]
        if (!nrow(rel_sources)) {
            return(NULL)
        }

        # Check candidate (source_id, variant_label, grid_label) completeness.
        id_tbl <- unique(rel_sources[,
            c("source_id", "variant_label", "grid_label"),
            with = FALSE
        ])
        cand_rows <- vector("list", nrow(id_tbl))
        n_cand <- 0L
        for (ci in seq_len(nrow(id_tbl))) {
            sid <- id_tbl$source_id[[ci]]
            vl <- id_tbl$variant_label[[ci]]
            gl <- id_tbl$grid_label[[ci]]
            sub_s <- rel_sources[
                rel_sources$source_id == sid &
                    rel_sources$variant_label == vl &
                    rel_sources$grid_label == gl
            ]
            # Verify all required experiments (future scenarios plus historical
            # when required) share one consistent variable alternative per
            # canonical requirement and cover every requested year and site.
            exp_specs <- lapply(climate@scenarios, function(ex) {
                list(exp = ex, yrs = future_years)
            })
            if (needs_hist) {
                exp_specs <- c(
                    exp_specs,
                    list(list(exp = hist_exp, yrs = hist_years))
                )
            }
            exp_rows <- lapply(exp_specs, function(spec) {
                sub_s[sub_s$experiment_id == spec$exp]
            })
            if (any(vapply(exp_rows, nrow, integer(1L)) == 0L)) {
                next
            }
            var_covers_exp <- function(ex_s, av, yrs) {
                av_keys <- ex_s$source_key[ex_s$variable_id == av]
                if (!length(av_keys)) {
                    return(FALSE)
                }
                for (si in seq_len(n_sites)) {
                    s <- site_objs[[si]]
                    sf <- data.table::data.table(
                        site_id = s@id,
                        lon = as.numeric(s@lon),
                        lat = as.numeric(s@lat)
                    )
                    ml <- subset_adapter__match_links(
                        links[links$source_key %in% av_keys],
                        sf,
                        tol = tol
                    )
                    if (!nrow(ml)) {
                        return(FALSE)
                    }
                    cov <- opendap__coverage(
                        ml,
                        demands,
                        membership,
                        valid_blocks
                    )
                    ml_ok <- ml[cov$complete]
                    if (!nrow(ml_ok)) {
                        return(FALSE)
                    }
                    # Confirm requested years fall inside the intersection of
                    # committed link windows and physical file spans (never
                    # certify beyond what the stored file actually contains).
                    bounds <- subset_adapter__link_year_bounds(ml_ok, ex_s)
                    yrs_covered <- vapply(
                        yrs,
                        function(y) {
                            any(y >= bounds$start & y <= bounds$stop)
                        },
                        logical(1L)
                    )
                    if (!all(yrs_covered)) {
                        return(FALSE)
                    }
                }
                TRUE
            }
            all_reqs_ok <- TRUE
            for (rv in req_vars) {
                alts <- reqs[[rv]]
                if (is.null(alts)) {
                    alts <- list(rv)
                }
                satisfied <- FALSE
                for (alt in alts) {
                    alt_vars <- as.character(alt)
                    alt_ok <- TRUE
                    for (ei in seq_along(exp_specs)) {
                        ex_s <- exp_rows[[ei]]
                        yrs <- exp_specs[[ei]]$yrs
                        if (!all(alt_vars %in% unique(ex_s$variable_id))) {
                            alt_ok <- FALSE
                            break
                        }
                        for (av in alt_vars) {
                            if (!var_covers_exp(ex_s, av, yrs)) {
                                alt_ok <- FALSE
                                break
                            }
                        }
                        if (!alt_ok) {
                            break
                        }
                    }
                    if (alt_ok) {
                        satisfied <- TRUE
                        break
                    }
                }
                if (!satisfied) {
                    all_reqs_ok <- FALSE
                    break
                }
            }
            if (!all_reqs_ok) {
                next
            }
            tbl_map <- stats::setNames(
                vapply(
                    names(exp_freqs),
                    function(v) {
                        rows_v <- sub_s[sub_s$variable_id == v]
                        if (nrow(rows_v)) {
                            rows_v$table_id[[1L]]
                        } else {
                            NA_character_
                        }
                    },
                    character(1L)
                ),
                names(exp_freqs)
            )
            tbl_map <- tbl_map[!is.na(tbl_map) & nzchar(tbl_map)]
            n_cand <- n_cand + 1L
            cand_rows[[n_cand]] <- data.table::data.table(
                identity = paste(sid, vl, gl, sep = "\r"),
                source_id = sid,
                variant_label = vl,
                grid_label = gl,
                complete = TRUE,
                frequency_spec = list(as.list(exp_freqs)),
                table = list(if (length(tbl_map)) as.list(tbl_map) else NULL)
            )
        }
        if (!n_cand) {
            return(NULL)
        }
        by_transform[[t_key]] <- data.table::rbindlist(
            cand_rows[seq_len(n_cand)],
            use.names = TRUE,
            fill = TRUE
        )
    }

    # Mirror shift_batch__discover_candidates() common/per-transform pooling,
    # returning NULL (for clean ESGF fallback) whenever the local store holds
    # fewer models than requested.
    pool_has_requested <- function(tbl) {
        if (!nrow(tbl)) {
            return(FALSE)
        }
        if (length(climate@model)) {
            return(!length(setdiff(climate@model, tbl$source_id)))
        }
        if (!is.null(climate@n_models)) {
            return(
                length(collapse::funique(tbl$source_id, sort = FALSE)) >=
                    climate@n_models
            )
        }
        TRUE
    }
    if (isTRUE(climate@common) && length(by_transform) > 1L) {
        common_ids <- Reduce(
            intersect,
            lapply(by_transform, function(x) x$identity)
        )
        if (!length(common_ids)) {
            return(NULL)
        }
        combined_dt <- data.table::rbindlist(
            by_transform,
            use.names = TRUE,
            fill = TRUE
        )
        identities <- unique(
            combined_dt[combined_dt$identity %in% common_ids],
            by = "identity"
        )
        if (!pool_has_requested(identities)) {
            return(NULL)
        }
        selected <- shift_batch__select_models(
            identities,
            climate,
            "the common pool"
        )
        pools <- rep(list(selected), length(transforms))
    } else {
        for (key in names(by_transform)) {
            if (!pool_has_requested(by_transform[[key]])) {
                return(NULL)
            }
        }
        pools <- lapply(names(by_transform), function(key) {
            shift_batch__select_models(
                data.table::copy(by_transform[[key]]),
                climate,
                key
            )
        })
    }
    names(pools) <- names(transforms)
    selection <- data.table::rbindlist(
        lapply(pools, function(rows) {
            rows[,
                c("identity", "source_id", "variant_label", "grid_label"),
                with = FALSE
            ]
        }),
        idcol = "transform_key"
    )
    identities <- unique(
        data.table::rbindlist(pools, use.names = TRUE, fill = TRUE),
        by = "identity"
    )
    if (
        length(climate@model) &&
            length(setdiff(climate@model, identities$source_id))
    ) {
        return(NULL)
    }
    list(
        identities = identities[],
        candidates = by_transform,
        selection = selection[],
        from_subset_store = TRUE
    )
}
# }}}

# Attempt to satisfy a ShiftPlan child workflow completely from a local
# subset_blocks store (zero ESGF / OPeNDAP / HTTP calls). Returns NULL when
# the local subset store does not cover the child's full demand so the caller
# falls back cleanly to standard remote resolution and extraction.
# subset_adapter__child_extract {{{
subset_adapter__child_extract <- function(ctx) {
    subset_store <- shift_stage__coalesce(
        ctx$meta$subset_store,
        reanalysis_store__infer_batch_root(ctx$store$path)
    )
    if (
        is.null(subset_store) ||
            !file.exists(file.path(subset_store, "manifest.duckdb"))
    ) {
        return(NULL)
    }
    climate_spec <- ctx$meta$climate
    if (
        is.null(climate_spec) || !S7::S7_inherits(climate_spec, ShiftCmip6Spec)
    ) {
        return(NULL)
    }
    recipe <- ctx$meta$recipe
    req_vars <- morpher__input_variables(recipe)
    exp_freqs <- shift_spec__transform_cmip6_frequencies(
        ctx$meta$transform,
        req_vars
    )
    site <- ctx$meta$site
    spatial_method <- ctx$control@extraction_method
    future_years <- sort(unique(as.integer(ctx$meta$periods$year)))
    needs_hist <- S7::S7_inherits(ctx$meta$reference, ShiftReferenceSpec) &&
        identical(ctx$meta$reference@mode, "historical")

    # Pre-validate FULL coverage (every scenario, optional historical, every
    # required recipe variable / hurs alternative, and every requested year)
    # BEFORE writing anything into ctx$store so partial root stores fall back
    # cleanly to remote ESGF/OPeNDAP without partial store mutations.
    t_key <- paste(
        ctx$meta$transform@scale,
        ctx$meta$transform@method,
        sep = "-"
    )
    ref_list <- list(list(
        reference = if (needs_hist) ctx$meta$reference else NULL,
        observed_reference = ctx$meta$observed_reference
    ))
    site_tbl <- data.table::data.table(
        site_id = site@id,
        site = list(site)
    )
    verified <- subset_adapter__batch_discovery(
        store_root = subset_store,
        climate = climate_spec,
        transforms = stats::setNames(list(ctx$meta$transform), t_key),
        periods = ctx$meta$periods,
        references = ref_list,
        sites = site_tbl
    )
    if (is.null(verified)) {
        return(NULL)
    }

    future_mat <- subset_adapter__materialize_to_store(
        source_store = subset_store,
        target_store = ctx$store,
        site = site,
        experiments = climate_spec@scenarios,
        variables = req_vars,
        expected_frequencies = exp_freqs,
        years = future_years,
        models = climate_spec@model,
        members = climate_spec@member,
        grids = climate_spec@grid,
        spatial_method = spatial_method,
        overwrite = ctx$overwrite
    )
    if (!isTRUE(future_mat$complete) || !length(future_mat$plan_ids)) {
        return(NULL)
    }

    ref_mat <- NULL
    if (needs_hist) {
        ref_years <- sort(unique(as.integer(ctx$meta$reference@periods$year)))
        ref_mat <- subset_adapter__materialize_to_store(
            source_store = subset_store,
            target_store = ctx$store,
            site = site,
            experiments = ctx$meta$reference@experiment,
            variables = req_vars,
            expected_frequencies = exp_freqs,
            years = ref_years,
            models = climate_spec@model,
            members = climate_spec@member,
            grids = climate_spec@grid,
            spatial_method = spatial_method,
            overwrite = ctx$overwrite
        )
        if (!isTRUE(ref_mat$complete) || !length(ref_mat$plan_ids)) {
            return(NULL)
        }
    }

    future_cov <- ctx$store$coverage(plan_id = future_mat$plan_ids)
    future_climate <- shift_stage__new(
        ShiftClimate,
        "climate",
        store_path = ctx$store$path,
        ids = list(
            query_id = future_mat$query_id,
            plan_id = future_mat$plan_ids
        ),
        meta = list(
            site = site,
            periods = ctx$meta$periods,
            variables = unique(future_cov$variable_id),
            coverage = future_cov,
            reused_from_subset_store = subset_store
        ),
        diagnostics = shift_stage__diagnostics_from_coverage(future_cov)
    )
    future_climate <- shift_climate__derive_hurs_climate(
        future_climate,
        recipe,
        overwrite = ctx$overwrite,
        resume = ctx$resume,
        reporter = ctx$reporter
    )
    future_cov <- shift_coverage(future_climate)

    ref_climate <- NULL
    ref_cov <- data.table::data.table()
    if (needs_hist) {
        ref_cov <- ctx$store$coverage(plan_id = ref_mat$plan_ids)
        ref_climate <- shift_stage__new(
            ShiftClimate,
            "climate",
            store_path = ctx$store$path,
            ids = list(
                query_id = ref_mat$query_id,
                plan_id = ref_mat$plan_ids
            ),
            meta = list(
                site = site,
                periods = ctx$meta$reference@periods,
                variables = unique(ref_cov$variable_id),
                coverage = ref_cov,
                reused_from_subset_store = subset_store
            ),
            diagnostics = shift_stage__diagnostics_from_coverage(ref_cov)
        )
        ref_climate <- shift_climate__derive_hurs_climate(
            ref_climate,
            recipe,
            overwrite = ctx$overwrite,
            resume = ctx$resume,
            reporter = ctx$reporter
        )
        ref_cov <- shift_coverage(ref_climate)
    }

    # Build selection table matching shift_resolve__resolved_expected_cases().
    sel_dt <- unique(future_mat$sources[,
        c(
            "source_id",
            "variant_label",
            "grid_label",
            "variable_id",
            "table_id",
            "frequency"
        ),
        with = FALSE
    ])
    data.table::set(sel_dt, j = "required", value = TRUE)
    data.table::set(
        sel_dt,
        j = "reference_table_id",
        value = if (needs_hist && nrow(ref_mat$sources)) {
            ref_mat$sources$table_id[match(
                sel_dt$variable_id,
                ref_mat$sources$variable_id
            )]
        } else {
            NA_character_
        }
    )
    data.table::set(
        sel_dt,
        j = "reference_frequency",
        value = if (needs_hist && nrow(ref_mat$sources)) {
            ref_mat$sources$frequency[match(
                sel_dt$variable_id,
                ref_mat$sources$variable_id
            )]
        } else {
            NA_character_
        }
    )
    # Pass deduplicated model identities to resolved_expected_cases() so
    # multi-variable transforms never emit N-times duplicate case rows.
    case_identities <- unique(sel_dt[,
        c("source_id", "variant_label", "grid_label"),
        with = FALSE
    ])
    cases <- shift_resolve__resolved_expected_cases(ctx$plan, case_identities)
    resolved <- list(
        index_node = "local:subset_blocks",
        selection = as.data.frame(sel_dt),
        member = unique(sel_dt$variant_label),
        grid = unique(sel_dt$grid_label),
        partitions = shift_print__format_cmip6_partitions(sel_dt)
    )
    ctx$plan@meta$resolved <- resolved
    shift_run_store__run_update(
        ctx$store,
        ctx$run_id,
        resolved_spec_json = shift_persist__spec_json(resolved),
        query_id = future_mat$query_id,
        reference_query_id = if (needs_hist) ref_mat$query_id else NA_character_
    )
    shift_run_store__cases_write(ctx$store, ctx$run_id, cases)
    ctx$reporter$cases_updated(cases)

    list(
        cases = cases,
        extracted = list(
            climate = future_climate,
            reference_climate = ref_climate,
            coverages = list(future = future_cov, reference = ref_cov),
            method_reference = shift_stage__coalesce(
                ref_climate,
                ctx$meta$reference
            )
        ),
        reference_stage = if (needs_hist) ref_climate else NULL
    )
}
# }}}

# vim: fdm=marker :
