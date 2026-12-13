#' @include repro-core.R product-id.R subset-store.R subset-adapter.R reanalysis-store.R
NULL

# Independent CMIP6 (`extract_cmip6`: `subset_blocks` and staged
# `extraction_plan`) and ERA5 (`extract_era5`) extraction Spec/Lock exporter.
#
# All builders produce JSON-AST lists strictly conforming to
# `inst/extdata/schema/spec.schema.json` and `lock.schema.json`, with zero
# credentials and zero machine-specific absolute paths.

# Dispatch predicate called by R/repro-core.R for ShiftClimate stages.
# repro_extract__handles {{{
repro_extract__handles <- function(x) {
    S7::S7_inherits(x, ShiftClimate)
}
# }}}

# Determine whether a ShiftClimate stage is an ERA5 reanalysis extraction
# (`"extract_era5"`) or a CMIP6 extraction (`"extract_cmip6"`).
# repro_extract__climate_pipeline {{{
repro_extract__climate_pipeline <- function(x, store_path = NULL) {
    meta <- x@meta
    if (S7::S7_inherits(meta$source, ShiftReanalysisSpec)) {
        return("extract_era5")
    }
    if (!is.null(meta$reanalysis_store)) {
        return("extract_era5")
    }
    ds_id <- state__nonempty_chr1(meta$dataset_id, default = NULL)
    if (!is.null(ds_id) && grepl("^reanalysis-era", tolower(ds_id))) {
        return("extract_era5")
    }
    if (identical(meta$storage, "subset_blocks")) {
        return("extract_cmip6")
    }
    sp <- state__coalesce(store_path, x@store_path)
    db_path <- if (!is.null(sp)) file.path(sp, "manifest.duckdb") else NULL
    plan_ids <- as.character(x@ids$plan_id)
    if (
        !is.null(db_path) &&
            file.exists(db_path) &&
            length(plan_ids) > 0L
    ) {
        conn <- ddb_connect(db_path, read_only = TRUE)
        on.exit(try(ddb_disconnect(conn), silent = TRUE), add = TRUE)
        if (
            all(c("extraction_plan", "file_catalog") %in% ddb_list_tables(conn))
        ) {
            plans <- store_catalog__read_in(
                conn,
                "extraction_plan",
                "plan_id",
                plan_ids
            )
            if (nrow(plans)) {
                fc <- store_catalog__read_in(
                    conn,
                    "file_catalog",
                    "file_key",
                    unique(plans$file_key)
                )
                if (
                    nrow(fc) &&
                        all(tolower(fc$activity_id) %in% "reanalysis")
                ) {
                    return("extract_era5")
                }
            }
        }
    }
    "extract_cmip6"
}
# }}}

# Convert a ShiftSite or site descriptor list into spec.schema.json#/$defs/site.
# repro_extract__site_to_spec {{{
repro_extract__site_to_spec <- function(site, base_dir = NULL) {
    if (S7::S7_inherits(site, ShiftSite)) {
        meta <- if (is.list(site@metadata)) site@metadata else list()
        epw_path <- state__nonempty_chr1(site@epw, default = NULL)
        epw_loc <- if (!is.null(epw_path) && file.exists(epw_path)) {
            tryCatch(shift_spec__epw_location(epw_path), error = function(e) {
                NULL
            })
        } else {
            NULL
        }
        epw_sha <- if (!is.null(epw_path) && file.exists(epw_path)) {
            tryCatch(repro__sha256_file(epw_path), error = function(e) NULL)
        } else {
            NULL
        }
        tz <- repro__num_or_null(state__coalesce(
            meta$timezone,
            if (is.list(epw_loc)) {
                state__coalesce(epw_loc$time_zone, epw_loc$timezone)
            } else {
                NULL
            }
        ))
        elev <- repro__num_or_null(state__coalesce(
            meta$elevation,
            if (is.list(epw_loc)) epw_loc$elevation else NULL
        ))
        elev_src <- if (!is.null(meta$elevation)) {
            "explicit"
        } else if (!is.null(epw_loc) && !is.null(epw_loc$elevation)) {
            "epw"
        } else {
            NULL
        }
        extra_meta <- meta[setdiff(
            names(meta),
            c(
                "timezone",
                "elevation",
                "elevation_source",
                "city",
                "state",
                "country",
                "wmo_number"
            )
        )]
        extra_meta <- if (length(extra_meta) && !is.null(names(extra_meta))) {
            repro__json_object(extra_meta)
        } else {
            NULL
        }
        return(list(
            id = as.character(site@id)[[1L]],
            label = state__nonempty_chr1(site@label, default = NULL),
            lon = repro__num_or_null(site@lon),
            lat = repro__num_or_null(site@lat),
            timezone = tz,
            elevation = elev,
            elevation_source = elev_src,
            city = state__nonempty_chr1(
                state__coalesce(
                    meta$city,
                    if (is.list(epw_loc)) epw_loc$city else NULL
                ),
                default = NULL
            ),
            state = state__nonempty_chr1(
                state__coalesce(
                    meta$state,
                    if (is.list(epw_loc)) {
                        state__coalesce(epw_loc$state_province, epw_loc$state)
                    } else {
                        NULL
                    }
                ),
                default = NULL
            ),
            country = state__nonempty_chr1(
                state__coalesce(
                    meta$country,
                    if (is.list(epw_loc)) epw_loc$country else NULL
                ),
                default = NULL
            ),
            wmo_number = state__nonempty_chr1(
                state__coalesce(
                    meta$wmo_number,
                    if (is.list(epw_loc)) epw_loc$wmo_number else NULL
                ),
                default = NULL
            ),
            epw_hint = repro__rel_path_hint(epw_path, base_dir = base_dir),
            epw_sha256 = repro__sha256_or_null(epw_sha),
            metadata = extra_meta
        ))
    }
    if (is.list(site)) {
        elev_src <- state__nonempty_chr1(site$elevation_source, default = NULL)
        if (
            !is.null(elev_src) &&
                !elev_src %in%
                    c("explicit", "epw", "era5_geopotential", "none")
        ) {
            elev_src <- NULL
        }
        return(list(
            id = state__nonempty_chr1(
                state__coalesce(site$id, site$site_id),
                default = "site"
            ),
            label = state__nonempty_chr1(site$label, default = NULL),
            lon = repro__num_or_null(state__coalesce(
                site$lon,
                site$longitude
            )),
            lat = repro__num_or_null(state__coalesce(
                site$lat,
                site$latitude
            )),
            timezone = repro__num_or_null(state__coalesce(
                site$timezone,
                site$time_zone
            )),
            elevation = repro__num_or_null(site$elevation),
            elevation_source = elev_src,
            city = state__nonempty_chr1(site$city, default = NULL),
            state = state__nonempty_chr1(
                state__coalesce(site$state, site$state_province),
                default = NULL
            ),
            country = state__nonempty_chr1(site$country, default = NULL),
            wmo_number = state__nonempty_chr1(site$wmo_number, default = NULL),
            epw_hint = repro__rel_path_hint(site$epw_hint, base_dir = base_dir),
            epw_sha256 = repro__sha256_or_null(site$epw_sha256),
            metadata = NULL
        ))
    }
    cli::cli_abort("Unsupported site descriptor for extraction Spec export.")
}
# }}}

# Normalize a ShiftClimate's sites metadata into a list of site spec objects.
# repro_extract__climate_sites {{{
repro_extract__climate_sites <- function(x, fallback_dt = NULL) {
    meta <- x@meta
    raw_sites <- NULL
    if (!is.null(meta$sites)) {
        if (S7::S7_inherits(meta$sites, ShiftSites)) {
            raw_sites <- meta$sites@sites
        } else if (S7::S7_inherits(meta$sites, ShiftSite)) {
            raw_sites <- list(meta$sites)
        } else if (is.list(meta$sites)) {
            raw_sites <- meta$sites
        }
    }
    if (is.null(raw_sites) && !is.null(meta$site)) {
        if (S7::S7_inherits(meta$site, ShiftSites)) {
            raw_sites <- meta$site@sites
        } else if (S7::S7_inherits(meta$site, ShiftSite)) {
            raw_sites <- list(meta$site)
        } else if (is.list(meta$site)) {
            raw_sites <- list(meta$site)
        }
    }
    if (length(raw_sites)) {
        return(repro__dedup_sites(lapply(
            raw_sites,
            repro_extract__site_to_spec,
            base_dir = x@store_path
        )))
    }
    if (is.data.frame(fallback_dt) && nrow(fallback_dt)) {
        uniq <- unique(fallback_dt[,
            intersect(c("site_id", "lon", "lat"), names(fallback_dt)),
            with = FALSE
        ])
        return(repro__dedup_sites(lapply(
            seq_len(nrow(uniq)),
            function(i) {
                repro_extract__site_to_spec(list(
                    id = as.character(uniq$site_id[[i]]),
                    lon = if ("lon" %in% names(uniq)) uniq$lon[[i]] else NULL,
                    lat = if ("lat" %in% names(uniq)) uniq$lat[[i]] else NULL
                ))
            }
        )))
    }
    repro__json_array(list(repro_extract__site_to_spec(list(id = "site"))))
}
# }}}

# Build a `spatial_neighborhood` Lock entry from a subset_neighborhoods 2x2
# corner set, computing deterministic spatial weights via
# subset_adapter__corner_weights() while retaining all 4 stored 2x2 corners.
# repro_extract__subset_spatial_entry {{{
repro_extract__subset_spatial_entry <- function(
    site_id,
    variable_id,
    source_key,
    extraction_method,
    target_lon,
    target_lat,
    corners_dt,
    native_calendar = NULL
) {
    method <- if (
        extraction_method %in% c("nearest", "idw", "bilinear", "mean")
    ) {
        extraction_method
    } else {
        "nearest"
    }
    weights_tbl <- tryCatch(
        subset_adapter__corner_weights(
            corners = corners_dt,
            lat = as.numeric(target_lat),
            lon = as.numeric(target_lon),
            method = method
        ),
        error = function(e) NULL
    )

    dt <- unique(
        data.table::as.data.table(data.table::copy(corners_dt))[,
            intersect(
                c("ind_lat", "ind_lon", "grid_lat", "grid_lon", "role"),
                names(corners_dt)
            ),
            with = FALSE
        ],
        by = c("ind_lat", "ind_lon")
    )
    target_lon_grid <- dataset__normalize_lon_for_grid(
        as.numeric(target_lon),
        dt$grid_lon
    )
    dists <- tunnel_dist(
        dt$grid_lat,
        dt$grid_lon,
        as.numeric(target_lat),
        target_lon_grid
    )
    weights <- rep(0, nrow(dt))
    if (is.data.frame(weights_tbl) && nrow(weights_tbl)) {
        w_keys <- paste(weights_tbl$ind_lat, weights_tbl$ind_lon, sep = ":")
        d_keys <- paste(dt$ind_lat, dt$ind_lon, sep = ":")
        pos <- match(d_keys, w_keys)
        hit <- !is.na(pos)
        if (any(hit)) {
            weights[hit] <- as.numeric(weights_tbl$weight[pos[hit]])
            if ("grid_dist_km" %in% names(weights_tbl)) {
                dists[hit] <- as.numeric(weights_tbl$grid_dist_km[pos[hit]])
            }
        }
    } else if (nrow(dt)) {
        weights <- rep(1 / nrow(dt), nrow(dt))
    }

    role_order <- c("lower_left", "lower_right", "upper_left", "upper_right")
    ord <- order(
        match(as.character(dt$role), role_order, nomatch = 99L),
        dt$ind_lat,
        dt$ind_lon
    )
    dt <- dt[ord]
    dists <- dists[ord]
    weights <- weights[ord]

    corner_items <- lapply(seq_len(nrow(dt)), function(k) {
        w_val <- max(0, min(1, as.numeric(weights[[k]])))
        d_val <- max(0, as.numeric(dists[[k]]))
        list(
            role = state__nonempty_chr1(
                dt$role[[k]],
                default = paste0("corner_", k)
            ),
            grid_lon = as.numeric(dt$grid_lon[[k]]),
            grid_lat = as.numeric(dt$grid_lat[[k]]),
            grid_elevation_m = NULL,
            grid_dist_km = if (is.finite(d_val)) d_val else NULL,
            weight = if (is.finite(w_val)) w_val else 0
        )
    })

    list(
        site_id = as.character(site_id)[[1L]],
        variable_id = as.character(variable_id)[[1L]],
        source_key = state__nonempty_chr1(source_key, default = NULL),
        extraction_method = method,
        target_lon = as.numeric(target_lon),
        target_lat = as.numeric(target_lat),
        native_calendar = state__nonempty_chr1(native_calendar, default = NULL),
        corners = repro__json_array(corner_items)
    )
}
# }}}

# Strip credential-like keys from arbitrary option lists before serializing into
# Spec or Lock.
# repro_extract__sanitize_options {{{
repro_extract__sanitize_options <- function(opts) {
    if (!is.list(opts) || !length(opts)) {
        return(NULL)
    }
    nms <- names(opts)
    if (is.null(nms)) {
        return(NULL)
    }
    secret_pat <- "(api_?key|cds_?key|token|secret|password|passwd|credential|auth|cdsapirc)"
    keep <- !is.na(nms) & nzchar(nms) & !grepl(secret_pat, tolower(nms))
    out <- opts[keep]
    if (!length(out)) NULL else repro__json_object(out)
}
# }}}

# Build Spec for independent CMIP6 extraction (subset_blocks or staged plan).
# repro_extract__build_spec_cmip6 {{{
repro_extract__build_spec_cmip6 <- function(
    x,
    store = NULL,
    external_references = NULL
) {
    store_path <- state__coalesce(store, x@store_path)
    meta <- x@meta
    is_subset <- identical(meta$storage, "subset_blocks")
    db_path <- if (!is.null(store_path)) {
        file.path(store_path, "manifest.duckdb")
    } else {
        NULL
    }

    links_dt <- data.table::data.table()
    sources_dt <- data.table::data.table()
    plans_dt <- data.table::data.table()
    fc_dt <- data.table::data.table()
    res_dt <- data.table::data.table()

    if (!is.null(db_path) && file.exists(db_path)) {
        conn <- ddb_connect(db_path, read_only = TRUE)
        on.exit(try(ddb_disconnect(conn), silent = TRUE), add = TRUE)
        tables <- ddb_list_tables(conn)
        if (is_subset) {
            req_ids <- as.character(x@ids$request_id)
            sk <- as.character(x@ids$source_keys)
            if ("subset_links" %in% tables) {
                links_dt <- if (length(req_ids)) {
                    store_catalog__read_in(
                        conn,
                        "subset_links",
                        "request_id",
                        req_ids
                    )
                } else if (length(sk)) {
                    subset_store__read_source_rows(conn, "subset_links", sk)
                } else {
                    subset_store__read_table(conn, "subset_links")
                }
            }
            if (!length(sk) && nrow(links_dt)) {
                sk <- unique(collapse::na_rm(as.character(links_dt$source_key)))
            }
            sources_dt <- subset_store__read_sources(
                conn,
                if (length(sk)) sk else NULL
            )
        } else {
            plan_ids <- as.character(x@ids$plan_id)
            if (length(plan_ids) && "extraction_plan" %in% tables) {
                plans_dt <- store_catalog__read_in(
                    conn,
                    "extraction_plan",
                    "plan_id",
                    plan_ids
                )
            }
            if (nrow(plans_dt) && "file_catalog" %in% tables) {
                fc_dt <- store_catalog__read_in(
                    conn,
                    "file_catalog",
                    "file_key",
                    unique(plans_dt$file_key)
                )
            }
            if (length(plan_ids) && "extraction_result" %in% tables) {
                res_dt <- store_catalog__read_in(
                    conn,
                    "extraction_result",
                    "plan_id",
                    plan_ids
                )
            }
        }
    }

    sites_spec <- repro_extract__climate_sites(
        x,
        fallback_dt = if (is_subset) links_dt else plans_dt
    )

    cmip6_spec <- if (S7::S7_inherits(meta$climate, ShiftCmip6Spec)) {
        meta$climate
    } else {
        NULL
    }
    meta_dt <- if (is_subset) sources_dt else fc_dt

    model_val <- if (!is.null(cmip6_spec) && !is.null(cmip6_spec@model)) {
        if (is.numeric(cmip6_spec@model) && length(cmip6_spec@model) == 1L) {
            repro__int_or_null(cmip6_spec@model, lower = 1L)
        } else {
            repro__str_array_or_null(cmip6_spec@model)
        }
    } else if (nrow(meta_dt) && "source_id" %in% names(meta_dt)) {
        repro__str_array_or_null(meta_dt$source_id)
    } else {
        NULL
    }

    scenarios_val <- if (!is.null(cmip6_spec)) {
        repro__str_array_or_null(cmip6_spec@scenarios)
    } else if (nrow(meta_dt) && "experiment_id" %in% names(meta_dt)) {
        repro__str_array_or_null(meta_dt$experiment_id)
    } else {
        NULL
    }

    member_val <- if (!is.null(cmip6_spec) && length(cmip6_spec@member)) {
        repro__str_array_or_null(cmip6_spec@member)
    } else if (nrow(meta_dt) && "variant_label" %in% names(meta_dt)) {
        repro__str_array_or_null(meta_dt$variant_label)
    } else {
        NULL
    }

    grid_raw <- if (!is.null(cmip6_spec) && length(cmip6_spec@grid)) {
        cmip6_spec@grid
    } else if (nrow(meta_dt) && "grid_label" %in% names(meta_dt)) {
        unique(collapse::na_rm(as.character(meta_dt$grid_label)))
    } else {
        NULL
    }
    grid_val <- if (is.null(grid_raw) || !length(grid_raw)) {
        NULL
    } else if (length(grid_raw) == 1L) {
        state__nonempty_chr1(grid_raw, default = NULL)
    } else {
        repro__str_array_or_null(grid_raw)
    }

    vars_val <- repro__str_array_or_null(state__coalesce(
        meta$variables,
        if (nrow(meta_dt) && "variable_id" %in% names(meta_dt)) {
            meta_dt$variable_id
        } else {
            NULL
        }
    ))
    freq_val <- repro__str_or_array_or_map(state__coalesce(
        meta$frequencies,
        if (nrow(meta_dt) && "frequency" %in% names(meta_dt)) {
            meta_dt$frequency
        } else {
            NULL
        }
    ))
    table_val <- repro__str_or_array_or_map(
        if (nrow(meta_dt) && "table_id" %in% names(meta_dt)) {
            meta_dt$table_id
        } else {
            NULL
        }
    )
    activity_val <- if (!is.null(cmip6_spec)) {
        state__nonempty_chr1(cmip6_spec@activity, default = NULL)
    } else if (nrow(meta_dt) && "activity_id" %in% names(meta_dt)) {
        vals <- unique(collapse::na_rm(as.character(meta_dt$activity_id)))
        if (length(vals)) vals[[1L]] else NULL
    } else {
        NULL
    }
    acq_val <- state__nonempty_chr1(
        state__coalesce(
            meta$acquisition,
            if (is_subset) "subset_blocks" else "auto"
        ),
        default = NULL
    )
    if (
        !is.null(acq_val) &&
            !acq_val %in% c("auto", "opendap", "http", "subset_blocks")
    ) {
        acq_val <- "auto"
    }

    periods_val <- repro__periods_to_spec(
        periods = meta$periods,
        years = meta$years
    )
    if (is.null(periods_val)) {
        yrs <- integer()
        if (is_subset && nrow(links_dt)) {
            s_yr <- suppressWarnings(as.integer(substr(
                links_dt$time_start,
                1L,
                4L
            )))
            e_yr <- suppressWarnings(as.integer(substr(
                links_dt$time_stop,
                1L,
                4L
            )))
            if (any(!is.na(s_yr)) && any(!is.na(e_yr))) {
                yrs <- seq.int(min(s_yr, na.rm = TRUE), max(e_yr, na.rm = TRUE))
            }
        } else if (nrow(res_dt) && "year" %in% names(res_dt)) {
            yrs <- sort(unique(as.integer(collapse::na_rm(res_dt$year))))
        } else if (nrow(plans_dt)) {
            s_yr <- suppressWarnings(as.integer(format(
                plans_dt$time_start,
                "%Y",
                tz = "UTC"
            )))
            e_yr <- suppressWarnings(as.integer(format(
                plans_dt$time_stop,
                "%Y",
                tz = "UTC"
            )))
            if (any(!is.na(s_yr)) && any(!is.na(e_yr))) {
                yrs <- seq.int(min(s_yr, na.rm = TRUE), max(e_yr, na.rm = TRUE))
            }
        }
        periods_val <- if (length(yrs)) {
            repro__json_array(as.integer(yrs))
        } else {
            "unspecified"
        }
    }

    ext_method <- state__nonempty_chr1(
        state__coalesce(
            meta$extraction_method,
            if (nrow(plans_dt)) plans_dt$method[[1L]] else NULL
        ),
        default = "nearest"
    )
    if (!ext_method %in% c("nearest", "idw", "bilinear", "mean")) {
        ext_method <- "nearest"
    }

    cmip6_obj <- list(
        provider = "cmip6",
        model = model_val,
        scenarios = scenarios_val,
        member = member_val,
        grid = grid_val,
        variables = vars_val,
        frequency = freq_val,
        table = table_val,
        activity = activity_val,
        common = if (!is.null(cmip6_spec)) {
            repro__bool_or_null(cmip6_spec@common)
        } else {
            NULL
        },
        index_nodes = if (!is.null(cmip6_spec)) {
            repro__str_array_or_null(cmip6_spec@index_nodes)
        } else {
            NULL
        },
        data_node = if (!is.null(cmip6_spec)) {
            repro__str_array_or_null(cmip6_spec@data_node)
        } else {
            NULL
        },
        acquisition = acq_val,
        filters = if (
            !is.null(cmip6_spec) &&
                is.list(cmip6_spec@filters) &&
                length(cmip6_spec@filters)
        ) {
            repro__json_object(cmip6_spec@filters)
        } else {
            NULL
        }
    )

    list(
        `$schema` = REPRO_SPEC_SCHEMA_URI,
        schema_version = REPRO_SCHEMA_VERSION,
        pipeline = "extract_cmip6",
        sites = sites_spec,
        sources = list(cmip6 = cmip6_obj),
        periods = periods_val,
        transforms = NULL,
        reference = NULL,
        calibration = NULL,
        aggregate = NULL,
        control = list(extraction_method = ext_method),
        external_references = external_references
    )
}
# }}}

# Extract a non-empty scalar character value from the first row of a data.table
# when present, returning `default` otherwise.
# repro_extract__row_chr1 {{{
repro_extract__row_chr1 <- function(row, col, default = NULL) {
    if (nrow(row) && col %in% names(row)) {
        state__nonempty_chr1(row[[col]][[1L]], default = default)
    } else {
        default
    }
}
# }}}

# Load DuckDB tables, canonical replicas, and calendar map for CMIP6
# `subset_blocks` Lock export.
# repro_extract__cmip6_subset_context {{{
repro_extract__cmip6_subset_context <- function(conn, tables, x, meta) {
    req_ids <- as.character(x@ids$request_id)
    sk <- as.character(x@ids$source_keys)
    links_dt <- if ("subset_links" %in% tables) {
        if (length(req_ids)) {
            store_catalog__read_in(
                conn,
                "subset_links",
                "request_id",
                req_ids
            )
        } else if (length(sk)) {
            subset_store__read_source_rows(conn, "subset_links", sk)
        } else {
            subset_store__read_table(conn, "subset_links")
        }
    } else {
        data.table::data.table()
    }
    if (!length(sk) && nrow(links_dt)) {
        sk <- unique(collapse::na_rm(as.character(links_dt$source_key)))
    }
    sk <- unique(collapse::na_rm(sk))

    sources_dt <- subset_store__read_sources(conn, sk)
    content_dt <- if (length(sk) && "subset_content" %in% tables) {
        subset_store__read_source_rows(conn, "subset_content", sk)
    } else {
        data.table::data.table()
    }
    cand_dt <- if (length(sk) && "subset_candidates" %in% tables) {
        subset_store__read_source_rows(conn, "subset_candidates", sk)
    } else {
        data.table::data.table()
    }
    verified_dt <- if (length(sk)) {
        opendap__load_verified_replicas(conn, sk)
    } else {
        NULL
    }
    nb_dt <- if (length(sk) && "subset_neighborhoods" %in% tables) {
        unique(subset_store__read_source_rows(
            conn,
            "subset_neighborhoods",
            sk
        ))
    } else {
        data.table::data.table()
    }
    blocks_dt <- if (length(sk) && "subset_blocks" %in% tables) {
        subset_store__read_source_rows(conn, "subset_blocks", sk)
    } else {
        data.table::data.table()
    }
    jobs_dt <- if (length(sk) && "subset_jobs" %in% tables) {
        subset_store__read_source_rows(conn, "subset_jobs", sk)
    } else {
        data.table::data.table()
    }

    ext_method <- state__nonempty_chr1(
        meta$extraction_method,
        default = "nearest"
    )
    if (!ext_method %in% c("nearest", "idw", "bilinear", "mean")) {
        ext_method <- "nearest"
    }

    # Build per-source_key file rows for canonical replica resolution.
    file_rows_dt <- if (length(sk)) {
        base_sk <- data.table::data.table(source_key = sk)
        if (nrow(sources_dt)) {
            collapse::join(
                base_sk,
                sources_dt,
                on = "source_key",
                how = "left",
                verbose = 0L,
                overid = 2L
            )
        } else {
            base_sk
        }
    } else {
        data.table::data.table()
    }
    rep_map <- repro__build_cmip6_replicas(
        con = conn,
        file_rows = file_rows_dt,
        subset_candidates_dt = cand_dt,
        subset_blocks_dt = blocks_dt,
        subset_verified_dt = verified_dt
    )

    cal_by_sk <- stats::setNames(rep(NA_character_, length(sk)), sk)
    for (k in seq_along(sk)) {
        sk_i <- sk[[k]]
        s_row <- sources_dt[sources_dt$source_key == sk_i]
        cal_v <- repro_extract__row_chr1(s_row, "calendar", default = NULL)
        cal_by_sk[[sk_i]] <- state__coalesce(cal_v, NA_character_)
    }

    list(
        mode = "subset_blocks",
        sk = sk,
        links_dt = links_dt,
        sources_dt = sources_dt,
        content_dt = content_dt,
        cand_dt = cand_dt,
        verified_dt = verified_dt,
        nb_dt = nb_dt,
        blocks_dt = blocks_dt,
        jobs_dt = jobs_dt,
        ext_method = ext_method,
        rep_map = rep_map,
        cal_by_sk = cal_by_sk
    )
}
# }}}

# Load DuckDB tables, canonical replicas, and calendar map for staged CMIP6
# `extraction_plan` Lock export.
# repro_extract__cmip6_staged_context {{{
repro_extract__cmip6_staged_context <- function(conn, tables, x) {
    plan_ids <- unique(collapse::na_rm(as.character(x@ids$plan_id)))
    plans_dt <- if (length(plan_ids) && "extraction_plan" %in% tables) {
        store_catalog__read_in(
            conn,
            "extraction_plan",
            "plan_id",
            plan_ids
        )
    } else {
        data.table::data.table()
    }
    fkeys <- if (nrow(plans_dt)) {
        unique(collapse::na_rm(as.character(plans_dt$file_key)))
    } else {
        character()
    }
    fc_dt <- if (length(fkeys) && "file_catalog" %in% tables) {
        store_catalog__read_in(conn, "file_catalog", "file_key", fkeys)
    } else {
        data.table::data.table()
    }
    esg_dt <- if (length(fkeys) && "esg_file" %in% tables) {
        store_catalog__read_in(conn, "esg_file", "file_key", fkeys)
    } else {
        data.table::data.table()
    }
    gs_dt <- if (length(plan_ids) && "extraction_grid_source" %in% tables) {
        store_catalog__read_in(
            conn,
            "extraction_grid_source",
            "plan_id",
            plan_ids
        )
    } else {
        data.table::data.table()
    }
    res_dt <- if (length(plan_ids) && "extraction_result" %in% tables) {
        store_catalog__read_in(
            conn,
            "extraction_result",
            "plan_id",
            plan_ids
        )
    } else {
        data.table::data.table()
    }
    art_ids <- if (nrow(res_dt)) {
        unique(collapse::na_rm(as.character(res_dt$artifact_id)))
    } else {
        character()
    }
    art_dt <- if (length(art_ids) && "artifact" %in% tables) {
        store_catalog__read_in(conn, "artifact", "artifact_id", art_ids)
    } else {
        data.table::data.table()
    }

    lineage_map <- repro__extract_lineage_map(
        art_dt,
        res_dt = res_dt,
        plans_dt = plans_dt
    )
    rep_map <- repro__build_cmip6_replicas(
        con = conn,
        file_rows = fc_dt,
        lineage_map = lineage_map
    )

    cal_by_plan <- stats::setNames(
        rep(NA_character_, nrow(plans_dt)),
        plans_dt$plan_id
    )
    for (i in seq_len(nrow(plans_dt))) {
        p_id <- plans_dt$plan_id[[i]]
        cal_v <- if ("calendar" %in% names(plans_dt)) {
            state__nonempty_chr1(
                plans_dt$calendar[[i]],
                default = NULL
            )
        } else {
            NULL
        }
        cal_by_plan[[p_id]] <- state__coalesce(cal_v, NA_character_)
    }

    list(
        mode = "extraction_plan",
        plans_dt = plans_dt,
        fc_dt = fc_dt,
        esg_dt = esg_dt,
        gs_dt = gs_dt,
        res_dt = res_dt,
        art_dt = art_dt,
        rep_map = rep_map,
        cal_by_plan = cal_by_plan
    )
}
# }}}

# Build `inputs$cmip6_files` entries for a CMIP6 subset or staged context.
# repro_extract__cmip6_files {{{
repro_extract__cmip6_files <- function(ctx) {
    if (identical(ctx$mode, "subset_blocks")) {
        sk <- ctx$sk
        n_sk <- length(sk)
        if (!n_sk) {
            return(list())
        }
        cmip6_files <- vector("list", n_sk)
        for (k in seq_len(n_sk)) {
            sk_i <- sk[[k]]
            s_row <- ctx$sources_dt[ctx$sources_dt$source_key == sk_i]
            c_row <- ctx$content_dt[ctx$content_dt$source_key == sk_i]
            ca_rows <- ctx$cand_dt[ctx$cand_dt$source_key == sk_i]
            v_rows <- if (!is.null(ctx$verified_dt) && nrow(ctx$verified_dt)) {
                ctx$verified_dt[ctx$verified_dt$source_key == sk_i]
            } else {
                data.table::data.table()
            }
            rep_info <- ctx$rep_map[[sk_i]]

            var_id <- state__coalesce(
                repro_extract__row_chr1(s_row, "variable_id"),
                repro_extract__row_chr1(ca_rows, "variable_id")
            )
            tracking_val <- state__coalesce(
                repro_extract__row_chr1(s_row, "tracking_id"),
                if (nrow(v_rows)) {
                    vals <- collapse::na_rm(as.character(v_rows$tracking_id))
                    vals <- vals[nzchar(vals)]
                    if (length(vals)) vals[[1L]] else NULL
                } else {
                    NULL
                }
            )
            chk_val <- state__coalesce(
                repro_extract__row_chr1(c_row, "checksum"),
                if (nrow(v_rows)) {
                    vals <- collapse::na_rm(as.character(v_rows$checksum))
                    vals <- vals[nzchar(vals)]
                    if (length(vals)) vals[[1L]] else NULL
                } else {
                    NULL
                }
            )
            chk_type <- repro_extract__row_chr1(c_row, "checksum_type")
            sz_val <- if (nrow(c_row)) {
                repro__int_or_null(c_row$size[[1L]], lower = 0L)
            } else {
                NULL
            }
            ver_val <- state__coalesce(
                repro_extract__row_chr1(s_row, "version"),
                repro_extract__row_chr1(c_row, "version")
            )
            cal_val <- state__nonempty_chr1(
                ctx$cal_by_sk[[sk_i]],
                default = NULL
            )
            instance_val <- if (nrow(s_row)) {
                state__nonempty_chr1(
                    state__coalesce(
                        s_row$instance_id[[1L]],
                        s_row$logical_id[[1L]]
                    ),
                    default = NULL
                )
            } else {
                NULL
            }

            cmip6_files[[k]] <- list(
                file_key = sk_i,
                dataset_id = repro_extract__row_chr1(s_row, "dataset_id"),
                instance_id = instance_val,
                master_id = repro_extract__row_chr1(s_row, "logical_id"),
                version = ver_val,
                filename = repro_extract__row_chr1(s_row, "filename"),
                tracking_id = tracking_val,
                checksum = chk_val,
                checksum_type = chk_type,
                size = sz_val,
                variable_id = state__coalesce(var_id, "unknown"),
                table_id = repro_extract__row_chr1(s_row, "table_id"),
                frequency = repro_extract__row_chr1(s_row, "frequency"),
                source_id = repro_extract__row_chr1(s_row, "source_id"),
                experiment_id = repro_extract__row_chr1(s_row, "experiment_id"),
                variant_label = repro_extract__row_chr1(s_row, "variant_label"),
                grid_label = repro_extract__row_chr1(s_row, "grid_label"),
                time_start = repro_extract__row_chr1(s_row, "datetime_start"),
                time_end = repro_extract__row_chr1(s_row, "datetime_end"),
                native_calendar = cal_val,
                access_candidates = if (is.list(rep_info)) {
                    rep_info$access_candidates
                } else {
                    list()
                },
                used_replica = if (is.list(rep_info)) {
                    rep_info$used_replica
                } else {
                    NULL
                }
            )
        }
        return(cmip6_files)
    }

    fc_dt <- ctx$fc_dt
    n_fc <- nrow(fc_dt)
    if (!n_fc) {
        return(list())
    }
    cmip6_files <- vector("list", n_fc)
    for (i in seq_len(n_fc)) {
        fc <- fc_dt[i]
        fk <- fc$file_key[[1L]]
        ef <- if (nrow(ctx$esg_dt)) {
            ctx$esg_dt[ctx$esg_dt$file_key == fk]
        } else {
            data.table::data.table()
        }
        p_match <- ctx$plans_dt[ctx$plans_dt$file_key == fk]
        cal_v <- if (nrow(p_match)) {
            vals <- collapse::na_rm(ctx$cal_by_plan[p_match$plan_id])
            if (length(vals)) vals[[1L]] else NULL
        } else {
            NULL
        }
        rep_info <- ctx$rep_map[[fk]]

        cmip6_files[[i]] <- list(
            file_key = fk,
            dataset_id = state__coalesce(
                repro_extract__row_chr1(fc, "dataset_id"),
                repro_extract__row_chr1(ef, "dataset_id")
            ),
            instance_id = state__coalesce(
                repro_extract__row_chr1(fc, "instance_id"),
                repro_extract__row_chr1(ef, "instance_id")
            ),
            master_id = state__coalesce(
                repro_extract__row_chr1(fc, "master_id"),
                repro_extract__row_chr1(ef, "master_id")
            ),
            version = state__coalesce(
                repro_extract__row_chr1(fc, "version"),
                repro_extract__row_chr1(ef, "version")
            ),
            filename = state__coalesce(
                repro_extract__row_chr1(fc, "filename"),
                repro_extract__row_chr1(ef, "filename")
            ),
            tracking_id = state__coalesce(
                repro_extract__row_chr1(fc, "tracking_id"),
                repro_extract__row_chr1(ef, "tracking_id")
            ),
            checksum = state__coalesce(
                repro_extract__row_chr1(fc, "checksum"),
                repro_extract__row_chr1(ef, "checksum")
            ),
            checksum_type = state__coalesce(
                repro_extract__row_chr1(fc, "checksum_type"),
                repro_extract__row_chr1(ef, "checksum_type")
            ),
            size = repro__int_or_null(fc$size[[1L]], lower = 0L),
            variable_id = state__coalesce(
                state__coalesce(
                    repro_extract__row_chr1(fc, "variable_id"),
                    repro_extract__row_chr1(ef, "variable_id")
                ),
                "unknown"
            ),
            table_id = state__coalesce(
                repro_extract__row_chr1(fc, "table_id"),
                repro_extract__row_chr1(ef, "table_id")
            ),
            frequency = state__coalesce(
                repro_extract__row_chr1(fc, "frequency"),
                repro_extract__row_chr1(ef, "frequency")
            ),
            source_id = state__coalesce(
                repro_extract__row_chr1(fc, "source_id"),
                repro_extract__row_chr1(ef, "source_id")
            ),
            experiment_id = state__coalesce(
                repro_extract__row_chr1(fc, "experiment_id"),
                repro_extract__row_chr1(ef, "experiment_id")
            ),
            variant_label = state__coalesce(
                repro_extract__row_chr1(fc, "variant_label"),
                repro_extract__row_chr1(ef, "variant_label")
            ),
            grid_label = state__coalesce(
                repro_extract__row_chr1(fc, "grid_label"),
                repro_extract__row_chr1(ef, "grid_label")
            ),
            time_start = repro__iso_utc(state__coalesce(
                fc$actual_time_start[[1L]],
                fc$datetime_start[[1L]]
            )),
            time_end = repro__iso_utc(state__coalesce(
                fc$actual_time_end[[1L]],
                fc$datetime_end[[1L]]
            )),
            native_calendar = cal_v,
            access_candidates = if (is.list(rep_info)) {
                rep_info$access_candidates
            } else {
                list()
            },
            used_replica = if (is.list(rep_info)) {
                rep_info$used_replica
            } else {
                NULL
            }
        )
    }
    cmip6_files
}
# }}}

# Build `inputs$spatial_neighborhoods` entries for a CMIP6 subset or staged
# context.
# repro_extract__cmip6_spatial_neighborhoods {{{
repro_extract__cmip6_spatial_neighborhoods <- function(ctx) {
    if (identical(ctx$mode, "subset_blocks")) {
        if (!nrow(ctx$links_dt) || !nrow(ctx$nb_dt)) {
            return(list())
        }
        link_pairs <- unique(ctx$links_dt[
            !is.na(ctx$links_dt$source_key) & nzchar(ctx$links_dt$source_key),
            c("site_id", "source_key", "lon", "lat"),
            with = FALSE
        ])
        sn_list <- vector("list", nrow(link_pairs))
        n_sn <- 0L
        for (i in seq_len(nrow(link_pairs))) {
            lp <- link_pairs[i]
            sk_i <- lp$source_key[[1L]]
            corners_i <- ctx$nb_dt[
                ctx$nb_dt$source_key == sk_i &
                    abs(ctx$nb_dt$target_lon - lp$lon[[1L]]) <= 1e-6 &
                    abs(ctx$nb_dt$target_lat - lp$lat[[1L]]) <= 1e-6
            ]
            if (!nrow(corners_i)) {
                next
            }
            s_row <- ctx$sources_dt[ctx$sources_dt$source_key == sk_i]
            var_id <- repro_extract__row_chr1(
                s_row,
                "variable_id",
                default = "unknown"
            )
            n_sn <- n_sn + 1L
            sn_list[[n_sn]] <- repro_extract__subset_spatial_entry(
                site_id = lp$site_id[[1L]],
                variable_id = var_id,
                source_key = sk_i,
                extraction_method = ctx$ext_method,
                target_lon = lp$lon[[1L]],
                target_lat = lp$lat[[1L]],
                corners_dt = corners_i,
                native_calendar = ctx$cal_by_sk[[sk_i]]
            )
        }
        return(sn_list[seq_len(n_sn)])
    }

    if (!nrow(ctx$plans_dt) || !nrow(ctx$gs_dt)) {
        return(list())
    }
    sn_list <- vector("list", nrow(ctx$plans_dt))
    n_sn <- 0L
    for (i in seq_len(nrow(ctx$plans_dt))) {
        pl <- ctx$plans_dt[i]
        p_id <- pl$plan_id[[1L]]
        gs_sub <- ctx$gs_dt[ctx$gs_dt$plan_id == p_id]
        if (!nrow(gs_sub)) {
            next
        }
        data.table::setorderv(gs_sub, "source_index")
        corners <- lapply(seq_len(nrow(gs_sub)), function(k) {
            list(
                role = state__nonempty_chr1(
                    gs_sub$role[[k]],
                    default = paste0("corner_", k)
                ),
                grid_lon = as.numeric(gs_sub$grid_lon[[k]]),
                grid_lat = as.numeric(gs_sub$grid_lat[[k]]),
                grid_elevation_m = repro__num_or_null(
                    gs_sub$grid_elevation_m[[k]]
                ),
                grid_dist_km = repro__num_or_null(
                    gs_sub$grid_dist_km[[k]]
                ),
                weight = max(
                    0,
                    min(1, as.numeric(gs_sub$weight[[k]]))
                )
            )
        })
        meth <- state__nonempty_chr1(pl$method[[1L]], default = "nearest")
        if (!meth %in% c("nearest", "idw", "bilinear", "mean")) {
            meth <- "nearest"
        }
        n_sn <- n_sn + 1L
        sn_list[[n_sn]] <- list(
            site_id = as.character(pl$site_id[[1L]]),
            variable_id = as.character(pl$variable_id[[1L]]),
            source_key = as.character(pl$file_key[[1L]]),
            extraction_method = meth,
            target_lon = as.numeric(pl$lon[[1L]]),
            target_lat = as.numeric(pl$lat[[1L]]),
            native_calendar = state__nonempty_chr1(
                ctx$cal_by_plan[[p_id]],
                default = NULL
            ),
            corners = repro__json_array(corners)
        )
    }
    sn_list[seq_len(n_sn)]
}
# }}}

# Build Lock `outputs` items for CMIP6 `subset_blocks` mode.
# repro_extract__cmip6_subset_outputs {{{
repro_extract__cmip6_subset_outputs <- function(
    ctx,
    meta,
    store_path = NULL,
    base_dir = NULL
) {
    if (!nrow(ctx$blocks_dt)) {
        return(list())
    }
    out_list <- vector("list", nrow(ctx$blocks_dt))
    n_out <- 0L
    for (i in seq_len(nrow(ctx$blocks_dt))) {
        b <- ctx$blocks_dt[i]
        sk_i <- b$source_key[[1L]]
        s_row <- ctx$sources_dt[ctx$sources_dt$source_key == sk_i]
        c_row <- ctx$content_dt[ctx$content_dt$source_key == sk_i]
        j_row <- ctx$jobs_dt[ctx$jobs_dt$source_key == sk_i]
        l_rows <- ctx$links_dt[ctx$links_dt$source_key == sk_i]

        matched_sites <- character()
        if (nrow(ctx$nb_dt) && nrow(l_rows)) {
            lat_hi <- b$ind_lat[[1L]] + b$lat_count[[1L]] - 1L
            lon_hi <- b$ind_lon[[1L]] + b$lon_count[[1L]] - 1L
            nb_hit <- ctx$nb_dt[
                ctx$nb_dt$source_key == sk_i &
                    ctx$nb_dt$ind_lat >= b$ind_lat[[1L]] &
                    ctx$nb_dt$ind_lat <= lat_hi &
                    ctx$nb_dt$ind_lon >= b$ind_lon[[1L]] &
                    ctx$nb_dt$ind_lon <= lon_hi
            ]
            if (nrow(nb_hit)) {
                hit_mask <- logical(nrow(l_rows))
                for (r_idx in seq_len(nrow(l_rows))) {
                    hit_mask[[r_idx]] <- any(
                        abs(nb_hit$target_lon - l_rows$lon[[r_idx]]) <= 1e-6 &
                            abs(nb_hit$target_lat - l_rows$lat[[r_idx]]) <= 1e-6
                    )
                }
                matched_sites <- as.character(l_rows$site_id[hit_mask])
            }
        }
        matched_sites <- unique(collapse::na_rm(matched_sites))
        if (!length(matched_sites) && nrow(l_rows)) {
            matched_sites <- unique(collapse::na_rm(as.character(
                l_rows$site_id
            )))
        }
        primary_site <- if (length(matched_sites)) {
            matched_sites[[1L]]
        } else {
            "grid"
        }

        pq_path <- b$path[[1L]]
        sha_val <- repro__sha256_or_null(b$sha256[[1L]])
        if (is.null(sha_val) && file.exists(pq_path)) {
            sha_val <- repro__sha256_file(pq_path)
        }
        if (is.null(sha_val)) {
            next
        }
        fsize <- if (file.exists(pq_path)) {
            state__coalesce(
                repro__int_or_null(
                    file.info(pq_path, extra_cols = FALSE)$size,
                    lower = 0L
                ),
                0L
            )
        } else {
            0L
        }

        job_status <- tolower(repro_extract__row_chr1(
            j_row,
            "status",
            default = ""
        ))
        acq_status <- if (identical(job_status, "done")) {
            if (
                isFALSE(meta$directory_complete) ||
                    isFALSE(meta$complete)
            ) {
                "partial"
            } else {
                "complete"
            }
        } else if (identical(job_status, "failed")) {
            "failed"
        } else if (file.exists(pq_path)) {
            "partial"
        } else {
            "incomplete"
        }

        cal_val <- state__nonempty_chr1(
            ctx$cal_by_sk[[sk_i]],
            default = NULL
        )
        pid <- product_id__extract(
            pipeline = "extract_cmip6",
            site_id = primary_site,
            variable_id = if (nrow(s_row)) s_row$variable_id[[1L]] else NULL,
            source_id = if (nrow(s_row)) s_row$source_id[[1L]] else NULL,
            experiment_id = if (nrow(s_row)) {
                s_row$experiment_id[[1L]]
            } else {
                NULL
            },
            variant_label = if (nrow(s_row)) {
                s_row$variant_label[[1L]]
            } else {
                NULL
            },
            grid_label = if (nrow(s_row)) s_row$grid_label[[1L]] else NULL,
            table_id = if (nrow(s_row)) s_row$table_id[[1L]] else NULL,
            frequency = if (nrow(s_row)) s_row$frequency[[1L]] else NULL,
            extraction_method = ctx$ext_method,
            storage = "subset_blocks",
            time_start = if (nrow(s_row)) s_row$datetime_start[[1L]] else NULL,
            time_stop = if (nrow(s_row)) s_row$datetime_end[[1L]] else NULL,
            version = if (nrow(s_row)) s_row$version[[1L]] else NULL,
            tracking_id = if (nrow(s_row)) s_row$tracking_id[[1L]] else NULL,
            checksum = if (nrow(c_row)) c_row$checksum[[1L]] else NULL,
            checksum_type = if (nrow(c_row)) {
                c_row$checksum_type[[1L]]
            } else {
                NULL
            },
            calendar = cal_val,
            contract = b$contract[[1L]],
            slice = list(
                ind_lat = b$ind_lat[[1L]],
                ind_lon = b$ind_lon[[1L]],
                lat_count = b$lat_count[[1L]],
                lon_count = b$lon_count[[1L]],
                time_start_index = b$time_start_index[[1L]],
                time_count = b$time_count[[1L]]
            )
        )

        obs_at <- b$observed_at[[1L]]
        created_at_val <- if (is.numeric(obs_at) && is.finite(obs_at)) {
            repro__iso_utc(as.POSIXct(
                obs_at,
                origin = "1970-01-01",
                tz = "UTC"
            ))
        } else {
            repro__iso_utc(obs_at)
        }

        n_out <- n_out + 1L
        out_list[[n_out]] <- list(
            product_id = pid,
            pipeline = "extract_cmip6",
            artifact_type = "parquet",
            case_id = if (
                nrow(l_rows) == 1L &&
                    !is.na(l_rows$case_id[[1L]]) &&
                    nzchar(l_rows$case_id[[1L]])
            ) {
                as.character(l_rows$case_id[[1L]])
            } else {
                NULL
            },
            site_id = primary_site,
            dimensions = list(
                storage = "subset_blocks",
                source_key = sk_i,
                source_id = repro_extract__row_chr1(s_row, "source_id"),
                experiment_id = repro_extract__row_chr1(s_row, "experiment_id"),
                variant_label = repro_extract__row_chr1(s_row, "variant_label"),
                grid_label = repro_extract__row_chr1(s_row, "grid_label"),
                table_id = repro_extract__row_chr1(s_row, "table_id"),
                frequency = repro_extract__row_chr1(s_row, "frequency"),
                variable_id = repro_extract__row_chr1(s_row, "variable_id"),
                extraction_method = ctx$ext_method,
                calendar = cal_val,
                site_ids = repro__json_array(matched_sites)
            ),
            baseline_epw_sha256 = NULL,
            path_hint = repro__rel_path_hint_with_fallback(
                pq_path,
                base_dir = base_dir,
                fallback_base_dir = store_path
            ),
            file_size = fsize,
            sha256 = sha_val,
            created_at = created_at_val,
            acquisition_status = acq_status,
            usability_status = "not_evaluated",
            qa = NULL
        )
    }
    out_list[seq_len(n_out)]
}
# }}}

# Build Lock `outputs` items for staged CMIP6 `extraction_plan` mode.
# repro_extract__cmip6_staged_outputs {{{
repro_extract__cmip6_staged_outputs <- function(ctx, store_path, base_dir) {
    if (!nrow(ctx$res_dt)) {
        return(list())
    }
    out_list <- vector("list", nrow(ctx$res_dt))
    n_out <- 0L
    for (i in seq_len(nrow(ctx$res_dt))) {
        r <- ctx$res_dt[i]
        pl <- ctx$plans_dt[ctx$plans_dt$plan_id == r$plan_id[[1L]]]
        fc <- if (nrow(pl)) {
            ctx$fc_dt[ctx$fc_dt$file_key == pl$file_key[[1L]]]
        } else {
            data.table::data.table()
        }
        art <- if (nrow(ctx$art_dt)) {
            ctx$art_dt[ctx$art_dt$artifact_id == r$artifact_id[[1L]]]
        } else {
            data.table::data.table()
        }
        pq_abs <- store_abs_path(r$output_path[[1L]], root = store_path)
        sha_val <- if (nrow(art)) {
            repro__sha256_or_null(art$checksum[[1L]])
        } else {
            NULL
        }
        if (is.null(sha_val) && file.exists(pq_abs)) {
            sha_val <- repro__sha256_file(pq_abs)
        }
        if (is.null(sha_val)) {
            next
        }
        fsize <- if (file.exists(pq_abs)) {
            state__coalesce(
                repro__int_or_null(
                    file.info(pq_abs, extra_cols = FALSE)$size,
                    lower = 0L
                ),
                0L
            )
        } else if (nrow(art)) {
            state__coalesce(
                repro__int_or_null(art$size[[1L]], lower = 0L),
                0L
            )
        } else {
            0L
        }
        p_status <- tolower(repro_extract__row_chr1(pl, "status", default = ""))
        acq_status <- switch(
            p_status,
            done = "complete",
            partial = "partial",
            failed = "failed",
            "incomplete"
        )
        site_id_val <- repro_extract__row_chr1(pl, "site_id", default = "site")
        cal_val <- if (nrow(pl)) {
            state__nonempty_chr1(
                ctx$cal_by_plan[[pl$plan_id[[1L]]]],
                default = NULL
            )
        } else {
            NULL
        }
        pid <- product_id__extract(
            pipeline = "extract_cmip6",
            site_id = site_id_val,
            variable_id = if (nrow(pl)) pl$variable_id[[1L]] else NULL,
            source_id = if (nrow(fc)) fc$source_id[[1L]] else NULL,
            experiment_id = if (nrow(fc)) fc$experiment_id[[1L]] else NULL,
            variant_label = if (nrow(fc)) fc$variant_label[[1L]] else NULL,
            grid_label = if (nrow(fc)) fc$grid_label[[1L]] else NULL,
            table_id = if (nrow(fc)) fc$table_id[[1L]] else NULL,
            frequency = if (nrow(fc)) fc$frequency[[1L]] else NULL,
            extraction_method = if (nrow(pl)) pl$method[[1L]] else NULL,
            storage = "extraction_plan",
            year = r$year[[1L]],
            version = if (nrow(fc)) fc$version[[1L]] else NULL,
            tracking_id = if (nrow(fc)) fc$tracking_id[[1L]] else NULL,
            checksum = if (nrow(fc)) fc$checksum[[1L]] else NULL,
            checksum_type = if (nrow(fc)) fc$checksum_type[[1L]] else NULL,
            calendar = cal_val,
            target_lon = if (nrow(pl)) pl$lon[[1L]] else NULL,
            target_lat = if (nrow(pl)) pl$lat[[1L]] else NULL
        )
        n_out <- n_out + 1L
        out_list[[n_out]] <- list(
            product_id = pid,
            pipeline = "extract_cmip6",
            artifact_type = "parquet",
            case_id = NULL,
            site_id = site_id_val,
            dimensions = list(
                storage = "extraction_plan",
                source_id = repro_extract__row_chr1(fc, "source_id"),
                experiment_id = repro_extract__row_chr1(fc, "experiment_id"),
                variant_label = repro_extract__row_chr1(fc, "variant_label"),
                grid_label = repro_extract__row_chr1(fc, "grid_label"),
                table_id = repro_extract__row_chr1(fc, "table_id"),
                frequency = repro_extract__row_chr1(fc, "frequency"),
                variable_id = repro_extract__row_chr1(pl, "variable_id"),
                extraction_method = repro_extract__row_chr1(pl, "method"),
                year = repro__int_or_null(r$year[[1L]]),
                calendar = cal_val
            ),
            baseline_epw_sha256 = NULL,
            path_hint = repro__rel_path_hint_with_fallback(
                pq_abs,
                base_dir = base_dir,
                fallback_base_dir = store_path
            ),
            file_size = fsize,
            sha256 = sha_val,
            created_at = repro__iso_utc(r$completed_at[[1L]]),
            acquisition_status = acq_status,
            usability_status = "not_evaluated",
            qa = NULL
        )
    }
    out_list[seq_len(n_out)]
}
# }}}

# Build Lock `outputs` items for a CMIP6 subset or staged context.
# repro_extract__cmip6_outputs {{{
repro_extract__cmip6_outputs <- function(ctx, meta, store_path, base_dir) {
    if (identical(ctx$mode, "subset_blocks")) {
        return(repro_extract__cmip6_subset_outputs(
            ctx,
            meta = meta,
            store_path = store_path,
            base_dir = base_dir
        ))
    }
    repro_extract__cmip6_staged_outputs(
        ctx,
        store_path = store_path,
        base_dir = base_dir
    )
}
# }}}

# Build Lock for independent CMIP6 extraction (`subset_blocks` and staged
# `extraction_plan` modes).
# repro_extract__build_lock_cmip6 {{{
repro_extract__build_lock_cmip6 <- function(
    x,
    spec,
    store = NULL,
    output_dir = NULL,
    external_references = NULL
) {
    store_path <- state__coalesce(store, x@store_path)
    base_dir <- state__coalesce(output_dir, store_path)
    meta <- x@meta
    is_subset <- identical(meta$storage, "subset_blocks")
    db_path <- if (!is.null(store_path)) {
        file.path(store_path, "manifest.duckdb")
    } else {
        NULL
    }

    cmip6_files <- list()
    spatial_neighborhoods <- list()
    outputs <- list()

    if (!is.null(db_path) && file.exists(db_path)) {
        conn <- ddb_connect(db_path, read_only = TRUE)
        on.exit(try(ddb_disconnect(conn), silent = TRUE), add = TRUE)
        tables <- ddb_list_tables(conn)

        ctx <- if (is_subset) {
            repro_extract__cmip6_subset_context(conn, tables, x, meta)
        } else {
            repro_extract__cmip6_staged_context(conn, tables, x)
        }
        cmip6_files <- repro_extract__cmip6_files(ctx)
        spatial_neighborhoods <- repro_extract__cmip6_spatial_neighborhoods(ctx)
        outputs <- repro_extract__cmip6_outputs(
            ctx,
            meta = meta,
            store_path = store_path,
            base_dir = base_dir
        )
    }

    list(
        `$schema` = REPRO_LOCK_SCHEMA_URI,
        schema_version = REPRO_SCHEMA_VERSION,
        pipeline = "extract_cmip6",
        spec_sha256 = repro__canonical_sha256(spec),
        spec_summary = list(
            pipeline = "extract_cmip6",
            storage = if (is_subset) "subset_blocks" else "extraction_plan",
            site_ids = repro__json_array(vapply(
                spec$sites,
                `[[`,
                character(1L),
                "id"
            )),
            site_count = as.integer(length(spec$sites)),
            periods = spec$periods
        ),
        created_at = repro__iso_utc(Sys.time()),
        environment = repro__environment(),
        inputs = list(
            baseline_epws = list(),
            cmip6_files = repro__json_array(cmip6_files),
            spatial_neighborhoods = repro__json_array(spatial_neighborhoods),
            reanalysis = NULL,
            input_epws = list()
        ),
        resolved_execution = list(
            transforms = list(),
            reference = NULL,
            calibration = NULL,
            climate_aggregate = NULL,
            aggregate = NULL,
            reanalysis_options = NULL
        ),
        outputs = repro__json_array(outputs),
        external_references = external_references
    )
}
# }}}

# Build Spec for independent ERA5 extraction (`ShiftClimate` backed by
# ShiftReanalysisSpec / reanalysis store).
# repro_extract__build_spec_era5 {{{
repro_extract__build_spec_era5 <- function(
    x,
    store = NULL,
    external_references = NULL
) {
    meta <- x@meta
    src <- if (S7::S7_inherits(meta$source, ShiftReanalysisSpec)) {
        meta$source
    } else {
        NULL
    }
    sites_spec <- repro_extract__climate_sites(x)
    dataset_val <- if (!is.null(src)) {
        tolower(as.character(src@dataset)[[1L]])
    } else {
        "era5"
    }
    if (!dataset_val %in% c("era5", "era6")) {
        dataset_val <- "era5"
    }
    product_val <- if (!is.null(src)) {
        state__nonempty_chr1(src@product, default = "single_levels")
    } else {
        "single_levels"
    }
    if (!product_val %in% c("single_levels", "land")) {
        product_val <- "single_levels"
    }
    access_val <- state__nonempty_chr1(
        state__coalesce(
            meta$access,
            if (!is.null(src)) src@access else NULL
        ),
        default = "auto"
    )
    if (
        !access_val %in%
            c("auto", "arco", "cds", "local_netcdf", "local_bundle")
    ) {
        access_val <- "auto"
    }
    vars_val <- repro__str_array_or_null(state__coalesce(
        meta$variables,
        if (!is.null(src)) src@variables else NULL
    ))
    freq_val <- repro__str_or_array_or_map(state__coalesce(
        meta$frequencies,
        if (!is.null(src)) src@frequency else NULL
    ))
    periods_val <- repro__periods_to_spec(
        periods = meta$periods,
        years = if (!is.null(src)) src@years else NULL
    )
    if (is.null(periods_val)) {
        periods_val <- "unspecified"
    }
    ext_method <- state__nonempty_chr1(
        meta$extraction_method,
        default = "nearest"
    )
    if (!ext_method %in% c("nearest", "idw", "bilinear", "mean")) {
        ext_method <- "nearest"
    }

    list(
        `$schema` = REPRO_SPEC_SCHEMA_URI,
        schema_version = REPRO_SCHEMA_VERSION,
        pipeline = "extract_era5",
        sites = sites_spec,
        sources = list(
            reanalysis = list(
                dataset = dataset_val,
                product = product_val,
                variables = vars_val,
                frequency = freq_val,
                access = access_val,
                dataset_id = state__nonempty_chr1(
                    meta$dataset_id,
                    default = NULL
                ),
                options = if (!is.null(src)) {
                    repro_extract__sanitize_options(src@options)
                } else {
                    NULL
                }
            )
        ),
        periods = periods_val,
        transforms = NULL,
        reference = NULL,
        calibration = NULL,
        aggregate = NULL,
        control = list(extraction_method = ext_method),
        external_references = external_references
    )
}
# }}}

# Read filtered `reanalysis_series` rows for enriching spatial neighborhoods and
# per-output `product_id__extract()` asset hashes.
# repro_extract__read_reanalysis_series {{{
repro_extract__read_reanalysis_series <- function(
    re_db_path,
    product,
    site_ids,
    extraction_method,
    variables = NULL,
    years = NULL
) {
    if (is.null(re_db_path) || !file.exists(re_db_path)) {
        return(data.table::data.table())
    }
    conn <- ddb_connect(re_db_path, read_only = TRUE)
    on.exit(try(ddb_disconnect(conn), silent = TRUE), add = TRUE)
    if (!"reanalysis_series" %in% ddb_list_tables(conn)) {
        return(data.table::data.table())
    }
    ser <- data.table::as.data.table(ddb_read_table(conn, "reanalysis_series"))
    if (!nrow(ser)) {
        return(ser)
    }
    keep <- rep(TRUE, nrow(ser))
    if (!is.null(product) && "product" %in% names(ser)) {
        keep <- keep & as.character(ser$product) == product
    }
    if (!is.null(extraction_method) && "extraction_method" %in% names(ser)) {
        keep <- keep & as.character(ser$extraction_method) == extraction_method
    }
    if (length(site_ids) && "site_id" %in% names(ser)) {
        keep <- keep & as.character(ser$site_id) %in% site_ids
    }
    if (length(variables) && "variable_id" %in% names(ser)) {
        keep <- keep & as.character(ser$variable_id) %in% variables
    }
    if (length(years) && "year" %in% names(ser)) {
        keep <- keep & as.integer(ser$year) %in% as.integer(years)
    }
    ser[keep]
}
# }}}

# Build Lock for independent ERA5 extraction (`ShiftClimate`).
# repro_extract__build_lock_era5 {{{
repro_extract__build_lock_era5 <- function(
    x,
    spec,
    store = NULL,
    output_dir = NULL,
    external_references = NULL
) {
    store_path <- state__coalesce(store, x@store_path)
    base_dir <- state__coalesce(output_dir, store_path)
    meta <- x@meta
    re_src <- spec$sources$reanalysis
    ext_method <- state__nonempty_chr1(
        state__coalesce(meta$extraction_method, spec$control$extraction_method),
        default = "nearest"
    )
    site_ids <- vapply(spec$sites, `[[`, character(1L), "id")

    # 1. Inspect manifest.duckdb for extraction_plan / extraction_grid_source /
    # extraction_result / artifact first so we know the exact extracted
    # site/variable/year scope before querying reanalysis.duckdb.
    plans_dt <- data.table::data.table()
    fc_dt <- data.table::data.table()
    gs_dt <- data.table::data.table()
    res_dt <- data.table::data.table()
    art_dt <- data.table::data.table()

    db_path <- if (!is.null(store_path)) {
        file.path(store_path, "manifest.duckdb")
    } else {
        NULL
    }
    plan_ids <- unique(collapse::na_rm(as.character(x@ids$plan_id)))
    if (!is.null(db_path) && file.exists(db_path) && length(plan_ids)) {
        conn <- ddb_connect(db_path, read_only = TRUE)
        on.exit(try(ddb_disconnect(conn), silent = TRUE), add = TRUE)
        tables <- ddb_list_tables(conn)
        if ("extraction_plan" %in% tables) {
            plans_dt <- store_catalog__read_in(
                conn,
                "extraction_plan",
                "plan_id",
                plan_ids
            )
        }
        if (nrow(plans_dt) && "file_catalog" %in% tables) {
            fc_dt <- store_catalog__read_in(
                conn,
                "file_catalog",
                "file_key",
                unique(plans_dt$file_key)
            )
        }
        if ("extraction_grid_source" %in% tables) {
            gs_dt <- store_catalog__read_in(
                conn,
                "extraction_grid_source",
                "plan_id",
                plan_ids
            )
        }
        if ("extraction_result" %in% tables) {
            res_dt <- store_catalog__read_in(
                conn,
                "extraction_result",
                "plan_id",
                plan_ids
            )
        }
        art_ids <- if (nrow(res_dt)) {
            unique(collapse::na_rm(as.character(res_dt$artifact_id)))
        } else {
            character()
        }
        if (length(art_ids) && "artifact" %in% tables) {
            art_dt <- store_catalog__read_in(
                conn,
                "artifact",
                "artifact_id",
                art_ids
            )
        }
    }

    filter_sites <- if (nrow(plans_dt) && "site_id" %in% names(plans_dt)) {
        unique(collapse::na_rm(as.character(plans_dt$site_id)))
    } else {
        site_ids
    }
    filter_vars <- if (nrow(plans_dt) && "variable_id" %in% names(plans_dt)) {
        unique(collapse::na_rm(as.character(plans_dt$variable_id)))
    } else if (!is.null(re_src$variables)) {
        unique(collapse::na_rm(as.character(unlist(
            re_src$variables,
            use.names = FALSE
        ))))
    } else {
        character()
    }
    filter_years <- if (nrow(res_dt) && "year" %in% names(res_dt)) {
        sort(unique(collapse::na_rm(as.integer(res_dt$year))))
    } else if (is.list(spec$periods)) {
        product_id__canonical_years(unlist(spec$periods, use.names = FALSE))
    } else {
        integer()
    }
    if (is.null(filter_years)) {
        filter_years <- integer()
    }

    # 2. Read reanalysis.duckdb strictly scoped to matched series rows so
    # unrelated cached assets for other sites/years/variables never leak in.
    re_db_path <- if (!is.null(store_path)) {
        reanalysis_store__db_path(store_path)
    } else {
        NULL
    }
    series_filter <- list(
        site_id = if (length(filter_sites)) filter_sites else NULL,
        extraction_method = ext_method,
        variable_id = if (length(filter_vars)) filter_vars else NULL,
        year = if (length(filter_years)) filter_years else NULL
    )
    re_input <- repro__read_reanalysis_inputs(
        reanalysis_db_path = re_db_path,
        product = re_src$product,
        series_filter = series_filter,
        base_dir = base_dir
    )
    re_series_dt <- repro_extract__read_reanalysis_series(
        re_db_path = re_db_path,
        product = re_src$product,
        site_ids = filter_sites,
        extraction_method = ext_method,
        variables = filter_vars,
        years = filter_years
    )

    spatial_neighborhoods <- list()
    outputs <- list()

    # Build spatial_neighborhoods from extraction_grid_source (enriching
    # with reanalysis_series.grid_sources_json when multi-corner weights exist).
    if (nrow(plans_dt)) {
        sn_list <- vector("list", nrow(plans_dt))
        n_sn <- 0L
        for (i in seq_len(nrow(plans_dt))) {
            pl <- plans_dt[i]
            p_id <- pl$plan_id[[1L]]
            corners <- list()
            gs_sub <- if (nrow(gs_dt)) {
                gs_dt[gs_dt$plan_id == p_id]
            } else {
                data.table::data.table()
            }
            ser_gs <- NULL
            if (
                nrow(re_series_dt) &&
                    "grid_sources_json" %in% names(re_series_dt)
            ) {
                ser_sub <- re_series_dt[
                    re_series_dt$site_id == pl$site_id[[1L]] &
                        re_series_dt$variable_id == pl$variable_id[[1L]]
                ]
                if (nrow(ser_sub)) {
                    gs_vals <- ser_sub$grid_sources_json[
                        !is.na(ser_sub$grid_sources_json) &
                            nzchar(ser_sub$grid_sources_json)
                    ]
                    if (length(gs_vals)) {
                        ser_gs <- reanalysis_store__decode_grid_sources(
                            gs_vals[[1L]]
                        )
                    }
                }
            }
            if (is.data.frame(ser_gs) && nrow(ser_gs) > nrow(gs_sub)) {
                corners <- lapply(seq_len(nrow(ser_gs)), function(k) {
                    list(
                        role = state__nonempty_chr1(
                            ser_gs$role[[k]],
                            default = paste0("corner_", k)
                        ),
                        grid_lon = as.numeric(ser_gs$grid_lon[[k]]),
                        grid_lat = as.numeric(ser_gs$grid_lat[[k]]),
                        grid_elevation_m = NULL,
                        grid_dist_km = repro__num_or_null(
                            ser_gs$grid_dist_km[[k]]
                        ),
                        weight = max(0, min(1, as.numeric(ser_gs$weight[[k]])))
                    )
                })
            } else if (nrow(gs_sub)) {
                data.table::setorderv(gs_sub, "source_index")
                corners <- lapply(seq_len(nrow(gs_sub)), function(k) {
                    list(
                        role = state__nonempty_chr1(
                            gs_sub$role[[k]],
                            default = paste0("corner_", k)
                        ),
                        grid_lon = as.numeric(gs_sub$grid_lon[[k]]),
                        grid_lat = as.numeric(gs_sub$grid_lat[[k]]),
                        grid_elevation_m = repro__num_or_null(
                            gs_sub$grid_elevation_m[[k]]
                        ),
                        grid_dist_km = repro__num_or_null(
                            gs_sub$grid_dist_km[[k]]
                        ),
                        weight = max(0, min(1, as.numeric(gs_sub$weight[[k]])))
                    )
                })
            }
            if (!length(corners)) {
                next
            }
            meth <- state__nonempty_chr1(
                state__coalesce(pl$method[[1L]], ext_method),
                default = "nearest"
            )
            if (!meth %in% c("nearest", "idw", "bilinear", "mean")) {
                meth <- "nearest"
            }
            n_sn <- n_sn + 1L
            sn_list[[n_sn]] <- list(
                site_id = as.character(pl$site_id[[1L]]),
                variable_id = as.character(pl$variable_id[[1L]]),
                source_key = as.character(pl$file_key[[1L]]),
                extraction_method = meth,
                target_lon = as.numeric(pl$lon[[1L]]),
                target_lat = as.numeric(pl$lat[[1L]]),
                native_calendar = "proleptic_gregorian",
                corners = repro__json_array(corners)
            )
        }
        spatial_neighborhoods <- sn_list[seq_len(n_sn)]
    }

    # Build outputs from extraction_result + artifact
    if (nrow(res_dt)) {
        out_list <- vector("list", nrow(res_dt))
        n_out <- 0L
        for (i in seq_len(nrow(res_dt))) {
            r <- res_dt[i]
            pl <- plans_dt[plans_dt$plan_id == r$plan_id[[1L]]]
            fc <- if (nrow(pl)) {
                fc_dt[fc_dt$file_key == pl$file_key[[1L]]]
            } else {
                data.table::data.table()
            }
            art <- if (nrow(art_dt)) {
                art_dt[art_dt$artifact_id == r$artifact_id[[1L]]]
            } else {
                data.table::data.table()
            }
            pq_abs <- store_abs_path(r$output_path[[1L]], root = store_path)
            sha_val <- if (nrow(art)) {
                repro__sha256_or_null(art$checksum[[1L]])
            } else {
                NULL
            }
            if (is.null(sha_val) && file.exists(pq_abs)) {
                sha_val <- repro__sha256_file(pq_abs)
            }
            if (is.null(sha_val)) {
                next
            }
            fsize <- if (file.exists(pq_abs)) {
                state__coalesce(
                    repro__int_or_null(
                        file.info(pq_abs, extra_cols = FALSE)$size,
                        lower = 0L
                    ),
                    0L
                )
            } else if (nrow(art)) {
                state__coalesce(
                    repro__int_or_null(art$size[[1L]], lower = 0L),
                    0L
                )
            } else {
                0L
            }
            p_status <- if (nrow(pl)) {
                tolower(state__nonempty_chr1(pl$status[[1L]], default = ""))
            } else {
                ""
            }
            acq_status <- switch(
                p_status,
                done = "complete",
                partial = "partial",
                failed = "failed",
                "incomplete"
            )
            site_id_val <- if (nrow(pl)) {
                state__nonempty_chr1(pl$site_id[[1L]], default = "site")
            } else {
                "site"
            }
            var_id_val <- if (nrow(pl)) {
                state__nonempty_chr1(
                    pl$variable_id[[1L]],
                    default = "unknown"
                )
            } else {
                "unknown"
            }
            freq_val <- if (nrow(fc)) {
                state__nonempty_chr1(fc$frequency[[1L]], default = NULL)
            } else {
                NULL
            }
            ser_shas <- if (nrow(re_series_dt)) {
                sub_s <- re_series_dt[
                    re_series_dt$site_id == site_id_val &
                        re_series_dt$variable_id == var_id_val &
                        re_series_dt$year == r$year[[1L]]
                ]
                if (nrow(sub_s)) sub_s$asset_sha256 else NULL
            } else {
                NULL
            }
            pid <- product_id__extract(
                pipeline = "extract_era5",
                site_id = site_id_val,
                variable_id = var_id_val,
                source_id = toupper(re_src$dataset),
                product = re_src$product,
                frequency = freq_val,
                extraction_method = if (nrow(pl)) {
                    pl$method[[1L]]
                } else {
                    ext_method
                },
                storage = "extraction_plan",
                year = r$year[[1L]],
                calendar = "proleptic_gregorian",
                target_lon = if (nrow(pl)) pl$lon[[1L]] else NULL,
                target_lat = if (nrow(pl)) pl$lat[[1L]] else NULL,
                asset_sha256 = ser_shas
            )
            n_out <- n_out + 1L
            out_list[[n_out]] <- list(
                product_id = pid,
                pipeline = "extract_era5",
                artifact_type = "parquet",
                case_id = NULL,
                site_id = site_id_val,
                dimensions = list(
                    dataset = re_src$dataset,
                    product = re_src$product,
                    access = re_src$access,
                    variable_id = var_id_val,
                    frequency = freq_val,
                    extraction_method = if (nrow(pl)) {
                        state__nonempty_chr1(
                            pl$method[[1L]],
                            default = ext_method
                        )
                    } else {
                        ext_method
                    },
                    year = repro__int_or_null(r$year[[1L]])
                ),
                baseline_epw_sha256 = NULL,
                path_hint = repro__rel_path_hint_with_fallback(
                    pq_abs,
                    base_dir = base_dir,
                    fallback_base_dir = store_path
                ),
                file_size = fsize,
                sha256 = sha_val,
                created_at = repro__iso_utc(r$completed_at[[1L]]),
                acquisition_status = acq_status,
                usability_status = "not_evaluated",
                qa = NULL
            )
        }
        outputs <- out_list[seq_len(n_out)]
    }

    reanalysis_input <- if (!is.null(re_input)) {
        re_input$dataset_id <- state__coalesce(
            re_input$dataset_id,
            re_src$dataset_id
        )
        re_input$extraction_method <- state__coalesce(
            re_input$extraction_method,
            ext_method
        )
        re_input$access <- state__coalesce(
            re_input$access,
            state__coalesce(re_src$access, "auto")
        )
        re_input
    } else {
        spatial_summary <- if (length(spatial_neighborhoods)) {
            list(
                method = ext_method,
                neighborhood_count = as.integer(length(spatial_neighborhoods))
            )
        } else if (is.list(meta$grid)) {
            list(
                method = ext_method,
                grid = meta$grid
            )
        } else {
            NULL
        }
        list(
            product = state__coalesce(re_src$product, "single_levels"),
            access = state__coalesce(re_src$access, "auto"),
            dataset_id = re_src$dataset_id,
            extraction_method = ext_method,
            elevation_source = NULL,
            elevation_m = NULL,
            geopotential_asset_sha256 = NULL,
            spatial = spatial_summary,
            sites = NULL,
            assets = list()
        )
    }

    list(
        `$schema` = REPRO_LOCK_SCHEMA_URI,
        schema_version = REPRO_SCHEMA_VERSION,
        pipeline = "extract_era5",
        spec_sha256 = repro__canonical_sha256(spec),
        spec_summary = list(
            pipeline = "extract_era5",
            product = re_src$product,
            access = re_src$access,
            site_ids = repro__json_array(site_ids),
            site_count = as.integer(length(site_ids)),
            periods = spec$periods
        ),
        created_at = repro__iso_utc(Sys.time()),
        environment = repro__environment(),
        inputs = list(
            baseline_epws = list(),
            cmip6_files = list(),
            spatial_neighborhoods = repro__json_array(spatial_neighborhoods),
            reanalysis = reanalysis_input,
            input_epws = list()
        ),
        resolved_execution = list(
            transforms = list(),
            reference = NULL,
            calibration = NULL,
            climate_aggregate = NULL,
            aggregate = NULL,
            reanalysis_options = NULL
        ),
        outputs = repro__json_array(outputs),
        external_references = external_references
    )
}
# }}}

# Main Spec dispatch hook invoked by R/repro-core.R::shift_spec().
# repro_extract__build_spec {{{
repro_extract__build_spec <- function(
    x,
    store = NULL,
    external_references = NULL
) {
    pipe <- repro_extract__climate_pipeline(x, store_path = store)
    if (identical(pipe, "extract_era5")) {
        return(repro_extract__build_spec_era5(
            x,
            store = store,
            external_references = external_references
        ))
    }
    repro_extract__build_spec_cmip6(
        x,
        store = store,
        external_references = external_references
    )
}
# }}}

# Main Lock dispatch hook invoked by R/repro-core.R::shift_lock().
# repro_extract__build_lock {{{
repro_extract__build_lock <- function(
    x,
    spec = NULL,
    store = NULL,
    output_dir = NULL,
    external_references = NULL
) {
    if (is.null(spec)) {
        spec <- repro_extract__build_spec(
            x,
            store = store,
            external_references = external_references
        )
    }
    ext_refs <- state__coalesce(
        external_references,
        spec$external_references
    )
    pipe <- repro_extract__climate_pipeline(x, store_path = store)
    if (identical(pipe, "extract_era5")) {
        return(repro_extract__build_lock_era5(
            x,
            spec = spec,
            store = store,
            output_dir = output_dir,
            external_references = ext_refs
        ))
    }
    repro_extract__build_lock_cmip6(
        x,
        spec = spec,
        store = store,
        output_dir = output_dir,
        external_references = ext_refs
    )
}
# }}}

# vim: fdm=marker :
