#' @include repro-core.R product-id.R reanalysis-store.R era5-epw.R
NULL

# ERA5 reanalysis annual EPW (`reanalysis_epw`) Spec/Lock exporter.
#
# Handles result tables returned by `shift_epw_reanalysis()` and persisted run
# directories (`last-run.csv` or `jobs/*/receipt.json`), preserving complete
# per-site provenance across multi-site runs without credentials or absolute
# filesystem paths.

# Dispatch predicate called by R/repro-core.R for shift_epw_reanalysis() tables
# and output directories.
# repro_reanalysis__handles {{{
repro_reanalysis__handles <- function(x) {
    if (is.data.frame(x)) {
        nms <- names(x)
        return(
            all(c("site", "year", "status", "epw", "receipt") %in% nms) &&
                !"product_id" %in% nms
        )
    }
    if (
        is.character(x) &&
            length(x) == 1L &&
            !is.na(x) &&
            nzchar(trimws(x)) &&
            dir.exists(path.expand(x))
    ) {
        dir_path <- normalizePath(
            path.expand(x),
            winslash = "/",
            mustWork = TRUE
        )
        return(
            file.exists(file.path(dir_path, "last-run.csv")) ||
                length(Sys.glob(file.path(
                    dir_path,
                    "jobs",
                    "*",
                    "receipt.json"
                ))) >
                    0L
        )
    }
    FALSE
}
# }}}

# Resolve receipts and base directory for a shift_epw_reanalysis() result table
# or output directory.
# repro_reanalysis__load_receipts {{{
repro_reanalysis__load_receipts <- function(x) {
    run_dir <- NULL
    receipt_paths <- character()
    if (is.character(x) && length(x) == 1L) {
        run_dir <- normalizePath(
            path.expand(x),
            winslash = "/",
            mustWork = TRUE
        )
        last_csv <- file.path(run_dir, "last-run.csv")
        if (file.exists(last_csv)) {
            tbl <- data.table::fread(last_csv, data.table = TRUE)
            if ("receipt" %in% names(tbl)) {
                receipt_paths <- as.character(tbl$receipt)
            }
        }
        if (!length(receipt_paths)) {
            receipt_paths <- sort(Sys.glob(file.path(
                run_dir,
                "jobs",
                "*",
                "receipt.json"
            )))
        }
    } else if (is.data.frame(x)) {
        if ("receipt" %in% names(x)) {
            receipt_paths <- as.character(x$receipt)
        }
        if (length(receipt_paths)) {
            first_p <- receipt_paths[
                !is.na(receipt_paths) & nzchar(receipt_paths)
            ]
            if (length(first_p)) {
                cand <- normalizePath(
                    dirname(first_p[[1L]]),
                    winslash = "/",
                    mustWork = FALSE
                )
                parent <- dirname(cand)
                if (identical(basename(parent), "jobs")) {
                    run_dir <- dirname(parent)
                } else {
                    run_dir <- cand
                }
            }
        }
    }
    receipts <- repro__load_receipt_files(receipt_paths, base_dir = run_dir)
    if (!length(receipts)) {
        cli::cli_abort(
            "No readable ERA5 reanalysis EPW receipt files were found."
        )
    }
    list(dir = run_dir, receipts = receipts)
}
# }}}

# Convert a reanalysis receipt's site list into spec.schema.json#/$defs/site.
# repro_reanalysis__site_to_spec {{{
repro_reanalysis__site_to_spec <- function(site, elevation_source = NULL) {
    elev_src <- state__nonempty_chr1(
        state__coalesce(elevation_source, site$elevation_source),
        default = NULL
    )
    if (
        !is.null(elev_src) &&
            !elev_src %in% c("explicit", "epw", "era5_geopotential", "none")
    ) {
        elev_src <- NULL
    }
    list(
        id = state__nonempty_chr1(
            state__coalesce(site$id, site$site_id),
            default = "site"
        ),
        label = state__nonempty_chr1(site$label, default = NULL),
        lon = repro__num_or_null(state__coalesce(site$lon, site$longitude)),
        lat = repro__num_or_null(state__coalesce(site$lat, site$latitude)),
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
        epw_hint = NULL,
        epw_sha256 = NULL,
        metadata = NULL
    )
}
# }}}

# Infer normalized reanalysis access route from a reanalysis EPW receipt.
# repro_reanalysis__access {{{
repro_reanalysis__access <- function(rec) {
    prov <- if (is.list(rec$provenance)) rec$provenance else list()
    raw <- state__nonempty_chr1(prov$access, default = NULL)
    if (
        !is.null(raw) &&
            tolower(raw) %in%
                c("auto", "arco", "cds", "local_netcdf", "local_bundle")
    ) {
        return(tolower(raw))
    }
    if (!is.null(prov$files) && length(prov$files)) {
        return("local_netcdf")
    }
    if (identical(prov$source, "reanalysis_store")) {
        return("auto")
    }
    "local_bundle"
}
# }}}

# Sanitize a reanalysis EPW receipt's spatial provenance so zero absolute paths
# or secrets enter Lock.
# repro_reanalysis__spatial_clean {{{
repro_reanalysis__spatial_clean <- function(rec) {
    prov <- if (is.list(rec$provenance)) rec$provenance else list()
    sp <- if (is.list(prov$spatial)) prov$spatial else list()
    out <- list(
        method = state__nonempty_chr1(
            state__coalesce(
                sp$method,
                if (is.list(rec$options)) {
                    rec$options$extraction_method
                } else {
                    NULL
                }
            ),
            default = "nearest"
        ),
        grid_role = state__nonempty_chr1(sp$grid_role, default = NULL),
        nearest_convention = state__nonempty_chr1(
            sp$nearest_convention,
            default = NULL
        ),
        elevation_adjustment = repro__bool_or_null(sp$elevation_adjustment),
        land_mask_filter = repro__bool_or_null(sp$land_mask_filter)
    )
    if (is.list(rec$grid)) {
        out$grid <- list(
            latitude = repro__num_or_null(rec$grid$latitude),
            longitude = repro__num_or_null(rec$grid$longitude)
        )
    }
    if (is.list(sp$sources) && length(sp$sources)) {
        out$sources <- repro__json_array(lapply(sp$sources, function(s) {
            list(
                role = state__nonempty_chr1(s$role, default = "corner"),
                grid_lat = repro__num_or_null(s$grid_lat),
                grid_lon = repro__num_or_null(s$grid_lon),
                grid_dist_km = repro__num_or_null(s$grid_dist_km),
                weight = repro__num_or_null(s$weight)
            )
        }))
    }
    out
}
# }}}

# Return the single uniform non-NULL value across a list of per-site values, or
# NULL when empty, partially missing, or heterogeneous across sites.
# repro_reanalysis__uniform_value {{{
repro_reanalysis__uniform_value <- function(vals) {
    if (!length(vals)) {
        return(NULL)
    }
    if (any(vapply(vals, is.null, logical(1L)))) {
        return(NULL)
    }
    first <- vals[[1L]]
    if (length(vals) == 1L) {
        return(first)
    }
    if (is.list(first)) {
        h0 <- repro__canonical_sha256(first)
        for (i in seq.int(2L, length(vals))) {
            if (!identical(repro__canonical_sha256(vals[[i]]), h0)) {
                return(NULL)
            }
        }
        return(first)
    }
    for (i in seq.int(2L, length(vals))) {
        if (!identical(vals[[i]], first)) {
            return(NULL)
        }
    }
    first
}
# }}}

# Build Spec for ERA5 reanalysis annual EPW pipeline (`reanalysis_epw`).
# repro_reanalysis__build_spec {{{
repro_reanalysis__build_spec <- function(
    x,
    store = NULL,
    external_references = NULL
) {
    loaded <- repro_reanalysis__load_receipts(x)
    receipts <- loaded$receipts

    job_recs <- Filter(function(r) is.list(r$site), receipts)
    sites_raw <- if (length(job_recs)) {
        lapply(job_recs, function(r) {
            elev_src <- state__coalesce(
                r$elevation_source,
                state__coalesce(
                    if (is.list(r$provenance)) {
                        r$provenance$elevation_source
                    } else {
                        NULL
                    },
                    r$site$elevation_source
                )
            )
            repro_reanalysis__site_to_spec(r$site, elevation_source = elev_src)
        })
    } else {
        lapply(receipts, function(r) {
            repro_reanalysis__site_to_spec(list(
                id = state__nonempty_chr1(r$site, default = "site")
            ))
        })
    }
    sites_spec <- repro__dedup_sites(sites_raw)

    ref_rec <- if (length(job_recs)) job_recs[[1L]] else receipts[[1L]]
    opts <- if (is.list(ref_rec$options)) ref_rec$options else list()
    prov <- if (is.list(ref_rec$provenance)) ref_rec$provenance else list()
    product_val <- state__nonempty_chr1(
        state__coalesce(ref_rec$product, prov$product),
        default = "single_levels"
    )
    if (!product_val %in% c("single_levels", "land")) {
        product_val <- "single_levels"
    }
    access_val <- repro_reanalysis__access(ref_rec)
    years <- sort(unique(collapse::na_rm(vapply(
        receipts,
        function(r) {
            state__coalesce(repro__int_or_null(r$year), NA_integer_)
        },
        integer(1L)
    ))))
    periods_val <- if (length(years)) {
        repro__json_array(as.integer(years))
    } else {
        "unspecified"
    }

    site_elev_srcs <- lapply(sites_spec, `[[`, "elevation_source")
    elev_src <- repro_reanalysis__uniform_value(site_elev_srcs)

    list(
        `$schema` = REPRO_SPEC_SCHEMA_URI,
        schema_version = REPRO_SCHEMA_VERSION,
        pipeline = "reanalysis_epw",
        sites = sites_spec,
        sources = list(
            reanalysis = list(
                dataset = "era5",
                product = product_val,
                variables = repro__json_array(ERA_EPW_VARIABLES),
                frequency = "1hr",
                access = access_val,
                dataset_id = state__nonempty_chr1(
                    prov$dataset_id,
                    default = NULL
                ),
                options = NULL
            )
        ),
        periods = periods_val,
        transforms = NULL,
        reference = NULL,
        calibration = NULL,
        aggregate = NULL,
        control = list(
            extraction_method = state__nonempty_chr1(
                opts$extraction_method,
                default = "nearest"
            ),
            leap_day = state__nonempty_chr1(opts$leap_day, default = "drop"),
            start_day = state__nonempty_chr1(
                opts$start_day,
                default = "calendar"
            ),
            precipitation = state__nonempty_chr1(
                opts$precipitation,
                default = "total_water_equivalent"
            ),
            elevation_source = elev_src
        ),
        external_references = external_references
    )
}
# }}}

# Build Lock for ERA5 reanalysis annual EPW pipeline (`reanalysis_epw`).
# repro_reanalysis__build_lock {{{
repro_reanalysis__build_lock <- function(
    x,
    spec = NULL,
    store = NULL,
    output_dir = NULL,
    external_references = NULL
) {
    if (is.null(spec)) {
        spec <- repro_reanalysis__build_spec(
            x,
            store = store,
            external_references = external_references
        )
    }
    ext_refs <- state__coalesce(
        external_references,
        spec$external_references
    )
    loaded <- repro_reanalysis__load_receipts(x)
    receipts <- loaded$receipts
    run_dir <- loaded$dir
    base_dir <- state__coalesce(output_dir, run_dir)

    job_recs <- Filter(function(r) is.list(r$site), receipts)
    ref_rec <- if (length(job_recs)) job_recs[[1L]] else receipts[[1L]]
    ref_opts <- if (is.list(ref_rec$options)) ref_rec$options else list()
    ref_prov <- if (is.list(ref_rec$provenance)) ref_rec$provenance else list()
    ref_access <- repro_reanalysis__access(ref_rec)

    # Preallocate asset buffer with an upper bound derived from job receipts.
    max_assets <- 0L
    for (rec in job_recs) {
        prov <- if (is.list(rec$provenance)) rec$provenance else list()
        if (is.list(prov$files)) {
            max_assets <- max_assets + length(prov$files)
        }
        if (is.list(prov$asset_sha256)) {
            max_assets <- max_assets +
                length(unlist(prov$asset_sha256, use.names = FALSE))
        }
        if (is.list(prov$geopotential)) {
            max_assets <- max_assets + 1L
        }
    }
    asset_buf <- vector("list", max_assets)
    seen_assets <- character(max_assets)
    n_assets <- 0L

    add_asset <- function(
        role,
        sha256,
        filename_hint = NULL,
        bytes = NULL,
        request_hash = NULL
    ) {
        sha <- repro__sha256_or_null(sha256)
        if (is.null(sha)) {
            return(invisible(NULL))
        }
        key <- paste(role, sha, state__coalesce(filename_hint, ""), sep = "|")
        if (n_assets > 0L && key %in% seen_assets[seq_len(n_assets)]) {
            return(invisible(NULL))
        }
        n_assets <<- n_assets + 1L
        seen_assets[[n_assets]] <<- key
        asset_buf[[n_assets]] <<- list(
            role = role,
            filename_hint = repro__rel_path_hint(
                filename_hint,
                base_dir = NULL
            ),
            sha256 = sha,
            bytes = repro__int_or_null(bytes, lower = 0L),
            request_hash = state__nonempty_chr1(request_hash, default = NULL)
        )
        invisible(NULL)
    }

    # Optional enrichment from reanalysis.duckdb if a store is present.
    asset_lookup <- list()
    re_store_dir <- state__coalesce(
        store,
        if (!is.null(run_dir)) file.path(run_dir, "reanalysis-store") else NULL
    )
    if (
        !is.null(re_store_dir) &&
            file.exists(reanalysis_store__db_path(re_store_dir))
    ) {
        ast_dt <- reanalysis_store__with_db(
            re_store_dir,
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
                data.table::as.data.table(ddb_read_table(
                    conn,
                    "reanalysis_assets"
                ))
            }
        )
        if (nrow(ast_dt)) {
            n_ast <- nrow(ast_dt)
            lk_keys <- character(n_ast)
            lk_vals <- vector("list", n_ast)
            n_lk <- 0L
            for (i in seq_len(n_ast)) {
                sha_k <- repro__sha256_or_null(ast_dt$sha256[[i]])
                if (!is.null(sha_k)) {
                    n_lk <- n_lk + 1L
                    lk_keys[[n_lk]] <- sha_k
                    lk_vals[[n_lk]] <- list(
                        filename_hint = basename(as.character(ast_dt$path[[
                            i
                        ]])),
                        bytes = ast_dt$bytes[[i]],
                        request_hash = ast_dt$request_hash[[i]]
                    )
                }
            }
            if (n_lk > 0L) {
                asset_lookup <- stats::setNames(
                    lk_vals[seq_len(n_lk)],
                    lk_keys[seq_len(n_lk)]
                )
            }
        }
    }

    n_jobs <- length(job_recs)
    sn_buf <- vector("list", n_jobs)
    seen_sn <- character(n_jobs)
    n_sn <- 0L

    rs_buf <- vector("list", n_jobs)
    seen_rs <- character(n_jobs)
    n_rs <- 0L

    out_buf <- vector("list", n_jobs)
    n_out <- 0L

    for (rec in job_recs) {
        prov <- if (is.list(rec$provenance)) rec$provenance else list()
        opts <- if (is.list(rec$options)) rec$options else list()
        site <- rec$site
        site_id <- state__nonempty_chr1(site$id, default = "site")
        rec_access <- repro_reanalysis__access(rec)
        elev_src_raw <- state__nonempty_chr1(
            state__coalesce(
                rec$elevation_source,
                state__coalesce(prov$elevation_source, site$elevation_source)
            ),
            default = NULL
        )
        elev_src <- if (
            !is.null(elev_src_raw) &&
                elev_src_raw %in%
                    c("explicit", "epw", "era5_geopotential", "none")
        ) {
            elev_src_raw
        } else {
            NULL
        }

        # Collect assets from local files, reanalysis store hashes, and
        # geopotential.
        if (is.list(prov$files) && length(prov$files)) {
            for (f in prov$files) {
                if (is.list(f)) {
                    add_asset(
                        role = "local_netcdf",
                        sha256 = f$sha256,
                        filename_hint = if (!is.null(f$path)) {
                            basename(as.character(f$path[[1L]]))
                        } else {
                            NULL
                        }
                    )
                }
            }
        }
        if (is.list(prov$asset_sha256) && length(prov$asset_sha256)) {
            v_names <- names(prov$asset_sha256)
            for (vi in seq_along(prov$asset_sha256)) {
                v_nm <- if (!is.null(v_names) && nzchar(v_names[[vi]])) {
                    v_names[[vi]]
                } else {
                    "variable"
                }
                hashes <- unlist(prov$asset_sha256[[vi]], use.names = FALSE)
                for (h in hashes) {
                    sha_h <- repro__sha256_or_null(h)
                    info_h <- if (!is.null(sha_h)) {
                        asset_lookup[[sha_h]]
                    } else {
                        NULL
                    }
                    add_asset(
                        role = paste0("reanalysis_", v_nm),
                        sha256 = sha_h,
                        filename_hint = if (is.list(info_h)) {
                            info_h$filename_hint
                        } else {
                            NULL
                        },
                        bytes = if (is.list(info_h)) info_h$bytes else NULL,
                        request_hash = if (is.list(info_h)) {
                            info_h$request_hash
                        } else {
                            NULL
                        }
                    )
                }
            }
        }
        site_geo_sha <- NULL
        if (
            is.list(prov$geopotential) &&
                !is.null(prov$geopotential$asset_sha256)
        ) {
            site_geo_sha <- repro__sha256_or_null(
                prov$geopotential$asset_sha256
            )
            if (!is.null(site_geo_sha)) {
                info_g <- asset_lookup[[site_geo_sha]]
                add_asset(
                    role = "geopotential",
                    sha256 = site_geo_sha,
                    filename_hint = if (is.list(info_g)) {
                        info_g$filename_hint
                    } else {
                        NULL
                    },
                    bytes = if (is.list(info_g)) info_g$bytes else NULL,
                    request_hash = if (is.list(info_g)) {
                        info_g$request_hash
                    } else {
                        NULL
                    }
                )
            }
        }

        # Record complete per-site provenance in inputs$reanalysis$sites
        # without collapsing multi-site runs to the first site.
        if (!(n_rs > 0L && site_id %in% seen_rs[seq_len(n_rs)])) {
            n_rs <- n_rs + 1L
            seen_rs[[n_rs]] <- site_id
            rs_buf[[n_rs]] <- list(
                site_id = site_id,
                elevation_source = elev_src,
                elevation_m = repro__num_or_null(site$elevation),
                geopotential_asset_sha256 = site_geo_sha,
                spatial = repro_reanalysis__spatial_clean(rec)
            )
        }

        # Build spatial_neighborhood per unique site
        if (
            !(n_sn > 0L && site_id %in% seen_sn[seq_len(n_sn)]) &&
                is.list(rec$grid)
        ) {
            sp <- if (is.list(prov$spatial)) prov$spatial else list()
            meth <- state__nonempty_chr1(
                state__coalesce(sp$method, opts$extraction_method),
                default = "nearest"
            )
            if (!meth %in% c("nearest", "idw", "bilinear", "mean")) {
                meth <- "nearest"
            }
            corners <- if (is.list(sp$sources) && length(sp$sources)) {
                lapply(seq_along(sp$sources), function(k) {
                    s <- sp$sources[[k]]
                    list(
                        role = state__nonempty_chr1(
                            s$role,
                            default = paste0("corner_", k)
                        ),
                        grid_lon = as.numeric(s$grid_lon),
                        grid_lat = as.numeric(s$grid_lat),
                        grid_elevation_m = NULL,
                        grid_dist_km = repro__num_or_null(s$grid_dist_km),
                        weight = max(
                            0,
                            min(
                                1,
                                state__coalesce(
                                    repro__num_or_null(s$weight),
                                    1 / length(sp$sources)
                                )
                            )
                        )
                    )
                })
            } else {
                list(list(
                    role = "nearest",
                    grid_lon = as.numeric(rec$grid$longitude),
                    grid_lat = as.numeric(rec$grid$latitude),
                    grid_elevation_m = NULL,
                    grid_dist_km = NULL,
                    weight = 1
                ))
            }
            n_sn <- n_sn + 1L
            seen_sn[[n_sn]] <- site_id
            sn_buf[[n_sn]] <- list(
                site_id = site_id,
                variable_id = "era5_epw_bundle",
                source_key = state__nonempty_chr1(
                    prov$dataset_id,
                    default = NULL
                ),
                extraction_method = meth,
                target_lon = as.numeric(site$longitude),
                target_lat = as.numeric(site$latitude),
                native_calendar = "proleptic_gregorian",
                corners = repro__json_array(corners)
            )
        }

        # Build output_item for written EPW
        epw_path <- state__nonempty_chr1(rec$epw, default = NULL)
        if (is.null(epw_path)) {
            next
        }
        epw_sha <- repro__sha256_or_null(rec$output_sha256)
        if (is.null(epw_sha)) {
            next
        }
        pid <- state__nonempty_chr1(rec$product_id, default = NULL)
        if (is.null(pid)) {
            if (identical(rec$status, "complete")) {
                cli::cli_abort(
                    "Reanalysis EPW receipt {.path {rec$`__receipt_path`}} is missing required {.field product_id}."
                )
            }
            next
        }
        fsize <- state__coalesce(
            repro__int_or_null(rec$file_size, lower = 0L),
            0L
        )

        acq_status <- if (identical(rec$status, "complete")) {
            "complete"
        } else {
            "failed"
        }
        max_hr_diff <- repro__num_or_null(
            rec$max_humidity_ratio_difference_kg_kg
        )
        qa_info <- repro__receipt_qa_to_lock(
            rec,
            acq_status = acq_status,
            extra_warn = !is.null(max_hr_diff) && max_hr_diff > 1e-4
        )
        qa_lock <- qa_info$qa
        usability_status <- qa_info$usability_status

        n_out <- n_out + 1L
        out_buf[[n_out]] <- list(
            product_id = pid,
            pipeline = "reanalysis_epw",
            artifact_type = "epw",
            case_id = NULL,
            site_id = site_id,
            dimensions = list(
                year = repro__int_or_null(rec$year),
                product = state__nonempty_chr1(
                    rec$product,
                    default = "single_levels"
                ),
                access = rec_access,
                extraction_method = state__nonempty_chr1(
                    opts$extraction_method,
                    default = "nearest"
                ),
                leap_day = state__nonempty_chr1(
                    opts$leap_day,
                    default = "drop"
                ),
                start_day = state__nonempty_chr1(
                    opts$start_day,
                    default = "calendar"
                ),
                precipitation = state__nonempty_chr1(
                    opts$precipitation,
                    default = "total_water_equivalent"
                ),
                elevation_source = state__coalesce(elev_src, "explicit"),
                hours = repro__int_or_null(rec$hours, lower = 0L),
                omitted_hours = repro__int_or_null(
                    rec$omitted_hours,
                    lower = 0L
                ),
                max_humidity_ratio_difference_kg_kg = max_hr_diff
            ),
            baseline_epw_sha256 = NULL,
            path_hint = repro__rel_path_hint(epw_path, base_dir = base_dir),
            file_size = fsize,
            sha256 = epw_sha,
            created_at = repro__iso_utc(rec$started_at),
            acquisition_status = acq_status,
            usability_status = usability_status,
            qa = qa_lock
        )
    }

    reanalysis_sites <- rs_buf[seq_len(n_rs)]
    spatial_neighborhoods <- sn_buf[seq_len(n_sn)]
    outputs <- out_buf[seq_len(n_out)]
    assets <- asset_buf[seq_len(n_assets)]

    # Keep top-level scalar fields populated when uniform across all sites (or
    # single-site) and NULL when site-specific, while `sites` always holds the
    # complete per-site provenance.
    top_elev_src <- repro_reanalysis__uniform_value(lapply(
        reanalysis_sites,
        `[[`,
        "elevation_source"
    ))
    top_elev_m <- repro_reanalysis__uniform_value(lapply(
        reanalysis_sites,
        `[[`,
        "elevation_m"
    ))
    top_geo_sha <- repro_reanalysis__uniform_value(lapply(
        reanalysis_sites,
        `[[`,
        "geopotential_asset_sha256"
    ))
    top_spatial <- repro_reanalysis__uniform_value(lapply(
        reanalysis_sites,
        `[[`,
        "spatial"
    ))

    reanalysis_input <- list(
        product = state__coalesce(
            spec$sources$reanalysis$product,
            "single_levels"
        ),
        access = ref_access,
        dataset_id = state__nonempty_chr1(ref_prov$dataset_id, default = NULL),
        extraction_method = state__nonempty_chr1(
            ref_opts$extraction_method,
            default = "nearest"
        ),
        elevation_source = top_elev_src,
        elevation_m = top_elev_m,
        geopotential_asset_sha256 = top_geo_sha,
        spatial = top_spatial,
        sites = if (n_rs > 0L) repro__json_array(reanalysis_sites) else NULL,
        assets = repro__json_array(assets)
    )

    env_saved <- list(
        epwshiftr_version = state__nonempty_chr1(
            ref_rec$epwshiftr_version,
            default = NULL
        ),
        r_version = state__nonempty_chr1(ref_rec$R_version, default = NULL)
    )

    list(
        `$schema` = REPRO_LOCK_SCHEMA_URI,
        schema_version = REPRO_SCHEMA_VERSION,
        pipeline = "reanalysis_epw",
        spec_sha256 = repro__canonical_sha256(spec),
        spec_summary = list(
            pipeline = "reanalysis_epw",
            product = reanalysis_input$product,
            access = reanalysis_input$access,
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
        environment = repro__environment(saved_json = env_saved),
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
            reanalysis_options = list(
                leap_day = state__nonempty_chr1(
                    ref_opts$leap_day,
                    default = "drop"
                ),
                start_day = state__nonempty_chr1(
                    ref_opts$start_day,
                    default = "calendar"
                ),
                precipitation = state__nonempty_chr1(
                    ref_opts$precipitation,
                    default = "total_water_equivalent"
                ),
                extraction_method = state__nonempty_chr1(
                    ref_opts$extraction_method,
                    default = "nearest"
                ),
                implementation_sha256 = repro__sha256_or_null(
                    ref_rec$implementation_sha256
                )
            )
        ),
        outputs = repro__json_array(outputs),
        external_references = ext_refs
    )
}
# }}}

# vim: fdm=marker :
