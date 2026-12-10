#' @include repro-core.R product-id.R epw-aggregate.R
NULL

# Independent multi-year EPW aggregation (`aggregate_epw`) Spec/Lock exporter.
#
# Handles result tables returned by `shift_epw_aggregate()` and persisted output
# directories (`*.receipt.json`), reading the unified structured `receipt$site`
# object directly without credentials or absolute filesystem paths.

# Dispatch predicate called by R/repro-core.R for shift_epw_aggregate() tables
# and output directories.
# repro_aggregate__handles {{{
repro_aggregate__handles <- function(x) {
    if (is.data.frame(x)) {
        return(all(
            c(
                "product_id",
                "site",
                "method",
                "epw",
                "receipt",
                "selected_years"
            ) %in%
                names(x)
        ))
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
            length(list.files(
                dir_path,
                pattern = "\\.receipt\\.json$",
                full.names = TRUE
            )) >
                0L
        )
    }
    FALSE
}
# }}}

# Resolve receipts and base directory for a shift_epw_aggregate() result table
# or output directory.
# repro_aggregate__load_receipts {{{
repro_aggregate__load_receipts <- function(x) {
    agg_dir <- NULL
    receipt_paths <- character()
    if (is.character(x) && length(x) == 1L) {
        agg_dir <- normalizePath(
            path.expand(x),
            winslash = "/",
            mustWork = TRUE
        )
        receipt_paths <- sort(list.files(
            agg_dir,
            pattern = "\\.receipt\\.json$",
            full.names = TRUE
        ))
    } else if (is.data.frame(x)) {
        if ("receipt" %in% names(x)) {
            receipt_paths <- as.character(x$receipt)
        }
        if (length(receipt_paths)) {
            first_p <- receipt_paths[
                !is.na(receipt_paths) & nzchar(receipt_paths)
            ]
            if (length(first_p)) {
                agg_dir <- normalizePath(
                    dirname(first_p[[1L]]),
                    winslash = "/",
                    mustWork = FALSE
                )
            }
        }
    }
    receipts <- repro__load_receipt_files(receipt_paths, base_dir = agg_dir)
    if (!length(receipts)) {
        cli::cli_abort("No readable EPW aggregation receipt files were found.")
    }
    list(dir = agg_dir, receipts = receipts)
}
# }}}

# Extract the structured site object from an aggregation receipt and convert it
# into spec.schema.json#/$defs/site.
# repro_aggregate__site_to_spec {{{
repro_aggregate__site_to_spec <- function(rec) {
    site <- rec$site
    if (!is.list(site)) {
        cli::cli_abort(
            "EPW aggregation receipt {.path {rec$`__receipt_path`}} must contain a structured {.field site} object."
        )
    }
    sid <- state__nonempty_chr1(site$id, default = NULL)
    if (is.null(sid)) {
        cli::cli_abort(
            "EPW aggregation receipt {.path {rec$`__receipt_path`}} is missing {.field site$id}."
        )
    }
    elev <- repro__num_or_null(site$elevation)
    list(
        id = sid,
        label = state__nonempty_chr1(site$city, default = NULL),
        lon = repro__num_or_null(site$longitude),
        lat = repro__num_or_null(site$latitude),
        timezone = repro__num_or_null(state__coalesce(
            site$time_zone,
            site$timezone
        )),
        elevation = elev,
        elevation_source = if (!is.null(elev)) "epw" else NULL,
        city = state__nonempty_chr1(site$city, default = NULL),
        state = state__nonempty_chr1(
            state__coalesce(site$state_province, site$state),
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

# Extract normalized named numeric weights object from an aggregation receipt,
# returning NULL when empty.
# repro_aggregate__weights_object {{{
repro_aggregate__weights_object <- function(w) {
    if (!is.list(w) || !length(w) || is.null(names(w))) {
        return(NULL)
    }
    vals <- lapply(w, repro__num_or_null)
    vals <- Filter(Negate(is.null), vals)
    if (!length(vals)) NULL else repro__json_object(vals)
}
# }}}

# Build Spec for independent multi-year EPW aggregation (`aggregate_epw`).
# repro_aggregate__build_spec {{{
repro_aggregate__build_spec <- function(
    x,
    store = NULL,
    external_references = NULL
) {
    loaded <- repro_aggregate__load_receipts(x)
    receipts <- loaded$receipts

    sites_spec <- repro__dedup_sites(lapply(
        receipts,
        repro_aggregate__site_to_spec
    ))

    max_inputs <- sum(vapply(
        receipts,
        function(r) {
            if (is.list(r$input_files)) length(r$input_files) else 0L
        },
        integer(1L)
    ))
    in_buf <- vector("list", max_inputs)
    seen_in <- character(max_inputs)
    years_buf <- integer(max_inputs)
    n_in <- 0L

    for (rec in receipts) {
        site_id <- state__nonempty_chr1(rec$site$id, default = "site")
        if (is.list(rec$input_files) && length(rec$input_files)) {
            for (f in rec$input_files) {
                if (!is.list(f)) {
                    next
                }
                yr <- repro__int_or_null(f$year)
                if (is.null(yr)) {
                    next
                }
                sha <- repro__sha256_or_null(f$sha256)
                hint <- repro__rel_path_hint(
                    if (!is.null(f$path)) {
                        basename(as.character(f$path[[1L]]))
                    } else {
                        NULL
                    },
                    base_dir = NULL
                )
                key <- paste(
                    site_id,
                    yr,
                    state__coalesce(sha, ""),
                    sep = "|"
                )
                if (n_in > 0L && key %in% seen_in[seq_len(n_in)]) {
                    next
                }
                n_in <- n_in + 1L
                seen_in[[n_in]] <- key
                years_buf[[n_in]] <- as.integer(yr)
                in_buf[[n_in]] <- list(
                    site_id = site_id,
                    year = as.integer(yr),
                    path_hint = hint,
                    sha256 = sha
                )
            }
        }
    }
    input_epws <- in_buf[seq_len(n_in)]
    all_years <- sort(unique(years_buf[seq_len(n_in)]))

    ref <- receipts[[1L]]
    req_w <- repro_aggregate__weights_object(ref$requested_weights)
    if (is.null(req_w)) {
        req_w <- repro_aggregate__weights_object(ref$weights)
    }
    agg_opts <- if (
        is.list(ref$options) &&
            length(ref$options) &&
            !is.null(names(ref$options))
    ) {
        repro__json_object(ref$options)
    } else {
        NULL
    }

    list(
        `$schema` = REPRO_SPEC_SCHEMA_URI,
        schema_version = REPRO_SCHEMA_VERSION,
        pipeline = "aggregate_epw",
        sites = sites_spec,
        sources = list(
            input_epws = repro__json_array(input_epws)
        ),
        periods = if (length(all_years)) {
            repro__json_array(as.integer(all_years))
        } else {
            NULL
        },
        transforms = NULL,
        reference = NULL,
        calibration = NULL,
        aggregate = list(
            method = state__nonempty_chr1(ref$method, default = "tmy"),
            id = state__nonempty_chr1(ref$id, default = NULL),
            selection_mode = state__nonempty_chr1(
                ref$selection_mode,
                default = NULL
            ),
            weights = req_w,
            boundary_smoothing_hours = repro__int_or_null(
                ref$boundary_smoothing_hours,
                lower = 0L
            ),
            years = if (length(all_years)) {
                repro__json_array(as.integer(all_years))
            } else {
                NULL
            },
            options = agg_opts
        ),
        control = NULL,
        external_references = external_references
    )
}
# }}}

# Build Lock for independent multi-year EPW aggregation (`aggregate_epw`).
# repro_aggregate__build_lock {{{
repro_aggregate__build_lock <- function(
    x,
    spec = NULL,
    store = NULL,
    output_dir = NULL,
    external_references = NULL
) {
    if (is.null(spec)) {
        spec <- repro_aggregate__build_spec(
            x,
            store = store,
            external_references = external_references
        )
    }
    ext_refs <- state__coalesce(
        external_references,
        spec$external_references
    )
    loaded <- repro_aggregate__load_receipts(x)
    receipts <- loaded$receipts
    agg_dir <- loaded$dir
    base_dir <- state__coalesce(output_dir, agg_dir)

    max_inputs <- sum(vapply(
        receipts,
        function(r) {
            if (is.list(r$input_files)) length(r$input_files) else 0L
        },
        integer(1L)
    ))
    n_recs <- length(receipts)

    in_buf <- vector("list", max_inputs)
    seen_in <- character(max_inputs)
    n_in <- 0L

    out_buf <- vector("list", n_recs)
    n_out <- 0L

    rec_pids <- character(n_recs)
    rec_by_pid_buf <- vector("list", n_recs)
    n_rec_pid <- 0L

    for (rec in receipts) {
        if (!is.list(rec$site)) {
            cli::cli_abort(
                "EPW aggregation receipt {.path {rec$`__receipt_path`}} must contain a structured {.field site} object."
            )
        }
        site_id <- state__nonempty_chr1(rec$site$id, default = NULL)
        if (is.null(site_id)) {
            cli::cli_abort(
                "EPW aggregation receipt {.path {rec$`__receipt_path`}} is missing {.field site$id}."
            )
        }
        if (is.list(rec$input_files) && length(rec$input_files)) {
            for (f in rec$input_files) {
                if (!is.list(f)) {
                    next
                }
                yr <- repro__int_or_null(f$year)
                sha <- repro__sha256_or_null(f$sha256)
                if (is.null(yr) || is.null(sha)) {
                    next
                }
                raw_p <- state__nonempty_chr1(f$path, default = NULL)
                fsize <- if (!is.null(raw_p) && file.exists(raw_p)) {
                    repro__int_or_null(
                        file.info(raw_p, extra_cols = FALSE)$size,
                        lower = 0L
                    )
                } else {
                    NULL
                }
                hint <- repro__rel_path_hint(
                    if (!is.null(raw_p)) basename(raw_p) else NULL,
                    base_dir = NULL
                )
                key <- paste(site_id, yr, sha, sep = "|")
                if (n_in > 0L && key %in% seen_in[seq_len(n_in)]) {
                    next
                }
                n_in <- n_in + 1L
                seen_in[[n_in]] <- key
                in_buf[[n_in]] <- list(
                    site_id = site_id,
                    year = as.integer(yr),
                    filename_hint = hint,
                    sha256 = sha,
                    file_size = fsize
                )
            }
        }

        epw_path <- state__nonempty_chr1(rec$output_epw, default = NULL)
        epw_sha <- repro__sha256_or_null(rec$output_sha256)
        if (is.null(epw_sha)) {
            next
        }
        pid <- state__nonempty_chr1(rec$product_id, default = NULL)
        if (is.null(pid)) {
            if (identical(rec$status, "complete")) {
                cli::cli_abort(
                    "EPW aggregation receipt {.path {rec$`__receipt_path`}} is missing required {.field product_id}."
                )
            }
            next
        }
        fsize <- state__coalesce(
            repro__int_or_null(rec$file_size, lower = 0L),
            0L
        )

        has_diag_warn <- FALSE
        if (is.list(rec$diagnostics) && length(rec$diagnostics)) {
            for (d in rec$diagnostics) {
                if (
                    is.list(d) &&
                        identical(
                            tolower(state__nonempty_chr1(
                                d$severity,
                                default = ""
                            )),
                            "warning"
                        )
                ) {
                    has_diag_warn <- TRUE
                    break
                }
            }
        }

        acq_status <- if (identical(rec$status, "complete")) {
            "complete"
        } else {
            "failed"
        }
        qa_info <- repro__receipt_qa_to_lock(
            rec,
            acq_status = acq_status,
            extra_warn = has_diag_warn
        )
        qa_lock <- qa_info$qa
        usability_status <- qa_info$usability_status

        n_rec_pid <- n_rec_pid + 1L
        rec_pids[[n_rec_pid]] <- pid
        rec_by_pid_buf[[n_rec_pid]] <- rec

        in_yrs_vec <- as.integer(unlist(rec$input_years, use.names = FALSE))
        dims <- list(
            method = state__nonempty_chr1(rec$method, default = "tmy"),
            id = state__nonempty_chr1(rec$id, default = NULL),
            selection_mode = state__nonempty_chr1(
                rec$selection_mode,
                default = NULL
            ),
            n_years = as.integer(length(in_yrs_vec)),
            input_years = repro__json_array(in_yrs_vec)
        )
        if (is.list(rec$identity) && length(rec$identity)) {
            for (nm in names(rec$identity)) {
                if (nzchar(nm) && !is.null(rec$identity[[nm]])) {
                    dims[[nm]] <- rec$identity[[nm]]
                }
            }
        }

        n_out <- n_out + 1L
        out_buf[[n_out]] <- list(
            product_id = pid,
            pipeline = "aggregate_epw",
            artifact_type = "epw",
            case_id = NULL,
            site_id = site_id,
            dimensions = dims,
            baseline_epw_sha256 = NULL,
            path_hint = repro__rel_path_hint(epw_path, base_dir = base_dir),
            file_size = fsize,
            sha256 = epw_sha,
            created_at = repro__iso_utc(rec$created_at),
            acquisition_status = acq_status,
            usability_status = usability_status,
            qa = qa_lock
        )
    }

    input_epws <- in_buf[seq_len(n_in)]
    outputs <- out_buf[seq_len(n_out)]
    receipts_by_pid <- if (n_rec_pid > 0L) {
        stats::setNames(
            rec_by_pid_buf[seq_len(n_rec_pid)],
            rec_pids[seq_len(n_rec_pid)]
        )
    } else {
        list()
    }
    sel_fmt <- repro__format_aggregate_selection(receipts_by_pid)

    ref <- receipts[[1L]]
    selected_years_val <- sel_fmt$selected_years
    selected_months_val <- sel_fmt$selected_months

    resolved_agg <- list(
        method = state__nonempty_chr1(ref$method, default = "tmy"),
        id = state__nonempty_chr1(ref$id, default = NULL),
        fn_hash = state__nonempty_chr1(ref$fn_hash, default = NULL),
        selection_mode = state__nonempty_chr1(
            ref$selection_mode,
            default = NULL
        ),
        weights = repro_aggregate__weights_object(ref$weights),
        requested_weights = repro_aggregate__weights_object(
            ref$requested_weights
        ),
        boundary_smoothing_hours = repro__int_or_null(
            ref$boundary_smoothing_hours,
            lower = 0L
        ),
        options = if (
            is.list(ref$options) &&
                length(ref$options) &&
                !is.null(names(ref$options))
        ) {
            repro__json_object(ref$options)
        } else {
            NULL
        },
        selected_years = selected_years_val,
        selected_months = selected_months_val
    )

    env_saved <- list(
        epwshiftr_version = state__nonempty_chr1(
            ref$epwshiftr_version,
            default = NULL
        )
    )

    list(
        `$schema` = REPRO_LOCK_SCHEMA_URI,
        schema_version = REPRO_SCHEMA_VERSION,
        pipeline = "aggregate_epw",
        spec_sha256 = repro__canonical_sha256(spec),
        spec_summary = list(
            pipeline = "aggregate_epw",
            method = resolved_agg$method,
            id = resolved_agg$id,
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
            spatial_neighborhoods = list(),
            reanalysis = NULL,
            input_epws = repro__json_array(input_epws)
        ),
        resolved_execution = list(
            transforms = list(),
            reference = NULL,
            calibration = NULL,
            climate_aggregate = NULL,
            aggregate = resolved_agg,
            reanalysis_options = NULL
        ),
        outputs = repro__json_array(outputs),
        external_references = ext_refs
    )
}
# }}}

# vim: fdm=marker :
