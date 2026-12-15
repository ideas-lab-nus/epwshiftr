#' @include repro-core.R shift-stage.R shift-persist.R shift-run-store.R shift-outputs-enrich.R
NULL

# Future EPW reproducible workflow Spec and Lock exporter.
#
# Handles ShiftBatch, ShiftRun, ShiftPlan (Spec only), ShiftOutputs, and
# character(1) persisted run/batch IDs resolved through shift_get().

# Identify whether `x` belongs to the future EPW workflow family.
# Existing filesystem directories or files are left to sibling pipeline
# exporters (reanalysis_epw / aggregate_epw).
# repro_future__handles {{{
repro_future__handles <- function(x) {
    if (
        S7::S7_inherits(x, ShiftBatch) ||
            S7::S7_inherits(x, ShiftRun) ||
            S7::S7_inherits(x, ShiftPlan) ||
            S7::S7_inherits(x, ShiftOutputs)
    ) {
        return(TRUE)
    }
    if (is.character(x) && length(x) == 1L && !is.na(x)) {
        val <- trimws(x)
        return(nzchar(val) && !dir.exists(val) && !file.exists(val))
    }
    FALSE
}
# }}}

# Resolve a supported input object or saved run/batch ID.
# repro_future__resolve_input {{{
repro_future__resolve_input <- function(x, store = NULL) {
    if (is.character(x)) {
        x <- shift_get(trimws(x), store = store)
    }
    if (
        !S7::S7_inherits(x, ShiftBatch) &&
            !S7::S7_inherits(x, ShiftRun) &&
            !S7::S7_inherits(x, ShiftPlan) &&
            !S7::S7_inherits(x, ShiftOutputs)
    ) {
        cli::cli_abort(
            "Resolved target of class {.cls {class(x)}} is not a future EPW workflow object."
        )
    }
    x
}
# }}}

# Recursively strip internal epwshiftr sentinel keys (such as
# `.__epwshiftr_climate_aggregate__` or any `.__epwshiftr_*__` marker) from
# nested lists so internal persistence markers never leak into Spec or Lock
# JSON.
# repro_future__strip_internal_sentinels {{{
repro_future__strip_internal_sentinels <- function(x) {
    if (S7::S7_inherits(x, ClimateAggregateSpec)) {
        x <- climate_agg__to_spec(x)
    }
    if (!is.list(x) || is.data.frame(x)) {
        return(x)
    }
    raw <- unclass(x)
    if (!length(raw)) {
        return(x)
    }
    nms <- names(raw)
    if (!is.null(nms)) {
        drop <- !is.na(nms) & grepl("^\\.?__epwshiftr_.*__$", nms)
        if (any(drop)) {
            raw <- raw[!drop]
            nms <- nms[!drop]
        }
        if (!length(raw)) {
            return(repro__json_object())
        }
        out <- lapply(raw, repro_future__strip_internal_sentinels)
        names(out) <- nms
        return(out)
    }
    lapply(raw, repro_future__strip_internal_sentinels)
}
# }}}

# Normalize a `ClimateAggregateSpec`, shorthand string, or persisted
# `climate_aggregate` descriptor into a clean structured JSON object with no
# internal sentinel keys.
# repro_future__normalize_climate_aggregate {{{
repro_future__normalize_climate_aggregate <- function(raw) {
    if (is.null(raw)) {
        return(NULL)
    }
    if (S7::S7_inherits(raw, ClimateAggregateSpec)) {
        raw <- climate_agg__to_spec(raw)
    } else if (is.character(raw) && length(raw) == 1L && !is.na(raw)) {
        val <- trimws(raw)
        if (!nzchar(val)) {
            return(NULL)
        }
        raw <- tryCatch(
            climate_agg__to_spec(climate_agg__normalize(val)),
            error = function(e) list(method = val)
        )
    }
    if (!is.list(raw) || !length(raw)) {
        return(NULL)
    }
    cleaned <- repro_future__json_clean(
        repro_future__strip_internal_sentinels(raw)
    )
    if (!is.list(cleaned) || is.null(names(cleaned)) || !length(cleaned)) {
        return(NULL)
    }
    method <- state__nonempty_chr1(cleaned$method, default = NULL)
    if (is.null(method)) {
        return(NULL)
    }
    out <- list(
        method = method,
        id = state__nonempty_chr1(cleaned$id, default = NULL)
    )
    if (identical(method, "quantile")) {
        out$probs <- repro__num_or_null(cleaned$probs)
        out$type <- repro__int_or_null(cleaned$type, lower = 1L)
    } else if (identical(method, "trimmed_mean")) {
        out$trim <- repro__num_or_null(cleaned$trim)
    } else if (identical(method, "weighted_mean")) {
        w <- cleaned$weights
        if (identical(w, "linear_trend")) {
            out$weights <- "linear_trend"
        } else if (is.list(w) && all(c("years", "values") %in% names(w))) {
            out$weights <- list(
                years = repro__json_array(as.character(unlist(
                    w$years,
                    use.names = FALSE
                ))),
                values = repro__json_array(as.numeric(unlist(
                    w$values,
                    use.names = FALSE
                )))
            )
        } else if (is.list(w) && length(w) && !is.null(names(w))) {
            out$weights <- repro__json_object(w)
        }
    }
    fn_h <- state__nonempty_chr1(cleaned$fn_hash, default = NULL)
    if (!is.null(fn_h)) {
        out$fn_hash <- fn_h
    }
    ck <- state__nonempty_chr1(cleaned$cache_key, default = NULL)
    if (!is.null(ck)) {
        out$cache_key <- ck
    }
    repro__json_object(out)
}
# }}}

# Collect a clean structured `climate_aggregate` object across one or more
# transform entries (with optional explicit fallback). Returns NULL when unset,
# a single clean object when uniform across transforms, or a deterministically
# sorted map keyed by transform label when multiple distinct strategies exist.
# repro_future__collect_climate_aggregate {{{
repro_future__collect_climate_aggregate <- function(entries, fallback = NULL) {
    n <- length(entries)
    labels <- character(n)
    vals <- vector("list", n)
    seen_hashes <- character(n)
    n_found <- 0L
    n_uniq <- 0L

    for (i in seq_len(n)) {
        ent <- entries[[i]]
        if (!is.list(ent)) {
            next
        }
        ca <- repro_future__normalize_climate_aggregate(ent$climate_aggregate)
        if (is.null(ca)) {
            next
        }
        h <- repro__canonical_sha256(ca)
        lbl <- state__nonempty_chr1(
            ent$label,
            default = sprintf("transform_%d", i)
        )
        n_found <- n_found + 1L
        labels[[n_found]] <- lbl
        vals[[n_found]] <- ca
        if (!n_uniq || !(h %in% seen_hashes[seq_len(n_uniq)])) {
            n_uniq <- n_uniq + 1L
            seen_hashes[[n_uniq]] <- h
        }
    }

    if (!n_found) {
        return(repro_future__normalize_climate_aggregate(fallback))
    }
    if (n_uniq == 1L) {
        return(vals[[1L]])
    }
    lbl_used <- labels[seq_len(n_found)]
    val_used <- vals[seq_len(n_found)]
    keep <- !duplicated(lbl_used)
    lbl_used <- lbl_used[keep]
    val_used <- val_used[keep]
    ord <- order(lbl_used, method = "radix")
    repro__json_object(stats::setNames(val_used[ord], lbl_used[ord]))
}
# }}}

# Coerce arbitrary nested R metadata/option values into clean JSON-compatible
# structures (plain lists, scalars, unnamed arrays, named objects, or NULL),
# recursively stripping internal `.__epwshiftr_*__` sentinel keys.
# repro_future__json_clean {{{
repro_future__json_clean <- function(x) {
    if (is.null(x)) {
        return(NULL)
    }
    if (S7::S7_inherits(x, ClimateAggregateSpec)) {
        x <- climate_agg__to_spec(x)
    }
    if (inherits(x, "POSIXt")) {
        return(repro__iso_utc(x))
    }
    if (inherits(x, "Date")) {
        return(format(x, "%Y-%m-%d"))
    }
    if (is.function(x)) {
        return(NULL)
    }
    if (is.factor(x)) {
        x <- as.character(x)
    }
    if (is.data.frame(x)) {
        if (!nrow(x)) {
            return(list())
        }
        return(lapply(seq_len(nrow(x)), function(i) {
            row_list <- lapply(
                as.list(x[i, , drop = FALSE]),
                repro_future__json_clean
            )
            repro__json_object(row_list)
        }))
    }
    if (is.list(x)) {
        raw <- unclass(x)
        if (!length(raw)) {
            return(if (is.null(names(raw))) list() else repro__json_object())
        }
        nms <- names(raw)
        if (!is.null(nms)) {
            drop <- !is.na(nms) & grepl("^\\.?__epwshiftr_.*__$", nms)
            if (any(drop)) {
                raw <- raw[!drop]
                nms <- nms[!drop]
            }
            if (!length(raw)) {
                return(repro__json_object())
            }
            out <- lapply(raw, repro_future__json_clean)
            names(out) <- nms
            return(out)
        }
        out <- lapply(raw, repro_future__json_clean)
        return(unname(out))
    }
    if (is.atomic(x)) {
        if (!length(x)) {
            return(NULL)
        }
        nms <- names(x)
        if (!is.null(nms)) {
            drop <- !is.na(nms) & grepl("^\\.?__epwshiftr_.*__$", nms)
            if (any(drop)) {
                x <- x[!drop]
                nms <- nms[!drop]
            }
            if (!length(x)) {
                return(repro__json_object())
            }
            out <- lapply(as.list(unname(x)), repro_future__json_clean)
            names(out) <- nms
            return(out)
        }
        if (length(x) == 1L) {
            if (is.na(x)) {
                return(NULL)
            }
            if (is.double(x) && !is.finite(x)) {
                return(NULL)
            }
            return(unname(x))
        }
        vals <- as.list(unname(x))
        return(lapply(vals, function(v) {
            if (is.na(v) || (is.double(v) && !is.finite(v))) NULL else v
        }))
    }
    state__nonempty_chr1(as.character(x), default = NULL)
}
# }}}

# Identify reanalysis rows persisted in `file_catalog` (e.g. ERA5 calibration)
# so they never leak into CMIP6 provenance or CMIP6 spatial neighborhoods.
# repro_future__is_reanalysis_file_row {{{
repro_future__is_reanalysis_file_row <- function(dt) {
    if (!is.data.frame(dt) || !nrow(dt)) {
        return(logical())
    }
    n <- nrow(dt)
    nms <- names(dt)
    flag <- rep(FALSE, n)
    if ("activity_id" %in% nms) {
        flag <- flag |
            tolower(trimws(as.character(dt$activity_id))) %in% "reanalysis"
    }
    if ("variant_label" %in% nms) {
        flag <- flag |
            tolower(trimws(as.character(dt$variant_label))) %in% "reanalysis"
    }
    if ("experiment_id" %in% nms) {
        flag <- flag |
            tolower(trimws(as.character(dt$experiment_id))) %in% "observation"
    }
    flag
}
# }}}

# Collect unique existing store root directories that may hold shared
# subset_blocks or reanalysis.duckdb catalogs for a unit or batch.
# repro_future__candidate_root_stores {{{
repro_future__candidate_root_stores <- function(
    contexts,
    store = NULL,
    target = NULL
) {
    max_cands <- 3L * length(contexts) + 4L
    buf <- character(max_cands)
    n_buf <- 0L
    add_dir <- function(p) {
        val <- state__nonempty_chr1(p, default = NULL)
        if (is.null(val)) {
            return(invisible(NULL))
        }
        norm <- store_normalize_path(val)
        if (dir.exists(norm)) {
            n_buf <<- n_buf + 1L
            buf[[n_buf]] <<- norm
        }
        invisible(NULL)
    }

    add_dir(store)
    if (S7::S7_inherits(target, ShiftBatch)) {
        bp <- state__nonempty_chr1(target@store_path, default = NULL)
        if (
            !is.null(bp) &&
                identical(basename(dirname(bp)), "batches")
        ) {
            add_dir(dirname(dirname(bp)))
        }
    }
    for (ctx in contexts) {
        add_dir(ctx$reanalysis_store)
        add_dir(ctx$subset_store)
        add_dir(ctx$store_path)
        if (!is.null(ctx$store_path)) {
            add_dir(reanalysis_store__infer_batch_root(ctx$store_path))
        }
    }
    if (!n_buf) {
        return(character())
    }
    collapse::funique(buf[seq_len(n_buf)], sort = FALSE)
}
# }}}

# Parse EPW LOCATION header from a file path on disk without reading hourly
# rows. Returns NULL when the file is absent or unreadable.
# repro_future__read_epw_header {{{
repro_future__read_epw_header <- function(path) {
    p <- state__nonempty_chr1(path, default = NULL)
    if (is.null(p) || !file.exists(p)) {
        return(NULL)
    }
    line <- tryCatch(
        readLines(p, n = 1L, warn = FALSE),
        error = function(e) character()
    )
    if (!length(line) || !nzchar(line[[1L]])) {
        return(NULL)
    }
    tryCatch(epw_file_location(line[[1L]]), error = function(e) NULL)
}
# }}}

# Resolve one site record + baseline EPW record from site metadata, epw_source
# rows, and optional local EPW header inspection.
# repro_future__build_site_and_baseline {{{
repro_future__build_site_and_baseline <- function(
    site_id,
    label = NULL,
    lon = NULL,
    lat = NULL,
    metadata = NULL,
    epw_path = NULL,
    epw_sha256 = NULL,
    file_size = NULL,
    base_dir = NULL
) {
    sid <- state__nonempty_chr1(site_id, default = "site")
    epw_path_chr <- state__nonempty_chr1(epw_path, default = NULL)
    hdr <- repro_future__read_epw_header(epw_path_chr)

    sha <- repro__sha256_or_null(epw_sha256)
    if (is.null(sha) && !is.null(epw_path_chr) && file.exists(epw_path_chr)) {
        sha <- tryCatch(repro__sha256_file(epw_path_chr), error = function(e) {
            NULL
        })
    }

    fsize <- repro__int_or_null(file_size, lower = 0L)
    if (is.null(fsize) && !is.null(epw_path_chr) && file.exists(epw_path_chr)) {
        fsize <- repro__int_or_null(
            file.info(epw_path_chr, extra_cols = FALSE)$size,
            lower = 0L
        )
    }

    lon_val <- state__coalesce(
        repro__num_or_null(lon),
        if (is.list(hdr)) repro__num_or_null(hdr$longitude) else NULL
    )
    lat_val <- state__coalesce(
        repro__num_or_null(lat),
        if (is.list(hdr)) repro__num_or_null(hdr$latitude) else NULL
    )
    tz_val <- if (is.list(hdr)) {
        repro__num_or_null(hdr$time_zone)
    } else {
        NULL
    }
    elev_val <- if (is.list(hdr)) {
        repro__num_or_null(hdr$elevation)
    } else {
        NULL
    }
    city_val <- if (is.list(hdr)) {
        state__nonempty_chr1(hdr$city, default = NULL)
    } else {
        NULL
    }
    state_val <- if (is.list(hdr)) {
        state__nonempty_chr1(hdr$state_province, default = NULL)
    } else {
        NULL
    }
    country_val <- if (is.list(hdr)) {
        state__nonempty_chr1(hdr$country, default = NULL)
    } else {
        NULL
    }
    wmo_val <- if (is.list(hdr)) {
        state__nonempty_chr1(hdr$wmo_number, default = NULL)
    } else {
        NULL
    }
    elev_src <- if (!is.null(elev_val)) "epw" else NULL
    hint <- repro__rel_path_hint(epw_path_chr, base_dir = base_dir)
    meta_obj <- if (
        is.list(metadata) && length(metadata) && !is.null(names(metadata))
    ) {
        repro_future__json_clean(metadata)
    } else {
        NULL
    }

    spec_site <- list(
        id = sid,
        label = state__nonempty_chr1(label, default = NULL),
        lon = lon_val,
        lat = lat_val,
        timezone = tz_val,
        elevation = elev_val,
        elevation_source = elev_src,
        city = city_val,
        state = state_val,
        country = country_val,
        wmo_number = wmo_val,
        epw_hint = hint,
        epw_sha256 = sha,
        metadata = meta_obj
    )

    lock_baseline <- if (!is.null(sha)) {
        list(
            site_id = sid,
            label = state__nonempty_chr1(label, default = NULL),
            city = city_val,
            state = state_val,
            country = country_val,
            lon = lon_val,
            lat = lat_val,
            timezone = tz_val,
            elevation = elev_val,
            wmo_number = wmo_val,
            file_size = state__coalesce(fsize, 0L),
            sha256 = sha,
            path_hint = hint
        )
    } else {
        NULL
    }

    list(site = spec_site, baseline = lock_baseline)
}
# }}}

# Normalize a transform specification (WeatherTransformSpec or persisted list)
# into spec.schema.json#/$defs/transform_item.
# repro_future__transform_to_spec {{{
repro_future__transform_to_spec <- function(tr) {
    if (is.null(tr)) {
        return(NULL)
    }
    if (S7::S7_inherits(tr, WeatherTransformSpec)) {
        tr <- transform__spec_value(tr)
    }
    if (!is.list(tr)) {
        return(NULL)
    }
    method <- state__nonempty_chr1(
        state__coalesce(tr$method, state__coalesce(tr$recipe, tr$name)),
        default = NULL
    )
    if (is.null(method)) {
        return(NULL)
    }
    scale <- state__nonempty_chr1(tr$scale, default = NULL)
    if (!is.null(scale) && !scale %in% c("monthly", "daily", "hourly")) {
        scale <- NULL
    }
    opts <- repro_future__json_clean(tr$options)
    if (is.list(opts) && !is.null(names(opts)) && length(opts)) {
        if ("climate_aggregate" %in% names(opts)) {
            opts$climate_aggregate <- repro_future__normalize_climate_aggregate(
                tr$options$climate_aggregate
            )
        }
        if (!length(opts)) {
            opts <- NULL
        }
    } else {
        opts <- NULL
    }
    list(
        scale = scale,
        method = method,
        reconstruction = state__nonempty_chr1(
            tr$reconstruction,
            default = NULL
        ),
        profile = state__nonempty_chr1(tr$profile, default = NULL),
        name = state__nonempty_chr1(
            state__coalesce(tr$name, tr$recipe),
            default = NULL
        ),
        options = opts
    )
}
# }}}

# Normalize a ShiftClimateSpec or persisted climate/request spec into
# spec.schema.json#/$defs/cmip6_source.
# repro_future__cmip6_source_to_spec {{{
repro_future__cmip6_source_to_spec <- function(
    climate = NULL,
    request = NULL,
    fallback_files = NULL,
    acquisition = NULL
) {
    if (S7::S7_inherits(climate, ShiftCmip6Spec)) {
        climate <- shift_persist__climate_spec_value(climate)
    }
    if (S7::S7_inherits(request, ShiftRequest)) {
        request <- shift_persist__request_spec_value(request)
    }

    model_val <- NULL
    if (is.list(climate)) {
        if (!is.null(climate$model) && length(climate$model)) {
            if (is.numeric(climate$model) && length(climate$model) == 1L) {
                model_val <- repro__int_or_null(
                    climate$model,
                    lower = 1L
                )
            } else {
                model_val <- repro__str_array_or_null(
                    climate$model,
                    sort = TRUE
                )
            }
        } else if (!is.null(climate$n_models)) {
            model_val <- repro__int_or_null(climate$n_models, lower = 1L)
        }
    }
    if (is.null(model_val) && is.list(request) && !is.null(request$model)) {
        model_val <- repro__str_array_or_null(request$model, sort = TRUE)
    }
    if (
        is.null(model_val) &&
            is.data.frame(fallback_files) &&
            nrow(fallback_files) &&
            "source_id" %in% names(fallback_files)
    ) {
        model_val <- repro__str_array_or_null(
            fallback_files$source_id,
            sort = TRUE
        )
    }

    scenarios <- state__coalesce(
        if (is.list(climate)) {
            repro__str_array_or_null(climate$scenarios, sort = TRUE)
        } else {
            NULL
        },
        if (is.list(request)) {
            repro__str_array_or_null(request$scenarios, sort = TRUE)
        } else {
            NULL
        }
    )
    if (
        is.null(scenarios) &&
            is.data.frame(fallback_files) &&
            nrow(fallback_files) &&
            "experiment_id" %in% names(fallback_files)
    ) {
        scenarios <- repro__str_array_or_null(
            fallback_files$experiment_id,
            sort = TRUE
        )
    }

    member <- state__coalesce(
        if (is.list(climate)) {
            repro__str_array_or_null(climate$member, sort = TRUE)
        } else {
            NULL
        },
        if (is.list(request)) {
            repro__str_array_or_null(request$member, sort = TRUE)
        } else {
            NULL
        }
    )
    if (
        is.null(member) &&
            is.data.frame(fallback_files) &&
            nrow(fallback_files) &&
            "variant_label" %in% names(fallback_files)
    ) {
        member <- repro__str_array_or_null(
            fallback_files$variant_label,
            sort = TRUE
        )
    }

    grid_raw <- state__coalesce(
        if (is.list(climate)) climate$grid else NULL,
        if (is.list(request)) request$filters$grid_label else NULL
    )
    grid_vals <- repro__str_array_or_null(grid_raw, sort = TRUE)
    grid <- if (is.null(grid_vals)) {
        NULL
    } else if (length(grid_vals) == 1L) {
        grid_vals[[1L]]
    } else {
        grid_vals
    }

    variables <- state__coalesce(
        if (is.list(request)) {
            repro__str_array_or_null(request$variables, sort = TRUE)
        } else {
            NULL
        },
        if (
            is.data.frame(fallback_files) &&
                nrow(fallback_files) &&
                "variable_id" %in% names(fallback_files)
        ) {
            repro__str_array_or_null(
                fallback_files$variable_id,
                sort = TRUE
            )
        } else {
            NULL
        }
    )

    freq <- state__coalesce(
        if (is.list(climate)) {
            repro__str_or_array_or_map(climate$frequency)
        } else {
            NULL
        },
        if (is.list(request)) {
            repro__str_or_array_or_map(request$frequency)
        } else {
            NULL
        }
    )
    if (
        is.null(freq) &&
            is.data.frame(fallback_files) &&
            nrow(fallback_files) &&
            "frequency" %in% names(fallback_files)
    ) {
        freq <- repro__str_or_array_or_map(fallback_files$frequency)
    }

    tbl <- state__coalesce(
        if (is.list(climate)) {
            repro__str_or_array_or_map(climate$table)
        } else {
            NULL
        },
        if (is.list(request)) {
            repro__str_or_array_or_map(request$filters$table_id)
        } else {
            NULL
        }
    )
    if (
        is.null(tbl) &&
            is.data.frame(fallback_files) &&
            nrow(fallback_files) &&
            "table_id" %in% names(fallback_files)
    ) {
        tbl <- repro__str_or_array_or_map(fallback_files$table_id)
    }

    activity <- state__coalesce(
        if (is.list(climate)) {
            state__nonempty_chr1(climate$activity, default = NULL)
        } else {
            NULL
        },
        if (is.list(request)) {
            state__nonempty_chr1(request$filters$activity_id, default = NULL)
        } else {
            NULL
        }
    )

    common <- if (is.list(climate) && "common" %in% names(climate)) {
        repro__bool_or_null(climate$common)
    } else {
        NULL
    }

    index_nodes <- state__coalesce(
        if (is.list(climate)) {
            repro__str_array_or_null(climate$index_nodes)
        } else {
            NULL
        },
        if (is.list(request)) {
            repro__str_array_or_null(request$options$index_node)
        } else {
            NULL
        }
    )

    dn_raw <- state__coalesce(
        if (is.list(climate)) climate$data_node else NULL,
        if (is.list(request)) request$filters$data_node else NULL
    )
    dn_vals <- repro__str_array_or_null(dn_raw)
    data_node <- if (is.null(dn_vals)) {
        NULL
    } else if (length(dn_vals) == 1L) {
        dn_vals[[1L]]
    } else {
        dn_vals
    }

    acq <- state__nonempty_chr1(acquisition, default = NULL)
    if (
        !is.null(acq) && !acq %in% c("auto", "opendap", "http", "subset_blocks")
    ) {
        acq <- NULL
    }

    raw_filters <- state__coalesce(
        if (is.list(climate)) climate$filters else NULL,
        if (is.list(request)) request$filters else NULL
    )
    filters <- if (
        is.list(raw_filters) &&
            length(raw_filters) &&
            !is.null(names(raw_filters))
    ) {
        repro_future__json_clean(raw_filters)
    } else {
        NULL
    }

    list(
        provider = "cmip6",
        model = model_val,
        scenarios = scenarios,
        member = member,
        grid = grid,
        variables = variables,
        frequency = freq,
        table = tbl,
        activity = activity,
        common = common,
        index_nodes = index_nodes,
        data_node = data_node,
        acquisition = acq,
        filters = filters
    )
}
# }}}

# Normalize a model_historical reference specification into
# spec.schema.json#/$defs/reference_spec.
# repro_future__reference_to_spec {{{
repro_future__reference_to_spec <- function(ref) {
    if (is.null(ref)) {
        return(NULL)
    }
    if (
        S7::S7_inherits(ref, ShiftReferenceSpec) ||
            S7::S7_inherits(ref, ShiftClimate)
    ) {
        ref <- shift_persist__reference_spec_value(
            ref,
            role = "model_historical"
        )
    }
    if (!is.list(ref) || !length(ref)) {
        return(NULL)
    }
    mode <- state__nonempty_chr1(ref$mode, default = NULL)
    if (is.null(mode) || !mode %in% c("historical", "plan")) {
        mode <- if (!is.null(ref$plan_id) && length(ref$plan_id)) {
            "plan"
        } else {
            "historical"
        }
    }
    filters <- if (
        is.list(ref$filters) &&
            length(ref$filters) &&
            !is.null(names(ref$filters))
    ) {
        repro_future__json_clean(ref$filters)
    } else {
        NULL
    }
    options <- if (
        is.list(ref$options) &&
            length(ref$options) &&
            !is.null(names(ref$options))
    ) {
        repro_future__json_clean(ref$options)
    } else {
        NULL
    }
    list(
        mode = mode,
        periods = repro__periods_to_spec(ref$periods),
        plan_id = repro__str_array_or_null(ref$plan_id),
        experiment = state__nonempty_chr1(ref$experiment, default = NULL),
        activity = state__nonempty_chr1(ref$activity, default = NULL),
        match = repro__str_array_or_null(ref$match),
        filters = filters,
        options = options
    )
}
# }}}

# Normalize an observed_reference / calibration specification into
# spec.schema.json#/$defs/calibration_spec (and optional sources$reanalysis).
# repro_future__calibration_to_spec {{{
repro_future__calibration_to_spec <- function(cal) {
    if (is.null(cal)) {
        return(list(calibration = NULL, reanalysis_source = NULL))
    }
    if (S7::S7_inherits(cal, ShiftReanalysisSpec)) {
        cal <- reanalysis__spec_value(cal)
    } else if (
        S7::S7_inherits(cal, ShiftReferenceSpec) ||
            S7::S7_inherits(cal, ShiftClimate)
    ) {
        cal <- shift_persist__reference_spec_value(
            cal,
            role = "observed_reference"
        )
    }
    if (!is.list(cal) || !length(cal)) {
        return(list(calibration = NULL, reanalysis_source = NULL))
    }

    mode <- state__nonempty_chr1(cal$mode, default = NULL)
    if (is.null(mode) || !mode %in% c("plan", "reanalysis")) {
        mode <- if (!is.null(cal$dataset)) "reanalysis" else "plan"
    }
    dataset <- tolower(state__nonempty_chr1(cal$dataset, default = ""))
    if (!dataset %in% c("era5", "era6")) {
        dataset <- NULL
    }
    product <- tolower(state__nonempty_chr1(cal$product, default = ""))
    product <- gsub("-", "_", product, fixed = TRUE)
    if (!product %in% c("single_levels", "land")) {
        product <- NULL
    }
    access <- tolower(state__nonempty_chr1(cal$access, default = ""))
    if (!access %in% c("auto", "arco", "cds", "local_netcdf", "local_bundle")) {
        access <- NULL
    }
    years_val <- if (is.character(cal$years) && length(cal$years) == 1L) {
        state__nonempty_chr1(cal$years, default = NULL)
    } else {
        yrs <- product_id__canonical_years(cal$years)
        if (!is.null(yrs)) repro__json_array(as.integer(yrs)) else NULL
    }
    opts <- if (
        is.list(cal$options) &&
            length(cal$options) &&
            !is.null(names(cal$options))
    ) {
        repro_future__json_clean(cal$options)
    } else {
        NULL
    }

    cal_spec <- list(
        mode = mode,
        periods = repro__periods_to_spec(cal$periods),
        plan_id = repro__str_array_or_null(cal$plan_id),
        dataset = dataset,
        years = years_val,
        product = product,
        variables = repro__str_array_or_null(cal$variables),
        frequency = repro__str_or_array_or_map(cal$frequency),
        access = access,
        options = opts
    )

    reanalysis_src <- if (identical(mode, "reanalysis") && !is.null(dataset)) {
        list(
            dataset = dataset,
            product = product,
            variables = cal_spec$variables,
            frequency = cal_spec$frequency,
            access = access,
            dataset_id = state__nonempty_chr1(cal$dataset_id, default = NULL),
            options = opts
        )
    } else {
        NULL
    }

    list(calibration = cal_spec, reanalysis_source = reanalysis_src)
}
# }}}

# Normalize a ShiftAggregateSpec or plain aggregate specification into
# spec.schema.json#/$defs/aggregate_spec.
# repro_future__aggregate_to_spec {{{
repro_future__aggregate_to_spec <- function(agg) {
    if (is.null(agg)) {
        return(NULL)
    }
    if (is.character(agg) && length(agg) == 1L) {
        method <- tolower(trimws(agg))
        if (!method %in% EPW_AGG__METHODS) {
            return(NULL)
        }
        return(list(
            method = method,
            id = NULL,
            selection_mode = NULL,
            weights = NULL,
            boundary_smoothing_hours = NULL,
            years = NULL,
            options = NULL
        ))
    }
    if (S7::S7_inherits(agg, EpwAggregateSpec)) {
        w <- agg@weights
        w_obj <- if (is.numeric(w) && length(w) && !is.null(names(w))) {
            out <- as.list(as.numeric(unname(w)))
            names(out) <- names(w)
            out
        } else {
            NULL
        }
        opts <- if (
            is.list(agg@options) &&
                length(agg@options) &&
                !is.null(names(agg@options))
        ) {
            repro_future__json_clean(agg@options)
        } else {
            NULL
        }
        return(list(
            method = agg@method,
            id = state__nonempty_chr1(agg@id, default = NULL),
            selection_mode = NULL,
            weights = w_obj,
            boundary_smoothing_hours = repro__int_or_null(
                agg@boundary_smoothing_hours,
                lower = 0L
            ),
            years = NULL,
            options = opts
        ))
    }
    if (is.list(agg) && !is.null(agg$method)) {
        method <- tolower(state__nonempty_chr1(agg$method, default = ""))
        if (!method %in% EPW_AGG__METHODS) {
            return(NULL)
        }
        w <- agg$weights
        w_obj <- if (is.list(w) && length(w) && !is.null(names(w))) {
            lapply(w, as.numeric)
        } else if (is.numeric(w) && length(w) && !is.null(names(w))) {
            out <- as.list(as.numeric(unname(w)))
            names(out) <- names(w)
            out
        } else {
            NULL
        }
        yrs <- product_id__canonical_years(agg$years)
        opts <- if (
            is.list(agg$options) &&
                length(agg$options) &&
                !is.null(names(agg$options))
        ) {
            repro_future__json_clean(agg$options)
        } else {
            NULL
        }
        return(list(
            method = method,
            id = state__nonempty_chr1(agg$id, default = NULL),
            selection_mode = state__nonempty_chr1(
                agg$selection_mode,
                default = NULL
            ),
            weights = w_obj,
            boundary_smoothing_hours = repro__int_or_null(
                agg$boundary_smoothing_hours,
                lower = 0L
            ),
            years = if (!is.null(yrs)) {
                repro__json_array(as.integer(yrs))
            } else {
                NULL
            },
            options = opts
        ))
    }
    NULL
}
# }}}

# Extract science- and layout-affecting control fields only (excluding runtime
# switches like resume/overwrite/refresh/dry_run/background/write_lock).
# repro_future__control_to_spec {{{
repro_future__control_to_spec <- function(
    control = NULL,
    climate_aggregate = NULL
) {
    if (is.null(control) && is.null(climate_aggregate)) {
        return(NULL)
    }
    if (S7::S7_inherits(control, ShiftControl)) {
        control <- list(
            strict = control@strict,
            allow_partial = control@allow_partial,
            extraction_method = control@extraction_method,
            output_layout = control@output_layout,
            download = control@download
        )
    }
    if (!is.list(control)) {
        control <- list()
    }
    ext_method <- state__nonempty_chr1(
        control$extraction_method,
        default = NULL
    )
    if (
        !is.null(ext_method) &&
            !ext_method %in% c("nearest", "idw", "bilinear", "mean")
    ) {
        ext_method <- NULL
    }
    layout <- state__nonempty_chr1(control$output_layout, default = NULL)
    if (!is.null(layout) && !layout %in% c("nested", "flat")) {
        layout <- NULL
    }
    dl <- state__nonempty_chr1(control$download, default = NULL)
    if (!is.null(dl) && !dl %in% c("auto", "always", "never")) {
        dl <- NULL
    }
    ca <- if (
        is.list(climate_aggregate) &&
            length(climate_aggregate) &&
            !is.null(names(climate_aggregate))
    ) {
        repro_future__json_clean(climate_aggregate)
    } else {
        NULL
    }
    list(
        strict = repro__bool_or_null(control$strict),
        allow_partial = repro__bool_or_null(control$allow_partial),
        extraction_method = ext_method,
        output_layout = layout,
        download = dl,
        climate_aggregate = ca,
        leap_day = NULL,
        start_day = NULL,
        precipitation = NULL,
        elevation_source = NULL
    )
}
# }}}

# Extract persisted run spec + morph step spec + store context for a single
# Collect unit metadata across a batch while sharing one read-only DuckDB
# connection per unique store root (typically a single root manifest.duckdb).
# repro_future__collect_contexts {{{
repro_future__collect_contexts <- function(units, store = NULL) {
    conn_cache <- new.env(parent = emptyenv())
    on.exit(
        for (key in ls(conn_cache, all.names = TRUE)) {
            entry <- conn_cache[[key]]
            if (!is.null(entry$conn)) {
                try(ddb_disconnect(entry$conn), silent = TRUE)
            }
        },
        add = TRUE
    )
    lapply(
        units,
        repro_future__collect_unit_context,
        store = store,
        conn_cache = conn_cache
    )
}
# }}}

# Collect manifest metadata, run specifications, and artifact rows for one
# ShiftRun, ShiftPlan, or ShiftOutputs target.
# repro_future__collect_unit_context {{{
repro_future__collect_unit_context <- function(
    unit,
    store = NULL,
    conn_cache = NULL
) {
    ctx <- list(
        kind = NULL,
        store_path = NULL,
        subset_store = NULL,
        reanalysis_store = NULL,
        run_id = NULL,
        run_row = NULL,
        run_spec = list(),
        morph_step_spec = list(),
        cases = data.table::data.table(),
        morph_ids = character(),
        plan_ids = character(),
        reference_plan_ids = character(),
        epw_sources = data.table::data.table(),
        morph_plans = data.table::data.table(),
        climate_summaries = data.table::data.table(),
        observed_links = data.table::data.table(),
        extraction_plans = data.table::data.table(),
        extraction_results = data.table::data.table(),
        grid_sources = data.table::data.table(),
        file_catalog = data.table::data.table(),
        artifacts = data.table::data.table(),
        epw_outputs = data.table::data.table(),
        export_dir = NULL,
        environment_json = NULL,
        plan_obj = NULL
    )

    if (S7::S7_inherits(unit, ShiftPlan)) {
        ctx$kind <- "plan"
        ctx$store_path <- unit@store_path
        ctx$subset_store <- state__nonempty_chr1(
            unit@meta$subset_store,
            default = NULL
        )
        ctx$reanalysis_store <- state__nonempty_chr1(
            unit@meta$reanalysis_store,
            default = NULL
        )
        ctx$plan_obj <- unit
        ctx$run_spec <- shift_persist__plan_spec(unit)
        ctx$export_dir <- state__nonempty_chr1(
            unit@meta$epw$export_dir,
            default = NULL
        )
        return(ctx)
    }

    if (S7::S7_inherits(unit, ShiftRun)) {
        ctx$kind <- "run"
        ctx$store_path <- state__coalesce(unit@store_path, store)
        ctx$subset_store <- state__nonempty_chr1(
            unit@meta$subset_store,
            default = NULL
        )
        ctx$reanalysis_store <- state__nonempty_chr1(
            unit@meta$reanalysis_store,
            default = NULL
        )
        ctx$run_id <- state__nonempty_chr1(unit@ids$run_id, default = NULL)
        if (is.data.frame(unit@meta$run) && nrow(unit@meta$run)) {
            ctx$run_row <- shift_run_store__normalize_run_rows(unit@meta$run[
                1L
            ])
        }
        if (is.data.frame(unit@meta$cases)) {
            ctx$cases <- shift_run_store__normalize_case_rows(
                unit@meta$cases
            )
        }
        if (
            !is.null(unit@meta$plan) &&
                S7::S7_inherits(unit@meta$plan, ShiftPlan)
        ) {
            ctx$plan_obj <- unit@meta$plan
            ctx$subset_store <- state__coalesce(
                ctx$subset_store,
                state__nonempty_chr1(
                    unit@meta$plan@meta$subset_store,
                    default = NULL
                )
            )
            ctx$reanalysis_store <- state__coalesce(
                ctx$reanalysis_store,
                state__nonempty_chr1(
                    unit@meta$plan@meta$reanalysis_store,
                    default = NULL
                )
            )
        }
        ctx$morph_ids <- state__chr_nonempty(unit@ids$morph_id)
    } else if (S7::S7_inherits(unit, ShiftOutputs)) {
        ctx$kind <- "outputs"
        ctx$store_path <- state__coalesce(unit@store_path, store)
        ctx$run_id <- state__nonempty_chr1(unit@ids$run_id, default = NULL)
        ctx$morph_ids <- state__chr_nonempty(unit@ids$morph_id)
        ctx$export_dir <- state__nonempty_chr1(
            unit@meta$export_dir,
            default = NULL
        )
        if (
            !is.null(unit@meta$morphed) &&
                S7::S7_inherits(unit@meta$morphed, ShiftMorphed) &&
                !is.null(unit@meta$morphed@meta$climate) &&
                S7::S7_inherits(unit@meta$morphed@meta$climate, ShiftClimate)
        ) {
            cl_meta <- unit@meta$morphed@meta$climate@meta
            ctx$subset_store <- state__nonempty_chr1(
                cl_meta$reused_from_subset_store,
                default = NULL
            )
            ctx$reanalysis_store <- state__nonempty_chr1(
                cl_meta$reanalysis_store,
                default = NULL
            )
        }
    }

    conn <- NULL
    tables <- character()
    manifest_path <- if (!is.null(ctx$store_path)) {
        file.path(ctx$store_path, "manifest.duckdb")
    } else {
        NULL
    }
    if (!is.null(manifest_path) && file.exists(manifest_path)) {
        if (!is.null(conn_cache)) {
            key <- store_normalize_path(manifest_path)
            entry <- conn_cache[[key]]
            if (is.null(entry)) {
                c_new <- tryCatch(
                    ddb_connect(manifest_path, read_only = TRUE),
                    error = function(e) NULL
                )
                t_new <- if (!is.null(c_new)) {
                    tryCatch(ddb_list_tables(c_new), error = function(e) {
                        character()
                    })
                } else {
                    character()
                }
                entry <- list(conn = c_new, tables = t_new)
                conn_cache[[key]] <- entry
            }
            conn <- entry$conn
            tables <- entry$tables
        } else {
            conn <- tryCatch(
                ddb_connect(manifest_path, read_only = TRUE),
                error = function(e) NULL
            )
            if (!is.null(conn)) {
                on.exit(try(ddb_disconnect(conn), silent = TRUE), add = TRUE)
                tables <- tryCatch(ddb_list_tables(conn), error = function(e) {
                    character()
                })
            }
        }
    }

    read_in_safe <- function(table, col, vals) {
        if (is.null(conn) || !table %in% tables || !length(vals)) {
            return(data.table::data.table())
        }
        tryCatch(
            store_catalog__read_in(conn, table, col, vals),
            error = function(e) data.table::data.table()
        )
    }

    # Load shift_run row if not already in memory.
    if (is.null(ctx$run_row) && !is.null(conn) && !is.null(ctx$run_id)) {
        sr <- shift_run_store__normalize_run_rows(
            read_in_safe("shift_run", "run_id", ctx$run_id)
        )
        if (nrow(sr)) {
            ctx$run_row <- sr[1L]
        }
    }
    if (!is.null(ctx$run_row) && nrow(ctx$run_row)) {
        ctx$run_spec <- shift_run_store__decode_json(
            ctx$run_row$spec_json[[1L]],
            default = list(),
            simplify = FALSE
        )
        ctx$environment_json <- state__nonempty_chr1(
            ctx$run_row$environment_json[[1L]],
            default = NULL
        )
        ctx$export_dir <- state__coalesce(
            ctx$export_dir,
            state__nonempty_chr1(ctx$run_row$output_dir[[1L]], default = NULL)
        )
        ctx$morph_ids <- unique(c(
            ctx$morph_ids,
            state__chr_nonempty(ctx$run_row$morph_id[[1L]])
        ))
        ctx$plan_ids <- unique(c(
            ctx$plan_ids,
            state__chr_nonempty(shift_run_store__decode_json(
                ctx$run_row$plan_ids_json[[1L]],
                default = character()
            ))
        ))
        ctx$reference_plan_ids <- unique(c(
            ctx$reference_plan_ids,
            state__chr_nonempty(shift_run_store__decode_json(
                ctx$run_row$reference_plan_ids_json[[1L]],
                default = character()
            ))
        ))
    }

    if (!is.null(conn) && !is.null(ctx$run_id)) {
        if (!nrow(ctx$cases)) {
            ctx$cases <- shift_run_store__normalize_case_rows(
                read_in_safe("shift_run_case", "run_id", ctx$run_id)
            )
        }
        steps <- read_in_safe("shift_run_step", "run_id", ctx$run_id)
        if (nrow(steps)) {
            if ("ordinal" %in% names(steps)) {
                data.table::setorderv(steps, "ordinal")
            }
            morph_steps <- steps[steps[["task"]] == "morph"]
            if (nrow(morph_steps)) {
                ctx$morph_step_spec <- shift_run_store__decode_json(
                    morph_steps$spec_json[[nrow(morph_steps)]],
                    default = list(),
                    simplify = FALSE
                )
            }
            n_steps <- nrow(steps)
            step_morph <- vector("list", n_steps)
            step_plan <- vector("list", n_steps)
            for (k in seq_len(n_steps)) {
                out_ref <- shift_run_store__decode_json(
                    steps$output_stage_json[[k]],
                    default = NULL,
                    simplify = FALSE
                )
                if (is.list(out_ref) && is.list(out_ref$ids)) {
                    step_morph[[k]] <- state__chr_nonempty(out_ref$ids$morph_id)
                    step_plan[[k]] <- state__chr_nonempty(out_ref$ids$plan_id)
                }
            }
            ctx$morph_ids <- unique(c(
                ctx$morph_ids,
                unlist(step_morph, use.names = FALSE)
            ))
            ctx$plan_ids <- unique(c(
                ctx$plan_ids,
                unlist(step_plan, use.names = FALSE)
            ))
        }
    }

    # For ShiftOutputs without morph_ids in shift_run, check output table directly.
    if (
        !length(ctx$morph_ids) &&
            S7::S7_inherits(unit, ShiftOutputs) &&
            is.data.frame(unit@meta$outputs) &&
            "morph_id" %in% names(unit@meta$outputs)
    ) {
        ctx$morph_ids <- unique(state__chr_nonempty(unit@meta$outputs$morph_id))
    }

    if (is.null(conn)) {
        return(ctx)
    }

    if (length(ctx$morph_ids)) {
        ctx$morph_plans <- read_in_safe(
            "epw_morph_plan",
            "morph_id",
            ctx$morph_ids
        )
        ctx$epw_outputs <- read_in_safe(
            "epw_output",
            "morph_id",
            ctx$morph_ids
        )
        ctx$observed_links <- read_in_safe(
            "epw_morph_observed_reference",
            "morph_id",
            ctx$morph_ids
        )
    }

    if (nrow(ctx$morph_plans)) {
        epw_ids <- unique(state__chr_nonempty(ctx$morph_plans$epw_id))
        if (length(epw_ids)) {
            ctx$epw_sources <- read_in_safe("epw_source", "epw_id", epw_ids)
        }
        summary_ids <- unique(state__chr_nonempty(c(
            ctx$morph_plans$summary_id,
            ctx$morph_plans$reference_summary_id,
            if (nrow(ctx$observed_links)) {
                ctx$observed_links$observed_summary_id
            } else {
                character()
            }
        )))
        if (length(summary_ids)) {
            ctx$climate_summaries <- read_in_safe(
                "epw_climate_summary",
                "summary_id",
                summary_ids
            )
            sp_links <- read_in_safe(
                "epw_climate_summary_plan",
                "summary_id",
                summary_ids
            )
            ctx$plan_ids <- unique(c(
                ctx$plan_ids,
                if (nrow(sp_links)) {
                    state__chr_nonempty(sp_links$plan_id)
                } else {
                    character()
                },
                if (nrow(ctx$climate_summaries)) {
                    state__chr_nonempty(ctx$climate_summaries$plan_id)
                } else {
                    character()
                }
            ))
        }
    }

    all_plan_ids <- unique(state__chr_nonempty(c(
        ctx$plan_ids,
        ctx$reference_plan_ids
    )))
    if (length(all_plan_ids)) {
        ctx$extraction_plans <- read_in_safe(
            "extraction_plan",
            "plan_id",
            all_plan_ids
        )
        ctx$extraction_results <- read_in_safe(
            "extraction_result",
            "plan_id",
            all_plan_ids
        )
        ctx$grid_sources <- read_in_safe(
            "extraction_grid_source",
            "plan_id",
            all_plan_ids
        )
    }

    file_keys <- if (nrow(ctx$extraction_plans)) {
        unique(state__chr_nonempty(ctx$extraction_plans$file_key))
    } else {
        character()
    }
    if (length(file_keys)) {
        ctx$file_catalog <- read_in_safe("file_catalog", "file_key", file_keys)
    }

    art_ids <- unique(state__chr_nonempty(c(
        if (nrow(ctx$extraction_results)) {
            ctx$extraction_results$artifact_id
        } else {
            character()
        },
        if (nrow(ctx$epw_outputs)) ctx$epw_outputs$artifact_id else character(),
        if (nrow(ctx$epw_sources)) ctx$epw_sources$artifact_id else character()
    )))
    if (length(art_ids)) {
        ctx$artifacts <- read_in_safe("artifact", "artifact_id", art_ids)
    }

    ctx
}
# }}}

# Build a Spec for a future_epw ShiftBatch, ShiftRun, ShiftPlan, ShiftOutputs,
# or persisted run/batch ID.
# repro_future__build_spec {{{
repro_future__build_spec <- function(
    x,
    store = NULL,
    external_references = NULL
) {
    target <- repro_future__resolve_input(x, store = store)

    is_batch <- S7::S7_inherits(target, ShiftBatch)
    units <- if (is_batch) {
        unname(target@meta$children)
    } else {
        list(target)
    }
    contexts <- repro_future__collect_contexts(units, store = store)

    # 1. Sites (deduplicated by site_id, sorted deterministically)
    site_map <- list()
    for (ctx in contexts) {
        sp <- ctx$run_spec
        if (is.list(sp$site) && !is.null(sp$site$id)) {
            sid <- state__nonempty_chr1(sp$site$id, default = "site")
            if (is.null(site_map[[sid]])) {
                epw_p <- state__coalesce(
                    state__nonempty_chr1(sp$site$epw, default = NULL),
                    state__nonempty_chr1(sp$site$identity$path, default = NULL)
                )
                epw_sha <- state__nonempty_chr1(
                    sp$site$identity$checksum,
                    default = NULL
                )
                if (is.null(epw_sha) && nrow(ctx$epw_sources)) {
                    epw_sha <- state__nonempty_chr1(
                        ctx$epw_sources$checksum[[1L]],
                        default = NULL
                    )
                    if (is.null(epw_p)) {
                        epw_p <- state__nonempty_chr1(
                            ctx$epw_sources$path[[1L]],
                            default = NULL
                        )
                    }
                }
                site_map[[sid]] <- repro_future__build_site_and_baseline(
                    site_id = sid,
                    label = sp$site$label,
                    lon = sp$site$lon,
                    lat = sp$site$lat,
                    metadata = sp$site$metadata,
                    epw_path = epw_p,
                    epw_sha256 = epw_sha
                )$site
            }
        } else if (nrow(ctx$epw_sources)) {
            for (r in seq_len(nrow(ctx$epw_sources))) {
                src <- ctx$epw_sources[r]
                sid <- state__nonempty_chr1(src$site_id[[1L]], default = NULL)
                if (is.null(sid) && nrow(ctx$extraction_plans)) {
                    sid <- state__nonempty_chr1(
                        ctx$extraction_plans$site_id[[1L]],
                        default = NULL
                    )
                }
                sid <- state__coalesce(sid, "site")
                if (is.null(site_map[[sid]])) {
                    lon_v <- if (nrow(ctx$extraction_plans)) {
                        ctx$extraction_plans$lon[[1L]]
                    } else {
                        NULL
                    }
                    lat_v <- if (nrow(ctx$extraction_plans)) {
                        ctx$extraction_plans$lat[[1L]]
                    } else {
                        NULL
                    }
                    site_map[[sid]] <- repro_future__build_site_and_baseline(
                        site_id = sid,
                        label = src$label[[1L]],
                        lon = lon_v,
                        lat = lat_v,
                        epw_path = src$path[[1L]],
                        epw_sha256 = src$checksum[[1L]]
                    )$site
                }
            }
        }
    }
    if (!length(site_map)) {
        site_map[["site"]] <- repro_future__build_site_and_baseline("site")$site
    }
    site_ids <- names(site_map)[order(names(site_map), method = "radix")]
    sites_arr <- repro__json_array(site_map[site_ids])

    # 2. Sources (cmip6 + optional reanalysis)
    all_fc <- data.table::rbindlist(
        Filter(
            function(d) is.data.frame(d) && nrow(d) > 0L,
            lapply(contexts, `[[`, "file_catalog")
        ),
        use.names = TRUE,
        fill = TRUE
    )
    if (nrow(all_fc)) {
        all_fc <- all_fc[!repro_future__is_reanalysis_file_row(all_fc)]
    }
    batch_climate <- if (is_batch) target@meta$climate else NULL
    first_spec <- contexts[[1L]]$run_spec
    acq_mode <- if (
        is_batch && isTRUE(target@meta$discovery$from_subset_store)
    ) {
        "subset_blocks"
    } else {
        NULL
    }
    cmip6_src <- repro_future__cmip6_source_to_spec(
        climate = state__coalesce(batch_climate, first_spec$climate),
        request = first_spec$request,
        fallback_files = all_fc,
        acquisition = acq_mode
    )

    # 3. Periods
    periods_val <- NULL
    if (is_batch && !is.null(target@meta$periods)) {
        periods_val <- repro__periods_to_spec(target@meta$periods)
    }
    if (is.null(periods_val) && !is.null(first_spec$periods)) {
        periods_val <- repro__periods_to_spec(first_spec$periods)
    }
    if (is.null(periods_val)) {
        all_cs <- data.table::rbindlist(
            Filter(
                function(d) is.data.frame(d) && nrow(d) > 0L,
                lapply(contexts, `[[`, "climate_summaries")
            ),
            use.names = TRUE,
            fill = TRUE
        )
        if (nrow(all_cs) && all(c("period", "years_json") %in% names(all_cs))) {
            p_names <- unique(state__chr_nonempty(all_cs$period))
            p_map <- stats::setNames(vector("list", length(p_names)), p_names)
            keep_p <- logical(length(p_names))
            for (i in seq_along(p_names)) {
                pn <- p_names[[i]]
                yrs <- product_id__canonical_years(
                    all_cs[all_cs[["period"]] == pn][["years_json"]]
                )
                if (!is.null(yrs)) {
                    p_map[[i]] <- yrs
                    keep_p[[i]] <- TRUE
                }
            }
            periods_val <- repro__periods_to_spec(p_map[keep_p])
        }
    }
    if (is.null(periods_val) && nrow(all_fc)) {
        all_ep <- data.table::rbindlist(
            Filter(
                function(d) is.data.frame(d) && nrow(d) > 0L,
                lapply(contexts, `[[`, "extraction_plans")
            ),
            use.names = TRUE,
            fill = TRUE
        )
        if (nrow(all_ep)) {
            yrs <- unique(c(
                as.integer(format(all_ep$time_start, "%Y", tz = "UTC")),
                as.integer(format(all_ep$time_stop, "%Y", tz = "UTC"))
            ))
            yrs <- sort(collapse::na_rm(yrs))
            if (length(yrs)) {
                periods_val <- repro__json_array(as.integer(yrs))
            }
        }
    }

    # 4. Transforms (deduplicated by canonical JSON)
    max_tr <- sum(vapply(
        contexts,
        function(ctx) max(1L, nrow(ctx$morph_plans)),
        integer(1L)
    ))
    tr_buf <- vector("list", max_tr)
    tr_keys <- character(max_tr)
    n_tr <- 0L
    add_transform <- function(tr_item) {
        if (is.null(tr_item)) {
            return(invisible(NULL))
        }
        k <- repro__canonical_sha256(tr_item)
        if (!n_tr || !(k %in% tr_keys[seq_len(n_tr)])) {
            n_tr <<- n_tr + 1L
            tr_keys[[n_tr]] <<- k
            tr_buf[[n_tr]] <<- tr_item
        }
        invisible(NULL)
    }
    for (ctx in contexts) {
        if (!is.null(ctx$run_spec$transform)) {
            add_transform(repro_future__transform_to_spec(
                ctx$run_spec$transform
            ))
        } else if (!is.null(ctx$morph_step_spec$transform)) {
            add_transform(repro_future__transform_to_spec(
                ctx$morph_step_spec$transform
            ))
        } else if (nrow(ctx$morph_plans)) {
            for (r in seq_len(nrow(ctx$morph_plans))) {
                rec <- shift_run_store__decode_json(
                    ctx$morph_plans$recipe_json[[r]],
                    default = NULL,
                    simplify = FALSE
                )
                if (is.list(rec)) {
                    ident <- product_id__resolve_transform_identity(rec)
                    add_transform(repro_future__transform_to_spec(list(
                        scale = ident$scale,
                        method = state__coalesce(ident$method, rec$name),
                        reconstruction = ident$reconstruction,
                        profile = rec$profile,
                        name = rec$name,
                        options = rec$options
                    )))
                }
            }
        }
    }
    tr_list <- if (n_tr > 0L) tr_buf[seq_len(n_tr)] else list()
    if (!length(tr_list)) {
        cli::cli_abort(
            "Could not determine transform specification for {.fn shift_spec}."
        )
    }

    # 5. Reference & calibration
    ref_raw <- NULL
    cal_raw <- NULL
    for (ctx in contexts) {
        if (is.null(ref_raw)) {
            ref_raw <- state__coalesce(
                ctx$run_spec$reference,
                ctx$morph_step_spec$reference
            )
        }
        if (is.null(cal_raw)) {
            cal_raw <- state__coalesce(
                ctx$run_spec$observed_reference,
                ctx$morph_step_spec$observed_reference
            )
        }
    }
    ref_spec <- repro_future__reference_to_spec(ref_raw)
    cal_res <- repro_future__calibration_to_spec(cal_raw)

    # 6. Aggregate
    agg_raw <- if (is_batch) target@meta$aggregate_spec else NULL
    agg_spec <- repro_future__aggregate_to_spec(agg_raw)

    # 7. Control (science/layout only, including extracted climate_aggregate)
    ctrl_raw <- first_spec$control
    if (is.null(ctrl_raw) && !is.null(contexts[[1L]]$plan_obj)) {
        ctrl_raw <- contexts[[1L]]$plan_obj@meta$control
    }
    if (is.null(ctrl_raw)) {
        ext_m <- if (nrow(contexts[[1L]]$extraction_plans)) {
            state__nonempty_chr1(
                contexts[[1L]]$extraction_plans$method[[1L]],
                default = NULL
            )
        } else {
            NULL
        }
        strict_v <- if (nrow(contexts[[1L]]$morph_plans)) {
            repro__bool_or_null(contexts[[1L]]$morph_plans$strict[[1L]])
        } else {
            NULL
        }
        if (!is.null(ext_m) || !is.null(strict_v)) {
            ctrl_raw <- list(strict = strict_v, extraction_method = ext_m)
        }
    }
    ca_entries <- lapply(tr_list, function(tr) {
        list(
            label = state__coalesce(tr$name, tr$method),
            climate_aggregate = if (is.list(tr$options)) {
                tr$options$climate_aggregate
            } else {
                NULL
            }
        )
    })
    climate_agg <- repro_future__collect_climate_aggregate(
        ca_entries,
        fallback = if (is.list(ctrl_raw)) ctrl_raw$climate_aggregate else NULL
    )
    ctrl_spec <- repro_future__control_to_spec(
        ctrl_raw,
        climate_aggregate = climate_agg
    )

    sources_obj <- list(
        cmip6 = cmip6_src,
        reanalysis = cal_res$reanalysis_source
    )

    list(
        `$schema` = REPRO_SPEC_SCHEMA_URI,
        schema_version = REPRO_SCHEMA_VERSION,
        pipeline = "future_epw",
        sites = sites_arr,
        sources = sources_obj,
        periods = periods_val,
        transforms = repro__json_array(tr_list),
        reference = ref_spec,
        calibration = cal_res$calibration,
        aggregate = agg_spec,
        control = ctrl_spec,
        external_references = external_references
    )
}
# }}}

# Resolve materialized subset_blocks `file_catalog` rows back to their
# authoritative `subset_sources` identity (`source_key`, `acquisition_method`)
# and collect `subset_candidates`, `subset_blocks`, and
# `subset_verified_replicas` from the owning root/child subset store.
# repro_future__enrich_subset_blocks {{{
repro_future__enrich_subset_blocks <- function(
    fc_all,
    contexts,
    store = NULL,
    target = NULL
) {
    empty_res <- list(
        fc = fc_all,
        subset_candidates = NULL,
        subset_blocks = NULL,
        subset_verified = NULL
    )
    if (!nrow(fc_all)) {
        return(empty_res)
    }

    n_fc <- nrow(fc_all)
    fkeys <- as.character(fc_all$file_key)
    is_subset_row <- startsWith(fkeys, "subset:")
    if (!any(is_subset_row)) {
        return(empty_res)
    }

    cand_stores <- repro_future__candidate_root_stores(
        contexts,
        store = store,
        target = target
    )
    if (!length(cand_stores)) {
        return(empty_res)
    }

    fc_out <- data.table::copy(fc_all)
    sk_vec <- if ("source_key" %in% names(fc_out)) {
        as.character(fc_out$source_key)
    } else {
        rep(NA_character_, n_fc)
    }
    acq_vec <- if ("acquisition_method" %in% names(fc_out)) {
        as.character(fc_out$acquisition_method)
    } else {
        rep(NA_character_, n_fc)
    }

    cand_parts <- vector("list", length(cand_stores))
    block_parts <- vector("list", length(cand_stores))
    ver_parts <- vector("list", length(cand_stores))
    n_cand_parts <- 0L
    n_block_parts <- 0L
    n_ver_parts <- 0L

    subset_idx <- which(is_subset_row)

    for (sp in cand_stores) {
        db_p <- file.path(sp, "manifest.duckdb")
        if (!file.exists(db_p)) {
            next
        }
        store_data <- local({
            sub_con <- tryCatch(
                ddb_connect(db_p, read_only = TRUE),
                error = function(e) NULL
            )
            if (is.null(sub_con)) {
                return(NULL)
            }
            on.exit(try(ddb_disconnect(sub_con), silent = TRUE), add = TRUE)
            tbls <- tryCatch(
                ddb_list_tables(sub_con),
                error = function(e) character()
            )
            if (!"subset_sources" %in% tbls) {
                return(NULL)
            }
            sources_dt <- data.table::as.data.table(
                ddb_read_table(sub_con, "subset_sources")
            )
            if (!nrow(sources_dt)) {
                return(NULL)
            }

            matched_sks <- character(length(subset_idx))
            n_matched <- 0L
            for (pos in seq_along(subset_idx)) {
                i <- subset_idx[[pos]]
                if (!is.na(sk_vec[[i]]) && nzchar(sk_vec[[i]])) {
                    next
                }
                fk <- fkeys[[i]]
                qid <- if ("query_id" %in% names(fc_out)) {
                    state__nonempty_chr1(fc_out$query_id[[i]], default = NULL)
                } else {
                    NULL
                }
                mid <- if ("master_id" %in% names(fc_out)) {
                    state__nonempty_chr1(fc_out$master_id[[i]], default = NULL)
                } else {
                    NULL
                }
                tid <- if ("tracking_id" %in% names(fc_out)) {
                    state__nonempty_chr1(
                        fc_out$tracking_id[[i]],
                        default = NULL
                    )
                } else {
                    NULL
                }
                fnm <- if ("filename" %in% names(fc_out)) {
                    state__nonempty_chr1(fc_out$filename[[i]], default = NULL)
                } else {
                    NULL
                }
                ver <- if ("version" %in% names(fc_out)) {
                    state__nonempty_chr1(fc_out$version[[i]], default = NULL)
                } else {
                    NULL
                }

                # Narrow candidate source rows before hashing.
                cand_src <- sources_dt
                for (col in c("variable_id", "experiment_id", "source_id")) {
                    if (col %in% names(fc_out) && col %in% names(cand_src)) {
                        cv <- state__nonempty_chr1(
                            fc_out[[col]][[i]],
                            default = NULL
                        )
                        if (!is.null(cv)) {
                            sub_c <- cand_src[
                                as.character(cand_src[[col]]) == cv
                            ]
                            if (nrow(sub_c)) {
                                cand_src <- sub_c
                            }
                        }
                    }
                }

                hit_row <- NULL
                # 1. Exact bijection: file_key == paste0("subset:", substr(state__hash(query_id, source_key), 1, 16))
                if (
                    startsWith(fk, "subset:") &&
                        !is.null(qid) &&
                        nrow(cand_src)
                ) {
                    for (s in seq_len(nrow(cand_src))) {
                        sk_cand <- state__nonempty_chr1(
                            cand_src$source_key[[s]],
                            default = NULL
                        )
                        if (is.null(sk_cand)) {
                            next
                        }
                        expected_fk <- paste0(
                            "subset:",
                            substr(state__hash(qid, sk_cand), 1L, 16L)
                        )
                        if (identical(expected_fk, fk)) {
                            hit_row <- cand_src[s]
                            break
                        }
                    }
                }
                # 2. Direct source_key match
                if (is.null(hit_row) && "source_key" %in% names(cand_src)) {
                    m <- which(as.character(cand_src$source_key) == fk)
                    if (length(m)) {
                        hit_row <- cand_src[m[[1L]]]
                    }
                }
                # 3. logical_id + filename (+ version) match
                if (
                    is.null(hit_row) &&
                        !is.null(mid) &&
                        "logical_id" %in% names(cand_src)
                ) {
                    m_idx <- as.character(cand_src$logical_id) == mid
                    if (!is.null(fnm) && "filename" %in% names(cand_src)) {
                        m_idx <- m_idx &
                            (as.character(cand_src$filename) == fnm)
                    }
                    if (!is.null(ver) && "version" %in% names(cand_src)) {
                        m_idx <- m_idx & (as.character(cand_src$version) == ver)
                    }
                    m <- which(m_idx)
                    if (length(m)) {
                        hit_row <- cand_src[m[[1L]]]
                    }
                }
                # 4. tracking_id match
                if (
                    is.null(hit_row) &&
                        !is.null(tid) &&
                        "tracking_id" %in% names(cand_src)
                ) {
                    m <- which(as.character(cand_src$tracking_id) == tid)
                    if (length(m)) {
                        hit_row <- cand_src[m[[1L]]]
                    }
                }

                if (!is.null(hit_row)) {
                    sk_val <- state__nonempty_chr1(
                        hit_row$source_key[[1L]],
                        default = NULL
                    )
                    if (!is.null(sk_val)) {
                        sk_vec[[i]] <<- sk_val
                        n_matched <- n_matched + 1L
                        matched_sks[[n_matched]] <- sk_val
                        if ("acquisition_method" %in% names(hit_row)) {
                            acq_vec[[i]] <<- state__nonempty_chr1(
                                hit_row$acquisition_method[[1L]],
                                default = NA_character_
                            )
                        }
                        for (fill_col in c(
                            "tracking_id",
                            "dataset_id",
                            "instance_id",
                            "version",
                            "filename"
                        )) {
                            if (
                                fill_col %in%
                                    names(fc_out) &&
                                    fill_col %in% names(hit_row) &&
                                    is.null(state__nonempty_chr1(
                                        fc_out[[fill_col]][[i]],
                                        default = NULL
                                    ))
                            ) {
                                fv <- state__nonempty_chr1(
                                    hit_row[[fill_col]][[1L]],
                                    default = NULL
                                )
                                if (!is.null(fv)) {
                                    data.table::set(
                                        fc_out,
                                        i = i,
                                        j = fill_col,
                                        value = fv
                                    )
                                }
                            }
                        }
                    }
                }
            }

            if (!n_matched) {
                return(NULL)
            }
            sk_uniq <- collapse::funique(
                matched_sks[seq_len(n_matched)],
                sort = FALSE
            )
            read_sub <- function(tbl) {
                if (!tbl %in% tbls) {
                    return(data.table::data.table())
                }
                tryCatch(
                    store_catalog__read_in(sub_con, tbl, "source_key", sk_uniq),
                    error = function(e) data.table::data.table()
                )
            }
            list(
                candidates = read_sub("subset_candidates"),
                blocks = read_sub("subset_blocks"),
                verified = read_sub("subset_verified_replicas"),
                content = read_sub("subset_content")
            )
        })

        if (is.null(store_data)) {
            next
        }
        if (nrow(store_data$candidates)) {
            n_cand_parts <- n_cand_parts + 1L
            cand_parts[[n_cand_parts]] <- store_data$candidates
        }
        if (nrow(store_data$blocks)) {
            n_block_parts <- n_block_parts + 1L
            block_parts[[n_block_parts]] <- store_data$blocks
        }
        if (nrow(store_data$verified)) {
            n_ver_parts <- n_ver_parts + 1L
            ver_parts[[n_ver_parts]] <- store_data$verified
        }
        if (nrow(store_data$content)) {
            cnt_dt <- store_data$content
            for (i in subset_idx) {
                sk_i <- sk_vec[[i]]
                if (is.na(sk_i) || !nzchar(sk_i)) {
                    next
                }
                ch <- cnt_dt[as.character(cnt_dt$source_key) == sk_i]
                if (!nrow(ch)) {
                    next
                }
                if (
                    "checksum" %in%
                        names(fc_out) &&
                        is.null(state__nonempty_chr1(
                            fc_out$checksum[[i]],
                            default = NULL
                        ))
                ) {
                    cv <- state__nonempty_chr1(
                        ch$checksum[[1L]],
                        default = NULL
                    )
                    if (!is.null(cv)) {
                        data.table::set(
                            fc_out,
                            i = i,
                            j = "checksum",
                            value = cv
                        )
                    }
                }
                if (
                    "checksum_type" %in%
                        names(fc_out) &&
                        is.null(state__nonempty_chr1(
                            fc_out$checksum_type[[i]],
                            default = NULL
                        ))
                ) {
                    ct <- state__nonempty_chr1(
                        ch$checksum_type[[1L]],
                        default = NULL
                    )
                    if (!is.null(ct)) {
                        data.table::set(
                            fc_out,
                            i = i,
                            j = "checksum_type",
                            value = ct
                        )
                    }
                }
                if (
                    "size" %in%
                        names(fc_out) &&
                        is.null(repro__int_or_null(
                            fc_out$size[[i]],
                            lower = 0L
                        ))
                ) {
                    sz <- suppressWarnings(as.numeric(ch$size[[1L]]))
                    if (is.finite(sz) && sz >= 0) {
                        data.table::set(fc_out, i = i, j = "size", value = sz)
                    }
                }
            }
        }
    }

    data.table::set(fc_out, j = "source_key", value = sk_vec)
    data.table::set(fc_out, j = "acquisition_method", value = acq_vec)

    sub_verified <- if (n_ver_parts > 0L) {
        data.table::rbindlist(
            ver_parts[seq_len(n_ver_parts)],
            use.names = TRUE,
            fill = TRUE
        )
    } else {
        NULL
    }
    if (!is.null(sub_verified) && nrow(sub_verified)) {
        for (i in subset_idx) {
            sk_i <- sk_vec[[i]]
            if (is.na(sk_i) || !nzchar(sk_i)) {
                next
            }
            vh <- sub_verified[as.character(sub_verified$source_key) == sk_i]
            if (!nrow(vh)) {
                next
            }
            if (
                "tracking_id" %in%
                    names(fc_out) &&
                    "tracking_id" %in% names(vh) &&
                    is.null(state__nonempty_chr1(
                        fc_out$tracking_id[[i]],
                        default = NULL
                    ))
            ) {
                tv <- state__nonempty_chr1(vh$tracking_id[[1L]], default = NULL)
                if (!is.null(tv)) {
                    data.table::set(
                        fc_out,
                        i = i,
                        j = "tracking_id",
                        value = tv
                    )
                }
            }
            if (
                "checksum" %in%
                    names(fc_out) &&
                    "checksum" %in% names(vh) &&
                    is.null(state__nonempty_chr1(
                        fc_out$checksum[[i]],
                        default = NULL
                    ))
            ) {
                cv <- state__nonempty_chr1(vh$checksum[[1L]], default = NULL)
                if (!is.null(cv)) {
                    data.table::set(fc_out, i = i, j = "checksum", value = cv)
                }
            }
        }
    }

    list(
        fc = fc_out,
        subset_candidates = if (n_cand_parts > 0L) {
            data.table::rbindlist(
                cand_parts[seq_len(n_cand_parts)],
                use.names = TRUE,
                fill = TRUE
            )
        } else {
            NULL
        },
        subset_blocks = if (n_block_parts > 0L) {
            data.table::rbindlist(
                block_parts[seq_len(n_block_parts)],
                use.names = TRUE,
                fill = TRUE
            )
        } else {
            NULL
        },
        subset_verified = sub_verified
    )
}
# }}}

# Build lock.schema.json#/$defs/cmip6_files_array from collected file_catalog,
# extraction_plan calendars, extraction artifact source_lineage records, and
# shared repro__build_cmip6_replicas() (covering both esg_file and OPeNDAP
# subset_blocks replicas). Reanalysis rows (ERA5 calibration) are excluded.
# repro_future__build_cmip6_files {{{
repro_future__build_cmip6_files <- function(
    contexts,
    store = NULL,
    target = NULL
) {
    fc_parts <- vector("list", length(contexts))
    n_fc_parts <- 0L
    for (ctx in contexts) {
        if (is.data.frame(ctx$file_catalog) && nrow(ctx$file_catalog) > 0L) {
            dt_i <- data.table::copy(data.table::as.data.table(
                ctx$file_catalog
            ))
            sp_i <- state__nonempty_chr1(
                ctx$store_path,
                default = NA_character_
            )
            data.table::set(
                dt_i,
                j = ".__store_path",
                value = rep(sp_i, nrow(dt_i))
            )
            n_fc_parts <- n_fc_parts + 1L
            fc_parts[[n_fc_parts]] <- dt_i
        }
    }
    if (!n_fc_parts) {
        return(list())
    }
    fc_all <- data.table::rbindlist(
        fc_parts[seq_len(n_fc_parts)],
        use.names = TRUE,
        fill = TRUE
    )
    # Never let ERA5 / reanalysis calibration rows leak into inputs$cmip6_files.
    fc_all <- fc_all[!repro_future__is_reanalysis_file_row(fc_all)]
    if (!nrow(fc_all)) {
        return(list())
    }
    fc_all <- unique(fc_all, by = "file_key")
    data.table::setorderv(fc_all, "file_key")

    ep_all <- data.table::rbindlist(
        Filter(
            function(d) is.data.frame(d) && nrow(d) > 0L,
            lapply(contexts, `[[`, "extraction_plans")
        ),
        use.names = TRUE,
        fill = TRUE
    )

    art_all <- data.table::rbindlist(
        Filter(
            function(d) is.data.frame(d) && nrow(d) > 0L,
            lapply(contexts, `[[`, "artifacts")
        ),
        use.names = TRUE,
        fill = TRUE
    )

    # Index observed source_lineage by file_key from extract artifacts.
    lineage_by_file <- repro__extract_lineage_map(art_all)

    # Index native calendar by file_key from extraction_plan.
    cal_by_file <- list()
    if (nrow(ep_all) && all(c("file_key", "calendar") %in% names(ep_all))) {
        for (i in seq_len(nrow(ep_all))) {
            fk <- state__nonempty_chr1(ep_all$file_key[[i]], default = NULL)
            cv <- state__nonempty_chr1(ep_all$calendar[[i]], default = NULL)
            if (!is.null(fk) && !is.null(cv) && is.null(cal_by_file[[fk]])) {
                cal_by_file[[fk]] <- cv
            }
        }
    }

    # Resolve subset_blocks OPeNDAP replica provenance when materialized from
    # a shared or local subset_blocks store.
    sub_info <- repro_future__enrich_subset_blocks(
        fc_all,
        contexts = contexts,
        store = store,
        target = target
    )
    fc_all <- sub_info$fc

    # Build canonical access_candidates and used_replica via shared
    # repro__build_cmip6_replicas() grouped by owning store connection.
    n_files <- nrow(fc_all)
    store_keys <- as.character(fc_all[[".__store_path"]])
    store_keys[is.na(store_keys)] <- ""
    uniq_stores <- collapse::funique(store_keys, sort = FALSE)
    replica_map <- stats::setNames(
        vector("list", n_files),
        as.character(fc_all$file_key)
    )

    for (sp in uniq_stores) {
        idx <- which(store_keys == sp)
        sub_fc <- fc_all[idx]
        data.table::set(sub_fc, j = ".__store_path", value = NULL)
        sub_res <- local({
            con <- NULL
            if (nzchar(sp)) {
                db_p <- file.path(sp, "manifest.duckdb")
                if (file.exists(db_p)) {
                    con <- tryCatch(
                        ddb_connect(db_p, read_only = TRUE),
                        error = function(e) NULL
                    )
                }
            }
            if (!is.null(con)) {
                on.exit(try(ddb_disconnect(con), silent = TRUE), add = TRUE)
            }
            repro__build_cmip6_replicas(
                con = con,
                file_rows = sub_fc,
                lineage_map = lineage_by_file,
                subset_candidates_dt = sub_info$subset_candidates,
                subset_blocks_dt = sub_info$subset_blocks,
                subset_verified_dt = sub_info$subset_verified
            )
        })
        for (nm in names(sub_res)) {
            replica_map[[nm]] <- sub_res[[nm]]
        }
    }

    out <- vector("list", n_files)
    for (i in seq_len(n_files)) {
        row <- fc_all[i]
        fk <- state__nonempty_chr1(row$file_key[[1L]], default = NULL)
        rep_i <- replica_map[[fk]]
        t_start <- state__coalesce(
            repro__iso_utc(row$actual_time_start[[1L]]),
            repro__iso_utc(row$datetime_start[[1L]])
        )
        t_end <- state__coalesce(
            repro__iso_utc(row$actual_time_end[[1L]]),
            repro__iso_utc(row$datetime_end[[1L]])
        )

        out[[i]] <- list(
            file_key = fk,
            dataset_id = state__nonempty_chr1(
                row$dataset_id[[1L]],
                default = NULL
            ),
            instance_id = state__nonempty_chr1(
                row$instance_id[[1L]],
                default = NULL
            ),
            master_id = state__nonempty_chr1(
                row$master_id[[1L]],
                default = NULL
            ),
            version = state__nonempty_chr1(row$version[[1L]], default = NULL),
            filename = state__nonempty_chr1(row$filename[[1L]], default = NULL),
            tracking_id = state__nonempty_chr1(
                row$tracking_id[[1L]],
                default = NULL
            ),
            checksum = state__nonempty_chr1(row$checksum[[1L]], default = NULL),
            checksum_type = state__nonempty_chr1(
                row$checksum_type[[1L]],
                default = NULL
            ),
            size = repro__int_or_null(row$size[[1L]], lower = 0L),
            variable_id = state__nonempty_chr1(
                row$variable_id[[1L]],
                default = "unknown"
            ),
            table_id = state__nonempty_chr1(row$table_id[[1L]], default = NULL),
            frequency = state__nonempty_chr1(
                row$frequency[[1L]],
                default = NULL
            ),
            source_id = state__nonempty_chr1(
                row$source_id[[1L]],
                default = NULL
            ),
            experiment_id = state__nonempty_chr1(
                row$experiment_id[[1L]],
                default = NULL
            ),
            variant_label = state__nonempty_chr1(
                row$variant_label[[1L]],
                default = NULL
            ),
            grid_label = state__nonempty_chr1(
                row$grid_label[[1L]],
                default = NULL
            ),
            time_start = t_start,
            time_end = t_end,
            native_calendar = cal_by_file[[fk]],
            access_candidates = if (is.list(rep_i)) {
                rep_i$access_candidates
            } else {
                list()
            },
            used_replica = if (is.list(rep_i)) rep_i$used_replica else NULL
        )
    }
    repro__json_array(out)
}
# }}}

# Build lock.schema.json#/$defs/spatial_neighborhoods_array from
# extraction_plan + extraction_grid_source.
# repro_future__build_spatial_neighborhoods {{{
repro_future__build_spatial_neighborhoods <- function(contexts) {
    ep_all <- data.table::rbindlist(
        Filter(
            function(d) is.data.frame(d) && nrow(d) > 0L,
            lapply(contexts, `[[`, "extraction_plans")
        ),
        use.names = TRUE,
        fill = TRUE
    )
    if (!nrow(ep_all)) {
        return(list())
    }
    gs_all <- data.table::rbindlist(
        Filter(
            function(d) is.data.frame(d) && nrow(d) > 0L,
            lapply(contexts, `[[`, "grid_sources")
        ),
        use.names = TRUE,
        fill = TRUE
    )
    er_all <- data.table::rbindlist(
        Filter(
            function(d) is.data.frame(d) && nrow(d) > 0L,
            lapply(contexts, `[[`, "extraction_results")
        ),
        use.names = TRUE,
        fill = TRUE
    )
    fc_all <- data.table::rbindlist(
        Filter(
            function(d) is.data.frame(d) && nrow(d) > 0L,
            lapply(contexts, `[[`, "file_catalog")
        ),
        use.names = TRUE,
        fill = TRUE
    )

    reanalysis_fkeys <- if (nrow(fc_all)) {
        re_flag <- repro_future__is_reanalysis_file_row(fc_all)
        if (any(re_flag) && "file_key" %in% names(fc_all)) {
            unique(state__chr_nonempty(fc_all$file_key[re_flag]))
        } else {
            character()
        }
    } else {
        character()
    }
    if (length(reanalysis_fkeys) && "file_key" %in% names(ep_all)) {
        ep_all <- ep_all[!as.character(ep_all$file_key) %in% reanalysis_fkeys]
    }
    if (!nrow(ep_all)) {
        return(list())
    }
    if (nrow(fc_all)) {
        fc_all <- fc_all[!repro_future__is_reanalysis_file_row(fc_all)]
    }

    ep_all <- unique(ep_all, by = "plan_id")
    data.table::setorderv(
        ep_all,
        c("site_id", "variable_id", "file_key", "plan_id")
    )

    n_ep <- nrow(ep_all)
    out_buf <- vector("list", n_ep)
    seen <- character(n_ep)
    n_out <- 0L

    for (i in seq_len(n_ep)) {
        p <- ep_all[i]
        pid <- p$plan_id[[1L]]
        sid <- state__nonempty_chr1(p$site_id[[1L]], default = "site")
        vid <- state__nonempty_chr1(p$variable_id[[1L]], default = "unknown")
        fk <- state__nonempty_chr1(p$file_key[[1L]], default = NULL)
        ext_m <- tolower(state__nonempty_chr1(
            p$method[[1L]],
            default = "nearest"
        ))
        if (!ext_m %in% c("nearest", "idw", "bilinear", "mean")) {
            ext_m <- "nearest"
        }
        tlon <- repro__num_or_null(p$lon[[1L]])
        tlat <- repro__num_or_null(p$lat[[1L]])
        if (is.null(tlon) || is.null(tlat)) {
            next
        }
        cal_val <- if ("calendar" %in% names(p)) {
            state__nonempty_chr1(p$calendar[[1L]], default = NULL)
        } else {
            NULL
        }

        # Derive a canonical source_key (source_id|grid_label when available,
        # else file_key) so multiple time chunks of the same model grid dedup.
        skey <- fk
        if (nrow(fc_all) && !is.null(fk)) {
            fhit <- fc_all[fc_all[["file_key"]] == fk]
            if (nrow(fhit)) {
                src_id <- state__nonempty_chr1(
                    fhit$source_id[[1L]],
                    default = NULL
                )
                gl <- state__nonempty_chr1(
                    fhit$grid_label[[1L]],
                    default = NULL
                )
                if (!is.null(src_id)) {
                    skey <- if (!is.null(gl)) {
                        paste(src_id, gl, sep = "|")
                    } else {
                        src_id
                    }
                }
            }
        }

        corners <- list()
        if (nrow(gs_all)) {
            sub_gs <- gs_all[gs_all[["plan_id"]] == pid]
            if (nrow(sub_gs)) {
                if ("source_index" %in% names(sub_gs)) {
                    data.table::setorderv(sub_gs, "source_index")
                }
                corners <- lapply(seq_len(nrow(sub_gs)), function(k) {
                    gr <- sub_gs[k]
                    w <- repro__num_or_null(gr$weight[[1L]])
                    if (is.null(w)) {
                        w <- 1 / nrow(sub_gs)
                    }
                    w <- min(1, max(0, w))
                    dist <- repro__num_or_null(gr$grid_dist_km[[1L]])
                    if (!is.null(dist) && dist < 0) {
                        dist <- 0
                    }
                    elev <- if ("grid_elevation_m" %in% names(gr)) {
                        repro__num_or_null(gr$grid_elevation_m[[1L]])
                    } else {
                        NULL
                    }
                    list(
                        role = state__nonempty_chr1(
                            gr$role[[1L]],
                            default = sprintf("corner_%d", k)
                        ),
                        grid_lon = state__coalesce(
                            repro__num_or_null(gr$grid_lon[[1L]]),
                            tlon
                        ),
                        grid_lat = state__coalesce(
                            repro__num_or_null(gr$grid_lat[[1L]]),
                            tlat
                        ),
                        grid_elevation_m = elev,
                        grid_dist_km = dist,
                        weight = w
                    )
                })
            }
        }
        if (!length(corners) && nrow(er_all)) {
            sub_er <- er_all[er_all[["plan_id"]] == pid]
            if (nrow(sub_er)) {
                glon <- state__coalesce(
                    repro__num_or_null(sub_er$lon_actual[[1L]]),
                    tlon
                )
                glat <- state__coalesce(
                    repro__num_or_null(sub_er$lat_actual[[1L]]),
                    tlat
                )
                corners <- list(list(
                    role = "nearest",
                    grid_lon = glon,
                    grid_lat = glat,
                    grid_elevation_m = NULL,
                    grid_dist_km = NULL,
                    weight = 1
                ))
            }
        }
        if (!length(corners)) {
            next
        }

        nb <- list(
            site_id = sid,
            variable_id = vid,
            source_key = skey,
            extraction_method = ext_m,
            target_lon = tlon,
            target_lat = tlat,
            native_calendar = cal_val,
            corners = repro__json_array(corners)
        )
        dedup_key <- repro__canonical_sha256(nb)
        if (!n_out || !(dedup_key %in% seen[seq_len(n_out)])) {
            n_out <- n_out + 1L
            seen[[n_out]] <- dedup_key
            out_buf[[n_out]] <- nb
        }
    }

    out <- if (n_out > 0L) out_buf[seq_len(n_out)] else list()
    repro__json_array(out)
}
# }}}

# Build lock.schema.json#/$defs/resolved_execution_future_epw.
# repro_future__build_resolved_execution {{{
repro_future__build_resolved_execution <- function(
    contexts,
    spec,
    target,
    agg_rows = NULL
) {
    # 1. Expanded transforms from epw_morph_plan.recipe_json + stochastic seeds
    total_mp <- sum(vapply(
        contexts,
        function(ctx) nrow(ctx$morph_plans),
        integer(1L)
    ))
    tr_buf <- vector("list", total_mp)
    tr_keys <- character(total_mp)
    n_tr <- 0L

    for (ctx in contexts) {
        if (nrow(ctx$morph_plans)) {
            for (r in seq_len(nrow(ctx$morph_plans))) {
                mp <- ctx$morph_plans[r]
                mid <- state__nonempty_chr1(mp$morph_id[[1L]], default = NULL)
                rec <- shift_run_store__decode_json(
                    mp$recipe_json[[1L]],
                    default = NULL,
                    simplify = FALSE
                )
                if (!is.list(rec)) {
                    next
                }
                t_name <- state__nonempty_chr1(
                    state__coalesce(rec$name, rec$recipe_spec),
                    default = "unknown"
                )
                t_backend <- state__nonempty_chr1(rec$backend, default = t_name)
                t_profile <- state__nonempty_chr1(rec$profile, default = NULL)
                t_ver <- if (!is.null(rec$recipe_version)) {
                    state__nonempty_chr1(
                        as.character(rec$recipe_version),
                        default = NULL
                    )
                } else {
                    NULL
                }
                t_opts <- if (
                    is.list(rec$options) &&
                        length(rec$options) &&
                        !is.null(names(rec$options))
                ) {
                    cleaned_opts <- repro_future__json_clean(rec$options)
                    if (
                        is.list(cleaned_opts) &&
                            !is.null(names(cleaned_opts)) &&
                            "climate_aggregate" %in% names(cleaned_opts)
                    ) {
                        cleaned_opts$climate_aggregate <- repro_future__normalize_climate_aggregate(
                            rec$options$climate_aggregate
                        )
                    }
                    if (
                        is.list(cleaned_opts) &&
                            !is.null(names(cleaned_opts)) &&
                            length(cleaned_opts)
                    ) {
                        cleaned_opts
                    } else {
                        NULL
                    }
                } else {
                    NULL
                }
                t_methods <- if (
                    is.list(rec$methods) &&
                        length(rec$methods) &&
                        !is.null(names(rec$methods))
                ) {
                    repro_future__json_clean(rec$methods)
                } else {
                    NULL
                }

                # Collect stochastic seeds from epw_output rows for this morph_id.
                seeds <- NULL
                if (
                    !is.null(mid) &&
                        nrow(ctx$epw_outputs) &&
                        "stochastic_seed" %in% names(ctx$epw_outputs)
                ) {
                    sub_o <- ctx$epw_outputs[
                        ctx$epw_outputs[["morph_id"]] == mid
                    ]
                    raw_seeds <- suppressWarnings(as.integer(
                        sub_o$stochastic_seed
                    ))
                    valid_s <- which(!is.na(raw_seeds))
                    if (length(valid_s)) {
                        uniq_s <- collapse::funique(
                            raw_seeds[valid_s],
                            sort = TRUE
                        )
                        seeds <- repro__json_array(as.integer(uniq_s))
                    }
                }
                if (
                    is.null(seeds) && is.list(t_opts) && !is.null(t_opts$seed)
                ) {
                    s_int <- repro__int_or_null(t_opts$seed)
                    if (!is.null(s_int)) {
                        seeds <- repro__json_array(s_int)
                    }
                }

                cfg_hash <- state__hash(
                    "morph_plan_config",
                    mp$recipe_json[[1L]],
                    mp$by_json[[1L]],
                    if (isTRUE(mp$strict[[1L]])) {
                        "strict=true"
                    } else {
                        "strict=false"
                    }
                )

                entry <- list(
                    name = t_name,
                    backend = t_backend,
                    profile = t_profile,
                    recipe_version = t_ver,
                    options = t_opts,
                    methods = t_methods,
                    stochastic_seeds = seeds,
                    config_hash = cfg_hash
                )
                ek <- repro__canonical_sha256(entry)
                if (!n_tr || !(ek %in% tr_keys[seq_len(n_tr)])) {
                    n_tr <- n_tr + 1L
                    tr_keys[[n_tr]] <- ek
                    tr_buf[[n_tr]] <- entry
                }
            }
        }
    }
    tr_out <- if (n_tr > 0L) tr_buf[seq_len(n_tr)] else list()

    # Fallback to spec transforms if no epw_morph_plan rows were found.
    if (!length(tr_out) && length(spec$transforms)) {
        tr_out <- lapply(spec$transforms, function(tr) {
            nm <- state__coalesce(tr$name, tr$method)
            list(
                name = nm,
                backend = nm,
                profile = tr$profile,
                recipe_version = NULL,
                options = tr$options,
                methods = NULL,
                stochastic_seeds = NULL,
                config_hash = NULL
            )
        })
    }

    # 2. Reference & calibration resolved details
    resolved_ref <- if (!is.null(spec$reference)) {
        ref_summary_ids <- unique(state__chr_nonempty(unlist(lapply(
            contexts,
            function(ctx) {
                if (
                    nrow(ctx$morph_plans) &&
                        "reference_summary_id" %in% names(ctx$morph_plans)
                ) {
                    ctx$morph_plans$reference_summary_id
                } else {
                    character()
                }
            }
        ))))
        c(
            spec$reference,
            list(
                summary_ids = if (length(ref_summary_ids)) {
                    repro__json_array(sort(ref_summary_ids))
                } else {
                    NULL
                }
            )
        )
    } else {
        NULL
    }

    resolved_cal <- if (!is.null(spec$calibration)) {
        obs_summary_ids <- unique(state__chr_nonempty(unlist(lapply(
            contexts,
            function(ctx) {
                if (
                    nrow(ctx$observed_links) &&
                        "observed_summary_id" %in% names(ctx$observed_links)
                ) {
                    ctx$observed_links$observed_summary_id
                } else {
                    character()
                }
            }
        ))))
        c(
            spec$calibration,
            list(
                summary_ids = if (length(obs_summary_ids)) {
                    repro__json_array(sort(obs_summary_ids))
                } else {
                    NULL
                }
            )
        )
    } else {
        NULL
    }

    # 3. Climate aggregate (extracted from executed transforms, fallback to Spec)
    exec_ca_entries <- lapply(tr_out, function(tr) {
        list(
            label = state__coalesce(tr$name, tr$backend),
            climate_aggregate = if (is.list(tr$options)) {
                tr$options$climate_aggregate
            } else {
                NULL
            }
        )
    })
    climate_agg <- repro_future__collect_climate_aggregate(
        exec_ca_entries,
        fallback = if (is.list(spec$control)) {
            spec$control$climate_aggregate
        } else {
            NULL
        }
    )

    # 4. Built-in multi-year EPW aggregate resolution (from batch aggregated
    #    manifest + persisted *.receipt.json files)
    resolved_agg <- NULL
    if (is.data.frame(agg_rows) && nrow(agg_rows)) {
        n_agg <- nrow(agg_rows)
        parsed_receipts <- vector("list", n_agg)
        first_rec <- list()
        if ("receipt" %in% names(agg_rows)) {
            for (i in seq_len(n_agg)) {
                rp <- state__nonempty_chr1(
                    agg_rows$receipt[[i]],
                    default = NULL
                )
                if (!is.null(rp) && file.exists(rp)) {
                    rec <- tryCatch(
                        jsonlite::fromJSON(rp, simplifyVector = FALSE),
                        error = function(e) NULL
                    )
                    if (is.list(rec)) {
                        parsed_receipts[[i]] <- rec
                        if (!length(first_rec)) {
                            first_rec <- rec
                        }
                    }
                }
            }
        }
        agg_method <- tolower(state__nonempty_chr1(
            state__coalesce(first_rec$method, agg_rows$method[[1L]]),
            default = "tmy"
        ))
        if (!agg_method %in% EPW_AGG__METHODS) {
            agg_method <- "tmy"
        }

        sel_pids <- character(n_agg)
        sel_recs <- vector("list", n_agg)
        has_sm_col <- "selected_months" %in% names(agg_rows)
        has_sy_col <- "selected_years" %in% names(agg_rows)
        for (i in seq_len(n_agg)) {
            sel_pids[[i]] <- state__nonempty_chr1(
                agg_rows$product_id[[i]],
                default = sprintf("output_%d", i)
            )
            rec_i <- parsed_receipts[[i]]
            if (is.list(rec_i)) {
                sel_recs[[i]] <- rec_i
            } else {
                sel_recs[[i]] <- list(
                    selected_months = if (has_sm_col) {
                        agg_rows$selected_months[[i]]
                    } else {
                        NULL
                    },
                    selected_years = if (has_sy_col) {
                        agg_rows$selected_years[[i]]
                    } else {
                        NULL
                    }
                )
            }
        }
        sel_fmt <- repro__format_aggregate_selection(stats::setNames(
            sel_recs,
            sel_pids
        ))

        w_eff <- if (
            is.list(first_rec$weights) &&
                length(first_rec$weights) &&
                !is.null(names(first_rec$weights))
        ) {
            repro_future__json_clean(first_rec$weights)
        } else {
            NULL
        }
        w_req <- if (
            is.list(first_rec$requested_weights) &&
                length(first_rec$requested_weights) &&
                !is.null(names(first_rec$requested_weights))
        ) {
            repro_future__json_clean(first_rec$requested_weights)
        } else {
            NULL
        }
        agg_opts <- if (
            is.list(first_rec$options) &&
                length(first_rec$options) &&
                !is.null(names(first_rec$options))
        ) {
            repro_future__json_clean(first_rec$options)
        } else if (
            !is.null(spec$aggregate) && is.list(spec$aggregate$options)
        ) {
            spec$aggregate$options
        } else {
            NULL
        }

        resolved_agg <- list(
            method = agg_method,
            id = state__nonempty_chr1(
                state__coalesce(
                    first_rec$id,
                    if (!is.null(spec$aggregate)) spec$aggregate$id else NULL
                ),
                default = NULL
            ),
            fn_hash = state__nonempty_chr1(first_rec$fn_hash, default = NULL),
            selection_mode = state__nonempty_chr1(
                first_rec$selection_mode,
                default = NULL
            ),
            weights = w_eff,
            requested_weights = w_req,
            boundary_smoothing_hours = repro__int_or_null(
                state__coalesce(
                    first_rec$boundary_smoothing_hours,
                    if (!is.null(spec$aggregate)) {
                        spec$aggregate$boundary_smoothing_hours
                    } else {
                        NULL
                    }
                ),
                lower = 0L
            ),
            options = agg_opts,
            selected_years = sel_fmt$selected_years,
            selected_months = sel_fmt$selected_months
        )
    } else if (!is.null(spec$aggregate)) {
        resolved_agg <- list(
            method = spec$aggregate$method,
            id = spec$aggregate$id,
            fn_hash = NULL,
            selection_mode = spec$aggregate$selection_mode,
            weights = spec$aggregate$weights,
            requested_weights = spec$aggregate$weights,
            boundary_smoothing_hours = spec$aggregate$boundary_smoothing_hours,
            options = spec$aggregate$options,
            selected_years = NULL,
            selected_months = NULL
        )
    }

    list(
        transforms = repro__json_array(tr_out),
        reference = resolved_ref,
        calibration = resolved_cal,
        climate_aggregate = climate_agg,
        aggregate = resolved_agg,
        reanalysis_options = NULL
    )
}
# }}}

# Map an output's QA object into lock.schema.json#/$defs/output_item/properties/usability_status.
# repro_future__usability_from_qa {{{
repro_future__usability_from_qa <- function(qa) {
    if (is.null(qa)) {
        return("not_evaluated")
    }
    switch(
        qa$status,
        pass = "usable",
        warn = "usable_with_warnings",
        fail = "unusable",
        "not_evaluated"
    )
}
# }}}

# Convert enriched future EPW output rows (from shift_outputs()) into
# lock.schema.json#/$defs/output_item records.
# repro_future__build_future_outputs {{{
repro_future__build_future_outputs <- function(
    out_dt,
    contexts,
    base_dir = NULL
) {
    if (!is.data.frame(out_dt) || !nrow(out_dt)) {
        return(list())
    }
    out_dt <- data.table::as.data.table(out_dt)

    # Gather run case statuses to distinguish acquisition_status cleanly.
    cases_all <- data.table::rbindlist(
        Filter(
            function(d) is.data.frame(d) && nrow(d) > 0L,
            lapply(contexts, `[[`, "cases")
        ),
        use.names = TRUE,
        fill = TRUE
    )
    case_status_by_id <- list()
    if (nrow(cases_all) && all(c("case_id", "status") %in% names(cases_all))) {
        for (k in seq_len(nrow(cases_all))) {
            cid <- state__nonempty_chr1(cases_all$case_id[[k]], default = NULL)
            st <- tolower(state__nonempty_chr1(
                cases_all$status[[k]],
                default = ""
            ))
            if (!is.null(cid) && nzchar(st)) {
                case_status_by_id[[cid]] <- st
            }
        }
    }

    n_ctx <- length(contexts)
    store_paths <- rep.int(NA_character_, n_ctx)
    morph_keys_list <- vector("list", n_ctx)
    morph_vals_list <- vector("list", n_ctx)
    for (k in seq_len(n_ctx)) {
        ctx <- contexts[[k]]
        sp <- state__nonempty_chr1(ctx$store_path, default = NULL)
        if (!is.null(sp)) {
            store_paths[[k]] <- sp
            mids <- state__chr_nonempty(ctx$morph_ids)
            if (length(mids)) {
                morph_keys_list[[k]] <- mids
                morph_vals_list[[k]] <- rep.int(sp, length(mids))
            }
        }
    }
    morph_keys <- unlist(morph_keys_list, use.names = FALSE)
    morph_vals <- unlist(morph_vals_list, use.names = FALSE)
    unique_stores <- unique(state__chr_nonempty(store_paths))
    default_store_path <- if (length(unique_stores) == 1L) {
        unique_stores[[1L]]
    } else {
        NULL
    }
    n_out <- nrow(out_dt)
    row_stores <- rep.int(
        state__coalesce(default_store_path, NA_character_),
        n_out
    )
    if (length(morph_keys) && "morph_id" %in% names(out_dt)) {
        m_idx <- collapse::fmatch(
            as.character(out_dt[["morph_id"]]),
            morph_keys
        )
        hit <- collapse::whichNA(m_idx, invert = TRUE)
        if (length(hit)) {
            row_stores[hit] <- morph_vals[m_idx[hit]]
        }
    }

    col_val <- function(dt, name, idx) {
        if (name %in% names(dt)) dt[[name]][[idx]] else NULL
    }

    items <- vector("list", n_out)
    keep <- logical(n_out)

    for (i in seq_len(n_out)) {
        pid <- state__nonempty_chr1(
            col_val(out_dt, "product_id", i),
            default = NULL
        )
        if (is.null(pid)) {
            next
        }
        exp_p <- state__nonempty_chr1(
            col_val(out_dt, "export_path", i),
            default = NULL
        )
        int_p <- state__nonempty_chr1(
            col_val(out_dt, "path", i),
            default = NULL
        )
        unit_store <- state__nonempty_chr1(row_stores[[i]], default = NULL)
        resolve_int <- function() {
            if (
                !is.null(int_p) &&
                    !store_is_abs_path(int_p) &&
                    !is.null(unit_store)
            ) {
                store_abs_path(int_p, root = unit_store)
            } else {
                int_p
            }
        }
        eff_p <- if (!is.null(exp_p)) exp_p else resolve_int()

        sha <- repro__sha256_or_null(col_val(out_dt, "sha256", i))
        fsize <- repro__int_or_null(
            col_val(out_dt, "file_size", i),
            lower = 0L
        )
        if (is.null(sha) || is.null(fsize)) {
            disk_p <- if (!is.null(exp_p) && file.exists(exp_p)) {
                exp_p
            } else {
                int_abs_p <- resolve_int()
                if (!is.null(int_abs_p) && file.exists(int_abs_p)) {
                    int_abs_p
                } else {
                    NULL
                }
            }
            if (is.null(sha) && !is.null(disk_p)) {
                sha <- tryCatch(
                    repro__sha256_file(disk_p),
                    error = function(e) NULL
                )
            }
            if (is.null(fsize) && !is.null(disk_p)) {
                fsize <- repro__int_or_null(
                    file.info(disk_p, extra_cols = FALSE)$size,
                    lower = 0L
                )
            }
        }
        if (is.null(sha)) {
            next
        }
        fsize <- state__coalesce(fsize, 0L)

        cid <- state__nonempty_chr1(
            col_val(out_dt, "case_id", i),
            default = NULL
        )
        sid <- state__nonempty_chr1(
            col_val(out_dt, "site_id", i),
            default = "site"
        )
        bsha <- repro__sha256_or_null(col_val(
            out_dt,
            "baseline_epw_sha256",
            i
        ))

        dims <- list(
            source_id = state__nonempty_chr1(
                col_val(out_dt, "source_id", i),
                default = NULL
            ),
            experiment_id = state__nonempty_chr1(
                col_val(out_dt, "experiment_id", i),
                default = NULL
            ),
            variant_label = state__nonempty_chr1(
                col_val(out_dt, "variant_label", i),
                default = NULL
            ),
            grid_label = state__nonempty_chr1(
                col_val(out_dt, "grid_label", i),
                default = NULL
            ),
            period = state__nonempty_chr1(
                col_val(out_dt, "period", i),
                default = NULL
            ),
            method = state__nonempty_chr1(
                col_val(out_dt, "method", i),
                default = NULL
            ),
            scale = state__nonempty_chr1(
                col_val(out_dt, "scale", i),
                default = NULL
            ),
            reconstruction = state__nonempty_chr1(
                col_val(out_dt, "reconstruction", i),
                default = NULL
            ),
            output_type = state__nonempty_chr1(
                col_val(out_dt, "output_type", i),
                default = NULL
            ),
            sequence_id = state__nonempty_chr1(
                col_val(out_dt, "sequence_id", i),
                default = NULL
            ),
            weather_year = repro__int_or_null(col_val(
                out_dt,
                "weather_year",
                i
            )),
            calendar = state__nonempty_chr1(
                col_val(out_dt, "calendar", i),
                default = NULL
            ),
            stochastic_seed = repro__int_or_null(col_val(
                out_dt,
                "stochastic_seed",
                i
            )),
            member_count = repro__int_or_null(
                col_val(out_dt, "member_count", i),
                lower = 1L
            )
        )

        # Acquisition status from case status (distinct from QA usability).
        c_st <- if (!is.null(cid)) case_status_by_id[[cid]] else NULL
        acq_status <- if (identical(c_st, "completed")) {
            "complete"
        } else if (identical(c_st, "partial")) {
            "partial"
        } else if (identical(c_st, "failed")) {
            "failed"
        } else if (
            !is.null(c_st) && c_st %in% c("missing", "planned", "pending")
        ) {
            "incomplete"
        } else {
            "complete"
        }

        qa_status_raw <- state__nonempty_chr1(
            col_val(out_dt, "qa_status", i),
            default = NULL
        )
        rb_raw <- repro__bool_or_null(col_val(
            out_dt,
            "readback_verified",
            i
        ))
        qa_obj <- if (is.null(qa_status_raw) && is.null(rb_raw)) {
            NULL
        } else {
            repro__qa_to_lock(
                qa_status = qa_status_raw,
                readback_verified = state__coalesce(rb_raw, TRUE),
                warning_count = col_val(out_dt, "qa_warning_count", i),
                abnormal_replaced = col_val(out_dt, "qa_abnormal_replaced", i),
                physical_issues = col_val(out_dt, "qa_physical_issues", i),
                qa_json = col_val(out_dt, "qa_json", i)
            )
        }

        items[[i]] <- list(
            product_id = pid,
            pipeline = "future_epw",
            artifact_type = "epw",
            case_id = cid,
            site_id = sid,
            dimensions = dims,
            baseline_epw_sha256 = bsha,
            path_hint = repro__rel_path_hint(
                eff_p,
                base_dir = base_dir,
                fallback_base_dir = if (is.null(exp_p)) unit_store else NULL
            ),
            file_size = fsize,
            sha256 = sha,
            created_at = repro__iso_utc(col_val(out_dt, "created_at", i)),
            acquisition_status = acq_status,
            usability_status = repro_future__usability_from_qa(qa_obj),
            qa = qa_obj
        )
        keep[[i]] <- TRUE
    }

    items[keep]
}
# }}}

# Convert built-in multi-year aggregated EPW rows (from ShiftBatch) into
# lock.schema.json#/$defs/output_item records with pipeline = "aggregate_epw".
# repro_future__build_aggregated_outputs {{{
repro_future__build_aggregated_outputs <- function(
    agg_dt,
    baseline_sha_by_site = list(),
    base_dir = NULL
) {
    if (!is.data.frame(agg_dt) || !nrow(agg_dt)) {
        return(list())
    }
    agg_dt <- data.table::as.data.table(agg_dt)
    col_val <- function(dt, name, idx) {
        if (name %in% names(dt)) dt[[name]][[idx]] else NULL
    }

    items <- vector("list", nrow(agg_dt))
    keep <- logical(nrow(agg_dt))

    for (i in seq_len(nrow(agg_dt))) {
        pid <- state__nonempty_chr1(
            col_val(agg_dt, "product_id", i),
            default = NULL
        )
        if (is.null(pid)) {
            next
        }
        epw_p <- state__nonempty_chr1(col_val(agg_dt, "epw", i), default = NULL)
        sha <- repro__sha256_or_null(col_val(agg_dt, "sha256", i))
        if (is.null(sha) && !is.null(epw_p) && file.exists(epw_p)) {
            sha <- tryCatch(repro__sha256_file(epw_p), error = function(e) NULL)
        }
        if (is.null(sha)) {
            next
        }
        fsize <- repro__int_or_null(
            col_val(agg_dt, "file_size", i),
            lower = 0L
        )
        if (is.null(fsize) && !is.null(epw_p) && file.exists(epw_p)) {
            fsize <- repro__int_or_null(
                file.info(epw_p, extra_cols = FALSE)$size,
                lower = 0L
            )
        }
        fsize <- state__coalesce(fsize, 0L)

        rec <- NULL
        created_at <- NULL
        rp <- state__nonempty_chr1(
            col_val(agg_dt, "receipt", i),
            default = NULL
        )
        if (!is.null(rp) && file.exists(rp)) {
            rec <- tryCatch(
                jsonlite::fromJSON(rp, simplifyVector = FALSE),
                error = function(e) NULL
            )
            if (is.list(rec)) {
                created_at <- repro__iso_utc(rec$created_at)
            }
        }

        rec_site_id <- if (is.list(rec) && is.list(rec$site)) {
            state__nonempty_chr1(rec$site$id, default = NULL)
        } else {
            NULL
        }
        sid <- state__nonempty_chr1(
            state__coalesce(
                state__coalesce(
                    col_val(agg_dt, "site", i),
                    col_val(agg_dt, "site_id", i)
                ),
                rec_site_id
            ),
            default = "site"
        )
        raw_status <- tolower(state__nonempty_chr1(
            col_val(agg_dt, "status", i),
            default = "complete"
        ))
        acq_status <- if (raw_status %in% c("complete", "completed", "ok")) {
            "complete"
        } else if (raw_status %in% c("partial")) {
            "partial"
        } else if (raw_status %in% c("failed", "error")) {
            "failed"
        } else {
            "unknown"
        }

        qa_status_raw <- state__nonempty_chr1(
            col_val(agg_dt, "qa_status", i),
            default = NULL
        )
        rb_raw <- repro__bool_or_null(col_val(
            agg_dt,
            "readback_verified",
            i
        ))
        qa_obj <- if (is.null(qa_status_raw) && is.null(rb_raw)) {
            NULL
        } else {
            repro__qa_to_lock(
                qa_status = qa_status_raw,
                readback_verified = state__coalesce(rb_raw, TRUE),
                warning_count = col_val(agg_dt, "qa_warning_count", i),
                abnormal_replaced = col_val(agg_dt, "qa_abnormal_replaced", i),
                physical_issues = col_val(agg_dt, "qa_physical_issues", i),
                qa_json = col_val(agg_dt, "qa_json", i)
            )
        }

        dims <- list(
            source_id = state__nonempty_chr1(
                col_val(agg_dt, "source_id", i),
                default = NULL
            ),
            experiment_id = state__nonempty_chr1(
                col_val(agg_dt, "experiment_id", i),
                default = NULL
            ),
            variant_label = state__nonempty_chr1(
                col_val(agg_dt, "variant_label", i),
                default = NULL
            ),
            grid_label = state__nonempty_chr1(
                col_val(agg_dt, "grid_label", i),
                default = NULL
            ),
            period = state__nonempty_chr1(
                col_val(agg_dt, "period", i),
                default = NULL
            ),
            transform_method = state__nonempty_chr1(
                col_val(agg_dt, "transform_method", i),
                default = NULL
            ),
            aggregate_method = state__nonempty_chr1(
                col_val(agg_dt, "method", i),
                default = NULL
            ),
            n_years = repro__int_or_null(
                col_val(agg_dt, "n_years", i),
                lower = 1L
            )
        )

        items[[i]] <- list(
            product_id = pid,
            pipeline = "aggregate_epw",
            artifact_type = "epw",
            case_id = NULL,
            site_id = sid,
            dimensions = dims,
            baseline_epw_sha256 = baseline_sha_by_site[[sid]],
            path_hint = repro__rel_path_hint(epw_p, base_dir = base_dir),
            file_size = fsize,
            sha256 = sha,
            created_at = created_at,
            acquisition_status = acq_status,
            usability_status = repro_future__usability_from_qa(qa_obj),
            qa = qa_obj
        )
        keep[[i]] <- TRUE
    }

    items[keep]
}
# }}}

# Build real ERA5 calibration provenance for `inputs$reanalysis` from
# `reanalysis.duckdb` via shared `repro__read_reanalysis_inputs()`, strictly
# filtered to the calibrated sites (with coordinate-fallback matching), years,
# product, and variables.
# repro_future__build_reanalysis_input {{{
repro_future__build_reanalysis_input <- function(
    contexts,
    spec,
    store = NULL,
    target = NULL
) {
    if (!is.list(spec$sources$reanalysis)) {
        return(NULL)
    }
    rsrc <- spec$sources$reanalysis
    cal <- if (is.list(spec$calibration)) spec$calibration else list()

    cand_roots <- repro_future__candidate_root_stores(
        contexts,
        store = store,
        target = target
    )
    db_path <- NULL
    for (root in cand_roots) {
        cand_db <- reanalysis_store__db_path(root)
        if (file.exists(cand_db)) {
            db_path <- cand_db
            break
        }
    }
    if (is.null(db_path)) {
        return(NULL)
    }

    cal_product <- state__nonempty_chr1(
        state__coalesce(rsrc$product, cal$product),
        default = NULL
    )

    # Collect reanalysis file_catalog & extraction_plan rows from contexts to
    # identify exact calibrated variables and years.
    fc_all <- data.table::rbindlist(
        Filter(
            function(d) is.data.frame(d) && nrow(d) > 0L,
            lapply(contexts, `[[`, "file_catalog")
        ),
        use.names = TRUE,
        fill = TRUE
    )
    re_fc <- if (nrow(fc_all)) {
        fc_all[repro_future__is_reanalysis_file_row(fc_all)]
    } else {
        data.table::data.table()
    }
    ep_all <- data.table::rbindlist(
        Filter(
            function(d) is.data.frame(d) && nrow(d) > 0L,
            lapply(contexts, `[[`, "extraction_plans")
        ),
        use.names = TRUE,
        fill = TRUE
    )
    re_fkeys <- if (nrow(re_fc) && "file_key" %in% names(re_fc)) {
        unique(state__chr_nonempty(re_fc$file_key))
    } else {
        character()
    }
    re_ep <- if (
        nrow(ep_all) && length(re_fkeys) && "file_key" %in% names(ep_all)
    ) {
        ep_all[as.character(ep_all$file_key) %in% re_fkeys]
    } else {
        data.table::data.table()
    }

    # 1. Calibrated years
    cal_years <- integer()
    if (!is.null(cal$years) && !is.character(cal$years)) {
        yrs <- product_id__canonical_years(cal$years)
        if (!is.null(yrs) && length(yrs)) {
            cal_years <- as.integer(yrs)
        }
    }
    if (!length(cal_years) && !is.null(cal$periods)) {
        yrs <- product_id__canonical_years(unlist(
            cal$periods,
            use.names = FALSE
        ))
        if (!is.null(yrs) && length(yrs)) {
            cal_years <- as.integer(yrs)
        }
    }
    if (
        !length(cal_years) &&
            nrow(re_ep) &&
            all(c("time_start", "time_stop") %in% names(re_ep))
    ) {
        yr_parts <- vector("list", nrow(re_ep))
        for (i in seq_len(nrow(re_ep))) {
            y0 <- suppressWarnings(as.integer(format(
                re_ep$time_start[[i]],
                "%Y",
                tz = "UTC"
            )))
            y1 <- suppressWarnings(as.integer(format(
                re_ep$time_stop[[i]],
                "%Y",
                tz = "UTC"
            )))
            if (!is.na(y0) && !is.na(y1) && y0 <= y1) {
                yr_parts[[i]] <- seq.int(y0, y1)
            }
        }
        cal_years <- sort(unique(unlist(yr_parts, use.names = FALSE)))
    }
    if (!length(cal_years)) {
        obs_links <- data.table::rbindlist(
            Filter(
                function(d) is.data.frame(d) && nrow(d) > 0L,
                lapply(contexts, `[[`, "observed_links")
            ),
            use.names = TRUE,
            fill = TRUE
        )
        cs_all <- data.table::rbindlist(
            Filter(
                function(d) is.data.frame(d) && nrow(d) > 0L,
                lapply(contexts, `[[`, "climate_summaries")
            ),
            use.names = TRUE,
            fill = TRUE
        )
        if (
            nrow(obs_links) &&
                nrow(cs_all) &&
                "observed_summary_id" %in% names(obs_links) &&
                all(c("summary_id", "years_json") %in% names(cs_all))
        ) {
            obs_sids <- unique(state__chr_nonempty(
                obs_links$observed_summary_id
            ))
            sub_cs <- cs_all[as.character(cs_all$summary_id) %in% obs_sids]
            if (nrow(sub_cs)) {
                yrs <- product_id__canonical_years(sub_cs$years_json)
                if (!is.null(yrs) && length(yrs)) {
                    cal_years <- as.integer(yrs)
                }
            }
        }
    }

    # 2. Calibrated variables (prefer actually materialized reanalysis variables)
    cal_vars <- character()
    if (nrow(re_fc) && "variable_id" %in% names(re_fc)) {
        cal_vars <- unique(state__chr_nonempty(re_fc$variable_id))
    }
    if (!length(cal_vars) && nrow(re_ep) && "variable_id" %in% names(re_ep)) {
        cal_vars <- unique(state__chr_nonempty(re_ep$variable_id))
    }
    if (!length(cal_vars)) {
        spec_vars <- state__coalesce(cal$variables, rsrc$variables)
        if (!is.null(spec_vars) && length(spec_vars)) {
            cal_vars <- unique(state__chr_nonempty(unlist(
                spec_vars,
                use.names = FALSE
            )))
        }
    }

    # 3. Calibrated sites resolved against reanalysis_series (direct site_id
    #    match first, falling back to coordinate equality so renamed downstream
    #    sites e.g. "Singapore-tmy" resolve to their Stage 1 ERA5 site).
    spec_sites <- if (is.list(spec$sites)) spec$sites else list()
    n_spec_sites <- length(spec_sites)
    req_sids <- character(n_spec_sites)
    req_lons <- rep(NA_real_, n_spec_sites)
    req_lats <- rep(NA_real_, n_spec_sites)
    for (i in seq_len(n_spec_sites)) {
        st_i <- spec_sites[[i]]
        req_sids[[i]] <- state__nonempty_chr1(st_i$id, default = NA_character_)
        lon_v <- repro__num_or_null(st_i$lon)
        lat_v <- repro__num_or_null(st_i$lat)
        if (!is.null(lon_v)) {
            req_lons[[i]] <- lon_v
        }
        if (!is.null(lat_v)) {
            req_lats[[i]] <- lat_v
        }
    }
    valid_req <- !is.na(req_sids) & nzchar(req_sids)
    req_sids <- req_sids[valid_req]
    req_lons <- req_lons[valid_req]
    req_lats <- req_lats[valid_req]

    resolved_sids <- local({
        conn <- tryCatch(
            ddb_connect(db_path, read_only = TRUE),
            error = function(e) NULL
        )
        if (is.null(conn)) {
            return(req_sids)
        }
        on.exit(try(ddb_disconnect(conn), silent = TRUE), add = TRUE)
        tbls <- tryCatch(ddb_list_tables(conn), error = function(e) character())
        if (!"reanalysis_series" %in% tbls) {
            return(req_sids)
        }
        ser_sites <- tryCatch(
            data.table::as.data.table(ddb_query(
                conn,
                "SELECT DISTINCT site_id, lon, lat, product FROM reanalysis_series"
            )),
            error = function(e) data.table::data.table()
        )
        if (!nrow(ser_sites)) {
            return(req_sids)
        }
        if (!is.null(cal_product) && "product" %in% names(ser_sites)) {
            ser_sites <- ser_sites[
                as.character(ser_sites$product) %in% cal_product
            ]
        }
        if (!nrow(ser_sites)) {
            return(req_sids)
        }
        db_sids <- as.character(ser_sites$site_id)
        db_lons <- as.numeric(ser_sites$lon)
        db_lats <- as.numeric(ser_sites$lat)

        matched_parts <- vector("list", length(req_sids))
        for (i in seq_along(req_sids)) {
            sid <- req_sids[[i]]
            direct <- db_sids[db_sids == sid]
            if (length(direct)) {
                matched_parts[[i]] <- direct
            } else if (is.finite(req_lons[[i]]) && is.finite(req_lats[[i]])) {
                coord_hit <- reanalysis_store__coords_equal(
                    db_lats,
                    db_lons,
                    req_lats[[i]],
                    req_lons[[i]]
                )
                if (any(coord_hit, na.rm = TRUE)) {
                    matched_parts[[i]] <- db_sids[which(coord_hit)]
                }
            }
        }
        out_sids <- collapse::funique(
            collapse::na_rm(unlist(matched_parts, use.names = FALSE)),
            sort = FALSE
        )
        if (length(out_sids)) out_sids else req_sids
    })

    series_filter <- list()
    if (length(resolved_sids)) {
        series_filter$site_id <- resolved_sids
    }
    if (length(cal_years)) {
        series_filter$year <- cal_years
    }
    if (length(cal_vars)) {
        series_filter$variable_id <- cal_vars
    }

    re_in <- repro__read_reanalysis_inputs(
        reanalysis_db_path = db_path,
        product = cal_product,
        series_filter = series_filter,
        base_dir = dirname(db_path)
    )
    if (
        !is.null(re_in) &&
            is.null(re_in$dataset_id) &&
            !is.null(rsrc$dataset_id)
    ) {
        re_in$dataset_id <- state__nonempty_chr1(
            rsrc$dataset_id,
            default = NULL
        )
    }
    re_in
}
# }}}

# Build a Lock for an executed future_epw ShiftBatch, ShiftRun, ShiftOutputs,
# or persisted run/batch ID.
# repro_future__build_lock {{{
repro_future__build_lock <- function(
    x,
    spec,
    store = NULL,
    output_dir = NULL,
    external_references = NULL
) {
    target <- repro_future__resolve_input(x, store = store)

    if (S7::S7_inherits(target, ShiftPlan)) {
        cli::cli_abort(
            "{.fn shift_lock} requires an executed workflow, not an unexecuted {.cls ShiftPlan}. Run {.fn shift_run} first or use {.fn shift_spec} to export the declarative specification."
        )
    }

    is_batch <- S7::S7_inherits(target, ShiftBatch)
    if (is_batch) {
        all_plans <- all(vapply(
            target@meta$children,
            function(child) S7::S7_inherits(child, ShiftPlan),
            logical(1L)
        ))
        if (isTRUE(all_plans)) {
            cli::cli_abort(
                "{.fn shift_lock} requires an executed batch, not a dry-run {.cls ShiftBatch}. Run {.fn shift_run} first or use {.fn shift_spec}."
            )
        }
    }

    units <- if (is_batch) {
        unname(target@meta$children)
    } else {
        list(target)
    }
    contexts <- repro_future__collect_contexts(units, store = store)

    # Determine effective output base directory for relativizing path_hint.
    effective_output_dir <- state__nonempty_chr1(output_dir, default = NULL)
    if (is.null(effective_output_dir)) {
        if (is_batch) {
            effective_output_dir <- state__nonempty_chr1(
                target@meta$output_dir,
                default = NULL
            )
        } else {
            effective_output_dir <- state__coalesce(
                contexts[[1L]]$export_dir,
                state__nonempty_chr1(target@store_path, default = NULL)
            )
        }
    }

    # 1. Environment (prefer persisted environment_json from shift_run)
    saved_env_json <- NULL
    for (ctx in contexts) {
        if (!is.null(ctx$environment_json)) {
            saved_env_json <- ctx$environment_json
            break
        }
    }
    env_obj <- repro__environment(saved_json = saved_env_json)

    # 2. Baseline EPWs (deduplicated by site_id, sorted)
    baseline_map <- list()
    for (ctx in contexts) {
        sp <- ctx$run_spec
        if (nrow(ctx$epw_sources)) {
            for (r in seq_len(nrow(ctx$epw_sources))) {
                src <- ctx$epw_sources[r]
                sid <- state__coalesce(
                    state__nonempty_chr1(src$site_id[[1L]], default = NULL),
                    if (is.list(sp$site)) {
                        state__nonempty_chr1(sp$site$id, default = NULL)
                    } else {
                        NULL
                    }
                )
                if (is.null(sid) && nrow(ctx$extraction_plans)) {
                    sid <- state__nonempty_chr1(
                        ctx$extraction_plans$site_id[[1L]],
                        default = NULL
                    )
                }
                sid <- state__coalesce(sid, "site")
                if (!is.null(baseline_map[[sid]])) {
                    next
                }
                art_size <- NULL
                art_id <- state__nonempty_chr1(
                    src$artifact_id[[1L]],
                    default = NULL
                )
                if (!is.null(art_id) && nrow(ctx$artifacts)) {
                    ahit <- ctx$artifacts[
                        ctx$artifacts[["artifact_id"]] == art_id
                    ]
                    if (nrow(ahit)) {
                        art_size <- ahit$size[[1L]]
                    }
                }
                orig_epw_p <- if (is.list(sp$site)) {
                    state__coalesce(
                        state__nonempty_chr1(sp$site$epw, default = NULL),
                        state__nonempty_chr1(
                            sp$site$identity$path,
                            default = NULL
                        )
                    )
                } else {
                    NULL
                }
                store_epw_p <- state__nonempty_chr1(
                    src$path[[1L]],
                    default = NULL
                )
                if (
                    !is.null(store_epw_p) &&
                        !file.exists(store_epw_p) &&
                        !is.null(ctx$store_path)
                ) {
                    cand_p <- store_abs_path(store_epw_p, root = ctx$store_path)
                    if (file.exists(cand_p)) {
                        store_epw_p <- cand_p
                    }
                }
                epw_p <- if (!is.null(orig_epw_p) && file.exists(orig_epw_p)) {
                    orig_epw_p
                } else {
                    state__coalesce(store_epw_p, orig_epw_p)
                }
                res_sb <- repro_future__build_site_and_baseline(
                    site_id = sid,
                    label = state__coalesce(
                        state__nonempty_chr1(src$label[[1L]], default = NULL),
                        if (is.list(sp$site)) sp$site$label else NULL
                    ),
                    lon = if (is.list(sp$site)) sp$site$lon else NULL,
                    lat = if (is.list(sp$site)) sp$site$lat else NULL,
                    epw_path = epw_p,
                    epw_sha256 = state__coalesce(
                        state__nonempty_chr1(
                            src$checksum[[1L]],
                            default = NULL
                        ),
                        if (is.list(sp$site)) {
                            sp$site$identity$checksum
                        } else {
                            NULL
                        }
                    ),
                    file_size = art_size
                )
                if (!is.null(res_sb$baseline)) {
                    if (!is.null(orig_epw_p)) {
                        res_sb$baseline$path_hint <- repro__rel_path_hint(
                            orig_epw_p
                        )
                    }
                    baseline_map[[sid]] <- res_sb$baseline
                }
            }
        } else if (is.list(sp$site) && !is.null(sp$site$id)) {
            sid <- state__nonempty_chr1(sp$site$id, default = "site")
            if (is.null(baseline_map[[sid]])) {
                res_sb <- repro_future__build_site_and_baseline(
                    site_id = sid,
                    label = sp$site$label,
                    lon = sp$site$lon,
                    lat = sp$site$lat,
                    epw_path = state__coalesce(
                        sp$site$epw,
                        sp$site$identity$path
                    ),
                    epw_sha256 = sp$site$identity$checksum
                )
                if (!is.null(res_sb$baseline)) {
                    baseline_map[[sid]] <- res_sb$baseline
                }
            }
        }
    }
    b_ids <- names(baseline_map)[order(names(baseline_map), method = "radix")]
    baseline_arr <- repro__json_array(baseline_map[b_ids])
    baseline_sha_by_site <- lapply(baseline_map, `[[`, "sha256")

    # 3. CMIP6 files & 2x2 spatial neighborhoods
    cmip6_files <- repro_future__build_cmip6_files(
        contexts,
        store = store,
        target = target
    )
    spatial_nbs <- repro_future__build_spatial_neighborhoods(contexts)

    # 4. Outputs (future EPWs + optional built-in aggregated EPWs)
    future_out_dt <- tryCatch(
        shift_outputs(target, refresh = FALSE),
        error = function(e) data.table::data.table()
    )
    agg_out_dt <- if (
        is_batch &&
            is.data.frame(target@meta$aggregated) &&
            nrow(target@meta$aggregated)
    ) {
        tryCatch(
            shift_outputs(target, refresh = FALSE, aggregated = TRUE),
            error = function(e) {
                data.table::as.data.table(target@meta$aggregated)
            }
        )
    } else {
        data.table::data.table()
    }

    future_items <- repro_future__build_future_outputs(
        future_out_dt,
        contexts = contexts,
        base_dir = effective_output_dir
    )
    agg_items <- repro_future__build_aggregated_outputs(
        agg_out_dt,
        baseline_sha_by_site = baseline_sha_by_site,
        base_dir = effective_output_dir
    )
    all_outputs <- c(future_items, agg_items)
    if (length(all_outputs)) {
        ord_out <- order(
            vapply(all_outputs, `[[`, character(1L), "pipeline"),
            vapply(all_outputs, `[[`, character(1L), "product_id"),
            method = "radix"
        )
        all_outputs <- all_outputs[ord_out]
    }

    # 5. Resolved execution (expanded recipes, seeds, reference, calibration, aggregate)
    resolved_exec <- repro_future__build_resolved_execution(
        contexts = contexts,
        spec = spec,
        target = target,
        agg_rows = agg_out_dt
    )

    # 6. Spec summary
    spec_summary <- list(
        pipeline = "future_epw",
        n_sites = as.integer(length(spec$sites)),
        site_ids = repro__json_array(vapply(
            spec$sites,
            `[[`,
            character(1L),
            "id"
        )),
        scenarios = spec$sources$cmip6$scenarios,
        periods = if (is.list(spec$periods) && !is.null(names(spec$periods))) {
            repro__json_array(names(spec$periods))
        } else {
            NULL
        },
        transform_methods = repro__json_array(
            vapply(spec$transforms, `[[`, character(1L), "method")
        ),
        has_reference = !is.null(spec$reference),
        has_calibration = !is.null(spec$calibration),
        has_aggregate = !is.null(spec$aggregate)
    )

    ext_refs <- state__coalesce(external_references, spec$external_references)

    reanalysis_input <- repro_future__build_reanalysis_input(
        contexts,
        spec = spec,
        store = store,
        target = target
    )

    list(
        `$schema` = REPRO_LOCK_SCHEMA_URI,
        schema_version = REPRO_SCHEMA_VERSION,
        pipeline = "future_epw",
        spec_sha256 = repro__canonical_sha256(spec),
        spec_summary = spec_summary,
        created_at = repro__iso_utc(state__now_utc()),
        environment = env_obj,
        inputs = list(
            baseline_epws = baseline_arr,
            cmip6_files = cmip6_files,
            spatial_neighborhoods = spatial_nbs,
            reanalysis = reanalysis_input,
            input_epws = list()
        ),
        resolved_execution = resolved_exec,
        outputs = repro__json_array(all_outputs),
        external_references = ext_refs
    )
}
# }}}

# Automatically write paired `{spec.json, lock.json}` when `write_lock` is
# enabled and the workflow has reached a terminal exportable status
# ("completed" or "partial"). Single shared guard for ShiftBatch and standalone
# ShiftRun across foreground, reuse, resume, and background completion paths.
# repro_future__maybe_auto_write_lock {{{
repro_future__maybe_auto_write_lock <- function(
    x,
    write_lock = NULL,
    dir = NULL,
    background = FALSE,
    execution = NULL,
    allow_child = FALSE,
    status = NULL
) {
    if (isTRUE(background)) {
        return(invisible(NULL))
    }
    if (!isTRUE(allow_child)) {
        if (!is.null(execution) && !is.null(execution$owner)) {
            return(invisible(NULL))
        }
        if (S7::S7_inherits(x, ShiftRun)) {
            plan_shared <- if (
                !is.null(x@meta$plan) && S7::S7_inherits(x@meta$plan, ShiftPlan)
            ) {
                x@meta$plan@meta$shared_inputs
            } else {
                NULL
            }
            if (!is.null(x@meta$shared_inputs) || !is.null(plan_shared)) {
                return(invisible(NULL))
            }
        }
    }

    enabled <- if (!is.null(write_lock)) {
        isTRUE(write_lock)
    } else if (S7::S7_inherits(x, ShiftBatch)) {
        isTRUE(x@meta$write_lock)
    } else if (S7::S7_inherits(x, ShiftRun)) {
        plan_wl <- if (
            !is.null(x@meta$plan) && S7::S7_inherits(x@meta$plan, ShiftPlan)
        ) {
            isTRUE(x@meta$plan@meta$control@write_lock)
        } else {
            FALSE
        }
        row_wl <- if (
            is.data.frame(x@meta$run) &&
                nrow(x@meta$run) &&
                "write_lock" %in% names(x@meta$run)
        ) {
            isTRUE(x@meta$run$write_lock[[1L]])
        } else {
            FALSE
        }
        plan_wl || row_wl
    } else {
        FALSE
    }
    if (!isTRUE(enabled)) {
        return(invisible(NULL))
    }

    eff_status <- state__coalesce(
        state__nonempty_chr1(status, default = NULL),
        shift_status(x, refresh = FALSE)
    )
    if (!eff_status %in% c("completed", "partial")) {
        return(invisible(NULL))
    }

    target_dir <- state__nonempty_chr1(dir, default = NULL)
    if (is.null(target_dir)) {
        if (S7::S7_inherits(x, ShiftBatch)) {
            target_dir <- state__nonempty_chr1(
                x@meta$output_dir,
                default = NULL
            )
        } else if (S7::S7_inherits(x, ShiftRun)) {
            plan_dir <- if (
                !is.null(x@meta$plan) && S7::S7_inherits(x@meta$plan, ShiftPlan)
            ) {
                state__nonempty_chr1(
                    x@meta$plan@meta$epw$export_dir,
                    default = NULL
                )
            } else {
                NULL
            }
            row_dir <- if (
                is.data.frame(x@meta$run) &&
                    nrow(x@meta$run) &&
                    "output_dir" %in% names(x@meta$run)
            ) {
                state__nonempty_chr1(
                    x@meta$run$output_dir[[1L]],
                    default = NULL
                )
            } else {
                NULL
            }
            target_dir <- state__coalesce(
                state__coalesce(plan_dir, row_dir),
                state__nonempty_chr1(x@store_path, default = NULL)
            )
        }
    }
    repro_future__auto_write_lock(x, dir = target_dir)
}
# }}}

# Atomically write paired `{spec.json, lock.json}` into `dir`.
# repro_future__auto_write_lock {{{
repro_future__auto_write_lock <- function(x, dir) {
    target_dir <- state__nonempty_chr1(dir, default = NULL)
    if (is.null(target_dir)) {
        return(invisible(NULL))
    }
    dir.create(target_dir, recursive = TRUE, showWarnings = FALSE)
    shift_lock(
        x,
        path = file.path(target_dir, "lock.json"),
        spec_path = file.path(target_dir, "spec.json"),
        output_dir = target_dir,
        overwrite = TRUE
    )
}
# }}}

# vim: fdm=marker :
