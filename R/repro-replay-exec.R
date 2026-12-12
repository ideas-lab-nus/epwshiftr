#' @include repro-core.R repro-replay-pin.R
NULL

# 4-pipeline S7 reconstruction and execution engine for `shift_replay()`.
# Covers all native pipelines: `future_epw`, `extract_cmip6`, `extract_era5`,
# `reanalysis_epw`, and `aggregate_epw` in both `strict` and `upgrade` modes.

# Resolve the replay store directory without ever nesting `store` inside `dir`
# (or vice versa), honoring `shift_path__validate_delivery_store_paths()`.
# repro_replay__resolve_store {{{
repro_replay__resolve_store <- function(dir = NULL, store = NULL) {
    if (!is.null(store)) {
        return(store_normalize_path(store))
    }
    if (!is.null(dir)) {
        base_dir <- sub("/+$", "", store_normalize_path(dir))
        return(paste0(base_dir, "-store"))
    }
    esg_store_dir(init = TRUE)
}
# }}}

# Convert JSON-decoded lists (from `fromJSON(..., simplifyVector = FALSE)`)
# back into R atomic vectors when all elements are homogeneous length-1
# scalars, while preserving named lists and nested objects.
# repro_replay__json_simplify_atomic {{{
repro_replay__json_simplify_atomic <- function(x) {
    if (is.null(x) || !is.list(x)) {
        return(x)
    }
    if (S7::S7_inherits(x, ClimateAggregateSpec)) {
        return(x)
    }
    nms <- names(x)
    if (!is.null(nms) && any(nzchar(nms))) {
        return(lapply(x, repro_replay__json_simplify_atomic))
    }
    if (!length(x)) {
        return(x)
    }
    all_scalar_atomic <- all(vapply(
        x,
        function(el) is.atomic(el) && !is.null(el) && length(el) == 1L,
        logical(1L)
    ))
    if (!all_scalar_atomic) {
        return(lapply(x, repro_replay__json_simplify_atomic))
    }
    if (all(vapply(x, is.character, logical(1L)))) {
        return(vapply(x, as.character, character(1L)))
    }
    if (all(vapply(x, is.logical, logical(1L)))) {
        return(vapply(x, as.logical, logical(1L)))
    }
    if (all(vapply(x, is.integer, logical(1L)))) {
        return(vapply(x, as.integer, integer(1L)))
    }
    if (all(vapply(x, is.numeric, logical(1L)))) {
        vals <- vapply(x, as.numeric, numeric(1L))
        if (all(is.finite(vals) & vals == round(vals))) {
            return(as.integer(vals))
        }
        return(vals)
    }
    x
}
# }}}

# Reconstruct a `ClimateAggregateSpec` from clean JSON (Spec/Lock) or sentinel
# format (`climate_agg__from_spec()`). Aborts on non-serializable `custom`.
# repro_replay__climate_aggregate_from_spec {{{
repro_replay__climate_aggregate_from_spec <- function(x) {
    if (is.null(x)) {
        return(NULL)
    }
    if (S7::S7_inherits(x, ClimateAggregateSpec)) {
        return(x)
    }
    if (is.character(x) && length(x) == 1L && !is.na(x) && nzchar(trimws(x))) {
        return(climate_aggregate(trimws(x)))
    }
    if (!is.list(x) || !length(x)) {
        return(NULL)
    }
    if (isTRUE(x[[".__epwshiftr_climate_aggregate__"]])) {
        return(climate_agg__from_spec(x))
    }
    method <- state__nonempty_chr1(x$method, default = NULL)
    if (is.null(method)) {
        return(NULL)
    }
    id <- state__nonempty_chr1(x$id, default = NULL)
    if (identical(method, "custom")) {
        cli::cli_abort(
            "Custom climate aggregation closures cannot be replayed from Spec/Lock JSON."
        )
    }
    if (method %in% c("mean", "median")) {
        return(climate_aggregate(method, id = id))
    }
    if (identical(method, "quantile")) {
        return(climate_aggregate(
            "quantile",
            probs = as.numeric(x$probs)[[1L]],
            type = as.integer(state__coalesce(x$type, 7L))[[1L]],
            id = id
        ))
    }
    if (identical(method, "trimmed_mean")) {
        return(climate_aggregate(
            "trimmed_mean",
            trim = as.numeric(x$trim)[[1L]],
            id = id
        ))
    }
    if (identical(method, "weighted_mean")) {
        w_raw <- x$weights
        w_val <- if (identical(w_raw, "linear_trend")) {
            "linear_trend"
        } else if (
            is.list(w_raw) && all(c("years", "values") %in% names(w_raw))
        ) {
            yrs <- as.character(unlist(w_raw$years, use.names = FALSE))
            vals <- as.numeric(unlist(w_raw$values, use.names = FALSE))
            stats::setNames(vals, yrs)
        } else if (is.list(w_raw) && !is.null(names(w_raw))) {
            stats::setNames(
                vapply(w_raw, as.numeric, numeric(1L)),
                names(w_raw)
            )
        } else {
            w_raw
        }
        return(climate_aggregate("weighted_mean", weights = w_val, id = id))
    }
    cli::cli_abort(
        "Unsupported climate aggregation method in Spec/Lock: {.val {method}}."
    )
}
# }}}

# Decode transform option lists from Spec/Lock JSON, restoring special numeric
# tokens (`Inf`/`-Inf`), atomic arrays, and `ClimateAggregateSpec` objects.
# repro_replay__decode_options {{{
repro_replay__decode_options <- function(opts) {
    if (is.null(opts) || !is.list(opts) || !length(opts)) {
        return(list())
    }
    # First simplification collapses JSON list arrays (e.g. mixed numeric and
    # infinity sentinel strings like `[0, "__epwshiftr_positive_infinity__"]`)
    # into character vectors that `transform__options_from_spec()` can parse into
    # numeric `c(0, Inf)`; the second pass simplifies any remaining atomic lists.
    decoded <- repro_replay__json_simplify_atomic(opts)
    decoded <- transform__options_from_spec(decoded)
    decoded <- repro_replay__json_simplify_atomic(decoded)
    if (
        is.list(decoded) &&
            "climate_aggregate" %in% names(decoded) &&
            !is.null(decoded$climate_aggregate)
    ) {
        decoded$climate_aggregate <- repro_replay__climate_aggregate_from_spec(
            decoded$climate_aggregate
        )
    }
    decoded
}
# }}}

# Reconstruct periods (named list of year vectors or integer year vector) from
# `spec.schema.json#/$defs/periods_spec`.
# repro_replay__periods_from_spec {{{
repro_replay__periods_from_spec <- function(periods) {
    if (is.null(periods)) {
        return(NULL)
    }
    parse_entry <- function(entry) {
        if (is.null(entry)) {
            return(integer())
        }
        if (is.character(entry) && length(entry) == 1L) {
            if (identical(trimws(entry), "unspecified")) {
                return(integer())
            }
            return(as.integer(shift_spec__years_value(entry)))
        }
        if (is.list(entry) && all(c("start", "end") %in% names(entry))) {
            return(seq.int(as.integer(entry$start), as.integer(entry$end)))
        }
        as.integer(unlist(entry, use.names = FALSE))
    }
    if (is.character(periods) && length(periods) == 1L) {
        return(parse_entry(periods))
    }
    if (is.numeric(periods)) {
        return(sort(unique(as.integer(periods))))
    }
    if (is.list(periods)) {
        nms <- names(periods)
        if (!is.null(nms) && any(nzchar(nms))) {
            out <- stats::setNames(vector("list", length(periods)), nms)
            for (i in seq_along(periods)) {
                out[[i]] <- sort(unique(parse_entry(periods[[i]])))
            }
            return(out)
        }
        return(sort(unique(parse_entry(periods))))
    }
    cli::cli_abort("Unsupported `periods` structure in Spec JSON.")
}
# }}}

# Flatten a Spec `periods` structure into a sorted unique integer vector of years.
# repro_replay__years_from_periods {{{
repro_replay__years_from_periods <- function(periods) {
    parsed <- repro_replay__periods_from_spec(periods)
    if (is.null(parsed)) {
        return(integer())
    }
    if (is.list(parsed)) {
        sort(unique(as.integer(unlist(parsed, use.names = FALSE))))
    } else {
        sort(unique(as.integer(parsed)))
    }
}
# }}}

# Decode a Spec string / array / named map field (frequency, table, grid).
# repro_replay__str_or_map_from_spec {{{
repro_replay__str_or_map_from_spec <- function(x) {
    if (is.null(x)) {
        return(NULL)
    }
    if (is.character(x)) {
        vals <- x[!is.na(x) & nzchar(x)]
        return(if (length(vals)) vals else NULL)
    }
    if (is.list(x)) {
        if (!length(x)) {
            return(NULL)
        }
        nms <- names(x)
        if (!is.null(nms) && all(nzchar(nms))) {
            vals <- vapply(
                x,
                function(el) as.character(el[[1L]]),
                character(1L)
            )
            return(stats::setNames(vals, nms))
        }
        vals <- as.character(unlist(x, use.names = FALSE))
        vals <- vals[!is.na(vals) & nzchar(vals)]
        return(if (length(vals)) vals else NULL)
    }
    NULL
}
# }}}

# Reconstruct a `ShiftSite` list from `spec$sites` with optional rebound EPW
# paths (`baselines`) and optional per-site elevation overrides from `lock`.
# repro_replay__sites_from_spec {{{
repro_replay__sites_from_spec <- function(
    spec,
    lock = NULL,
    baselines = NULL,
    mode = c("strict", "upgrade")
) {
    mode <- match.arg(mode)
    spec_sites <- if (is.list(spec$sites)) spec$sites else list()
    n <- length(spec_sites)
    if (!n) {
        cli::cli_abort("Spec contains no `sites` entries.")
    }

    re_lock <- if (is.list(lock) && is.list(lock$inputs)) {
        lock$inputs$reanalysis
    } else {
        NULL
    }
    lock_re_sites <- list()
    if (is.list(re_lock) && is.list(re_lock$sites)) {
        for (rs in re_lock$sites) {
            sid <- state__nonempty_chr1(rs$site_id, default = NULL)
            if (!is.null(sid)) {
                lock_re_sites[[sid]] <- rs
            }
        }
    }

    out <- vector("list", n)
    for (i in seq_len(n)) {
        s <- spec_sites[[i]]
        sid <- state__nonempty_chr1(s$id, default = NULL)
        epw_path <- if (!is.null(baselines) && sid %in% names(baselines)) {
            unname(baselines[[sid]])
        } else {
            NULL
        }
        meta <- if (is.list(s$metadata) && length(s$metadata)) {
            repro_replay__json_simplify_atomic(s$metadata)
        } else {
            list()
        }
        if (!is.null(s$timezone) && is.null(meta$timezone)) {
            meta$timezone <- as.numeric(s$timezone)[[1L]]
        }
        elev_val <- repro__num_or_null(s$elevation)
        if (
            is.null(elev_val) &&
                identical(mode, "strict") &&
                !is.null(lock_re_sites[[sid]])
        ) {
            rs <- lock_re_sites[[sid]]
            if (identical(rs$elevation_source, "explicit")) {
                elev_val <- repro__num_or_null(rs$elevation_m)
            }
        }
        if (!is.null(elev_val) && is.null(meta$elevation)) {
            meta$elevation <- elev_val
        }
        if (!is.null(s$city) && is.null(meta$city)) {
            meta$city <- as.character(s$city)[[1L]]
        }
        if (!is.null(s$state) && is.null(meta$state)) {
            meta$state <- as.character(s$state)[[1L]]
        }
        if (!is.null(s$country) && is.null(meta$country)) {
            meta$country <- as.character(s$country)[[1L]]
        }
        if (!is.null(s$wmo_number) && is.null(meta$wmo_number)) {
            meta$wmo_number <- as.character(s$wmo_number)[[1L]]
        }

        out[[i]] <- shift_site(
            id = sid,
            lon = repro__num_or_null(s$lon),
            lat = repro__num_or_null(s$lat),
            label = state__nonempty_chr1(s$label, default = NULL),
            epw = epw_path,
            metadata = meta
        )
    }
    out
}
# }}}

# Reconstruct an `EpwAggregateSpec` from `spec$aggregate` (upgrade) or
# `lock$resolved_execution$aggregate` (strict). Aborts on `method == "custom"`.
# repro_replay__epw_aggregate_from_spec {{{
repro_replay__epw_aggregate_from_spec <- function(agg) {
    if (is.null(agg) || !is.list(agg) || !length(agg)) {
        return(NULL)
    }
    method <- state__nonempty_chr1(agg$method, default = NULL)
    if (is.null(method)) {
        return(NULL)
    }
    if (identical(method, "custom")) {
        cli::cli_abort(
            "Custom EPW aggregation closures (`method = \"custom\"`) cannot be replayed from Spec/Lock JSON."
        )
    }
    id <- state__nonempty_chr1(agg$id, default = NULL)
    bsh <- repro__int_or_null(agg$boundary_smoothing_hours, lower = 0L)

    w_raw <- state__coalesce(agg$requested_weights, agg$weights)
    weights <- if (
        method %in%
            c("tmy", "tmy3") &&
            is.list(w_raw) &&
            length(w_raw) &&
            !is.null(names(w_raw))
    ) {
        stats::setNames(
            vapply(w_raw, as.numeric, numeric(1L)),
            names(w_raw)
        )
    } else {
        NULL
    }

    opts <- if (is.list(agg$options) && length(agg$options)) {
        repro_replay__json_simplify_atomic(agg$options)
    } else {
        list()
    }

    args <- list(method = method)
    if (!is.null(weights)) {
        args$weights <- weights
    }
    if (!is.null(bsh)) {
        args$boundary_smoothing_hours <- bsh
    }
    if (!is.null(id)) {
        args$id <- id
    }
    if (length(opts) && !is.null(names(opts))) {
        for (nm in names(opts)) {
            if (!nm %in% names(args) && !is.null(opts[[nm]])) {
                args[[nm]] <- opts[[nm]]
            }
        }
    }
    do.call(epw_aggregate, args)
}
# }}}

# Reconstruct an `EpwAggregateSpec` from `lock$resolved_execution$aggregate`
# (in `strict` mode when present) or `spec$aggregate` (in `upgrade` mode or
# when `lock` is NULL).
# repro_replay__aggregate_from_spec_lock {{{
repro_replay__aggregate_from_spec_lock <- function(
    spec,
    lock = NULL,
    mode = c("strict", "upgrade")
) {
    mode <- match.arg(mode)
    agg_raw <- if (
        identical(mode, "strict") &&
            is.list(lock) &&
            is.list(lock$resolved_execution) &&
            !is.null(lock$resolved_execution$aggregate)
    ) {
        lock$resolved_execution$aggregate
    } else if (is.list(spec)) {
        spec$aggregate
    } else {
        NULL
    }
    repro_replay__epw_aggregate_from_spec(agg_raw)
}
# }}}

# Resolve the canonical transform record from a Spec transform entry.
# repro_replay__resolve_transform_record {{{
repro_replay__resolve_transform_record <- function(spec_tr) {
    method <- state__nonempty_chr1(spec_tr$method, default = NULL)
    scale <- state__nonempty_chr1(spec_tr$scale, default = NULL)
    recon <- state__nonempty_chr1(spec_tr$reconstruction, default = NULL)
    if (is.null(method)) {
        cli::cli_abort("Transform entry in Spec is missing {.field method}.")
    }
    if (is.null(scale)) {
        records <- weather_method__transform_records()
        hits <- Filter(function(r) identical(r$method, method), records)
        if (!length(hits)) {
            cli::cli_abort("Unknown weather transform method {.val {method}}.")
        }
        if (length(hits) > 1L) {
            cli::cli_abort(
                "Transform method {.val {method}} requires an explicit {.field scale} in Spec."
            )
        }
        scale <- hits[[1L]]$scale
    }
    base_record <- transform__record(scale, method)
    if (length(base_record$reconstructions) > 1L) {
        transform__record(scale, method, recon)
    } else {
        base_record
    }
}
# }}}

# Reconstruct list of `WeatherTransformSpec` objects for `future_epw`.
# In `strict`, feeds exact expanded options from `lock$resolved_execution$transforms`,
# injects `random_seed` from `stochastic_seeds`, and asserts `recipe_version` match.
# In `upgrade` (or when `lock` is NULL), builds from `spec$transforms` allowing
# current package defaults.
# repro_replay__transforms_from_spec_lock {{{
repro_replay__transforms_from_spec_lock <- function(
    spec,
    lock = NULL,
    mode = c("strict", "upgrade"),
    simplify = TRUE
) {
    mode <- match.arg(mode)
    checkmate::assert_flag(simplify)
    spec_trs <- if (is.list(spec) && is.list(spec$transforms)) {
        spec$transforms
    } else {
        list()
    }
    if (!length(spec_trs)) {
        cli::cli_abort("`future_epw` Spec contains no `transforms`.")
    }
    lock_trs <- if (
        is.list(lock) &&
            is.list(lock$resolved_execution) &&
            is.list(lock$resolved_execution$transforms)
    ) {
        lock$resolved_execution$transforms
    } else {
        list()
    }

    n <- length(spec_trs)
    out <- vector("list", n)

    for (i in seq_len(n)) {
        str_item <- spec_trs[[i]]
        record <- repro_replay__resolve_transform_record(str_item)

        if (identical(mode, "upgrade")) {
            # Upgrade mode rebuilds transforms via public `transform__new()`,
            # which expects per-variable signal overrides at the top level
            # rather than nested under internal `signal_overrides`.
            opts <- transform__options_to_public(
                repro_replay__decode_options(str_item$options)
            )
            item_recon <- state__nonempty_chr1(
                str_item$reconstruction,
                default = NULL
            )
            recon_arg <- if (length(record$reconstructions) > 1L) {
                state__coalesce(item_recon, record$reconstruction)
            } else if (
                !is.null(item_recon) &&
                    !identical(item_recon, record$reconstruction)
            ) {
                item_recon
            } else {
                NULL
            }
            out[[i]] <- transform__new(
                scale = record$scale,
                method = record$method,
                reconstruction = recon_arg,
                options = opts
            )
            next
        }

        # Strict mode: pair spec transform with its locked resolved_execution entry.
        ltr <- NULL
        if (length(lock_trs)) {
            for (cand in lock_trs) {
                cname <- state__nonempty_chr1(cand$name, default = "")
                if (
                    identical(cname, record$recipe) ||
                        identical(
                            cname,
                            state__nonempty_chr1(str_item$name, default = "")
                        ) ||
                        identical(cname, record$method)
                ) {
                    ltr <- cand
                    break
                }
            }
            if (is.null(ltr) && length(lock_trs) == n) {
                ltr <- lock_trs[[i]]
            }
        }

        resolved <- recipe__resolve(record$recipe)
        if (!is.null(ltr) && !is.null(ltr$recipe_version)) {
            locked_ver <- as.character(ltr$recipe_version)[[1L]]
            curr_ver <- as.character(resolved$spec@version)[[1L]]
            if (!identical(curr_ver, locked_ver)) {
                cli::cli_abort(
                    c(
                        "Strict replay aborted: transform {.val {record$recipe}} recipe version mismatch.",
                        "x" = "Locked `recipe_version`: {.val {locked_ver}}",
                        "x" = "Installed `recipe_version`: {.val {curr_ver}}",
                        "i" = "Run `shift_replay(..., mode = \"upgrade\")` to replay under the current package recipe and record drift attribution."
                    ),
                    class = "epwshiftr_replay_recipe_version_mismatch",
                    recipe = record$recipe,
                    locked_version = locked_ver,
                    installed_version = curr_ver
                )
            }
        }

        hooks <- weather_method__backend_hooks(resolved$spec@backend)
        raw_opts <- if (!is.null(ltr) && is.list(ltr$options)) {
            ltr$options
        } else {
            str_item$options
        }
        opts <- repro_replay__decode_options(raw_opts)

        # Inject locked stochastic seed when recorded and not already present.
        if (!is.null(ltr) && !is.null(ltr$stochastic_seeds)) {
            seeds <- suppressWarnings(as.integer(unlist(
                ltr$stochastic_seeds,
                use.names = FALSE
            )))
            seeds <- collapse::na_rm(seeds)
            if (length(seeds)) {
                seed_val <- seeds[[1L]]
                default_opts <- tryCatch(
                    hooks$resolve_options(resolved$profile, list()),
                    error = function(e) list()
                )
                if (
                    is.list(opts$signal_overrides) &&
                        length(opts$signal_overrides)
                ) {
                    for (sig_nm in names(opts$signal_overrides)) {
                        sig_o <- opts$signal_overrides[[sig_nm]]
                        if (is.list(sig_o) && is.null(sig_o$random_seed)) {
                            opts$signal_overrides[[
                                sig_nm
                            ]]$random_seed <- seed_val
                        }
                    }
                } else if (
                    "random_seed" %in%
                        names(default_opts) &&
                        is.null(opts$random_seed)
                ) {
                    opts$random_seed <- seed_val
                } else if (
                    "seed" %in% names(default_opts) && is.null(opts$seed)
                ) {
                    opts$seed <- seed_val
                }
            }
        }

        restored_options <- hooks$resolve_options(resolved$profile, opts)
        out[[i]] <- transform__build_spec(
            record = record,
            recipe_spec = resolved$spec,
            profile = resolved$profile,
            options = restored_options
        )
    }

    if (isTRUE(simplify) && n == 1L) out[[1L]] else out
}
# }}}

# Build a scalar or per-variable named character map for a CMIP6 file field
# (`frequency` or `table_id`) from `lock$inputs$cmip6_files` when unambiguous
# across every locked variable.
# repro_replay__locked_var_field_map {{{
repro_replay__locked_var_field_map <- function(
    locked_files,
    field,
    var_ids
) {
    all_vals <- unique(vapply(
        locked_files,
        function(f) state__nonempty_chr1(f[[field]], default = ""),
        character(1L)
    ))
    all_vals <- all_vals[nzchar(all_vals)]
    if (length(all_vals) == 1L) {
        return(all_vals[[1L]])
    }
    if (!length(var_ids)) {
        return(NULL)
    }
    vmap <- stats::setNames(character(length(var_ids)), var_ids)
    for (k in seq_along(var_ids)) {
        v <- var_ids[[k]]
        fv <- unique(vapply(
            locked_files,
            function(f) {
                if (identical(f$variable_id, v)) {
                    state__nonempty_chr1(f[[field]], default = "")
                } else {
                    ""
                }
            },
            character(1L)
        ))
        fv <- fv[nzchar(fv)]
        vmap[[k]] <- if (length(fv) == 1L) fv[[1L]] else NA_character_
    }
    if (anyNA(vmap)) NULL else vmap
}
# }}}

# Extract non-empty `used_replica$protocol` values from `lock$inputs$cmip6_files`.
# repro_replay__locked_cmip6_protocols {{{
repro_replay__locked_cmip6_protocols <- function(lock) {
    locked_files <- if (is.list(lock) && is.list(lock$inputs)) {
        lock$inputs$cmip6_files
    } else {
        list()
    }
    if (!is.list(locked_files) || !length(locked_files)) {
        return(character())
    }
    protos <- vapply(
        locked_files,
        function(f) {
            if (is.list(f) && is.list(f$used_replica)) {
                state__nonempty_chr1(f$used_replica$protocol, default = "")
            } else {
                ""
            }
        },
        character(1L)
    )
    protos[nzchar(protos)]
}
# }}}

# Reconstruct `ShiftCmip6Spec` from Spec (upgrade / CLI) or pinned Lock (strict).
# Preserves `model = NULL` in `upgrade` mode ("all compatible models").
# repro_replay__cmip6_from_spec_lock {{{
repro_replay__cmip6_from_spec_lock <- function(
    spec,
    lock = NULL,
    mode = c("strict", "upgrade")
) {
    mode <- match.arg(mode)
    cm_spec <- if (is.list(spec) && is.list(spec$sources)) {
        spec$sources$cmip6
    } else {
        list()
    }
    if (!is.list(cm_spec)) {
        cm_spec <- list()
    }
    provider <- state__nonempty_chr1(cm_spec$provider, default = "cmip6")
    if (!identical(tolower(provider), "cmip6")) {
        cli::cli_abort("Unsupported climate provider: {.val {provider}}.")
    }

    locked_files <- if (is.list(lock) && is.list(lock$inputs)) {
        lock$inputs$cmip6_files
    } else {
        list()
    }

    extract_locked_vals <- function(field) {
        if (!length(locked_files)) {
            return(character())
        }
        vals <- vapply(
            locked_files,
            function(f) state__nonempty_chr1(f[[field]], default = ""),
            character(1L)
        )
        unique(vals[nzchar(vals)])
    }

    index_nodes <- repro_replay__str_or_map_from_spec(cm_spec$index_nodes)
    activity <- state__nonempty_chr1(cm_spec$activity, default = "ScenarioMIP")
    common <- if (!is.null(cm_spec$common)) isTRUE(cm_spec$common) else TRUE
    filters <- if (is.list(cm_spec$filters) && length(cm_spec$filters)) {
        repro_replay__json_simplify_atomic(cm_spec$filters)
    } else {
        list()
    }

    if (identical(mode, "strict") && length(locked_files)) {
        locked_models <- extract_locked_vals("source_id")
        locked_members <- extract_locked_vals("variant_label")
        locked_grids <- extract_locked_vals("grid_label")
        locked_exps <- setdiff(
            extract_locked_vals("experiment_id"),
            "historical"
        )
        spec_scenarios <- repro_replay__str_or_map_from_spec(cm_spec$scenarios)
        scenarios <- if (length(locked_exps)) {
            locked_exps
        } else {
            spec_scenarios
        }

        # Build per-variable frequency and table maps when unambiguous.
        var_ids <- extract_locked_vals("variable_id")
        freq_val <- repro_replay__str_or_map_from_spec(cm_spec$frequency)
        tbl_val <- repro_replay__str_or_map_from_spec(cm_spec$table)
        if (is.null(freq_val)) {
            freq_val <- repro_replay__locked_var_field_map(
                locked_files,
                "frequency",
                var_ids
            )
        }
        if (is.null(tbl_val)) {
            tbl_val <- repro_replay__locked_var_field_map(
                locked_files,
                "table_id",
                var_ids
            )
        }

        filters[c("latest", "replica", "data_node")] <- NULL
        return(shift_cmip6(
            model = if (length(locked_models)) {
                locked_models
            } else {
                repro_replay__json_simplify_atomic(cm_spec$model)
            },
            scenarios = scenarios,
            member = if (length(locked_members)) locked_members else NULL,
            grid = if (length(locked_grids) == 1L) locked_grids[[1L]] else NULL,
            frequency = freq_val,
            table = tbl_val,
            activity = activity,
            index_nodes = index_nodes,
            # Never filter by original data_node in strict mode so cross-node
            # replicas on any healthy data node are eligible for failover.
            data_node = NULL,
            filters = filters,
            common = common
        ))
    }

    # Upgrade mode / CLI: reconstruct directly from Spec intent, preserving
    # `model = NULL` as "all compatible models".
    model_arg <- cm_spec$model
    if (is.list(model_arg)) {
        model_arg <- repro_replay__json_simplify_atomic(model_arg)
    } else if (is.numeric(model_arg) && length(model_arg) == 1L) {
        model_arg <- as.integer(model_arg)
    }
    scenarios <- repro_replay__str_or_map_from_spec(cm_spec$scenarios)
    member <- repro_replay__str_or_map_from_spec(cm_spec$member)
    grid <- repro_replay__str_or_map_from_spec(cm_spec$grid)
    if (length(grid) > 1L) {
        grid <- grid[[1L]]
    }
    frequency <- repro_replay__str_or_map_from_spec(cm_spec$frequency)
    table <- repro_replay__str_or_map_from_spec(cm_spec$table)
    data_node <- repro_replay__str_or_map_from_spec(cm_spec$data_node)
    if (length(data_node) > 1L) {
        data_node <- data_node[[1L]]
    }

    shift_cmip6(
        model = model_arg,
        scenarios = scenarios,
        member = member,
        grid = grid,
        frequency = frequency,
        table = table,
        activity = activity,
        index_nodes = index_nodes,
        data_node = data_node,
        filters = filters,
        common = common
    )
}
# }}}

# Reconstruct `ShiftReferenceSpec` from `spec$reference`.
# repro_replay__reference_from_spec {{{
repro_replay__reference_from_spec <- function(spec) {
    ref <- if (is.list(spec)) spec$reference else NULL
    if (is.null(ref) || !is.list(ref)) {
        return(NULL)
    }
    mode_val <- state__nonempty_chr1(ref$mode, default = "historical")
    if (!mode_val %in% c("historical", "plan")) {
        cli::cli_abort(
            "Unsupported `reference$mode`: {.val {mode_val}}. Expected {.val historical} or {.val plan}."
        )
    }
    periods <- repro_replay__periods_from_spec(ref$periods)
    if (identical(mode_val, "plan")) {
        plan_ids <- repro_replay__str_or_map_from_spec(ref$plan_id)
        if (is.null(plan_ids)) {
            cli::cli_abort(
                "`reference$plan_id` is required when `reference$mode` is {.val plan}."
            )
        }
        return(shift_reference(
            plan_id = plan_ids,
            periods = periods,
            role = "model_historical"
        ))
    }
    extra <- list()
    if (!is.null(ref$experiment)) {
        extra$experiment <- as.character(ref$experiment)[[1L]]
    }
    if (!is.null(ref$activity)) {
        extra$activity <- as.character(ref$activity)[[1L]]
    }
    if (!is.null(ref$match)) {
        extra$match <- repro_replay__str_or_map_from_spec(ref$match)
    }
    if (is.list(ref$filters) && length(ref$filters)) {
        extra$filters <- repro_replay__json_simplify_atomic(ref$filters)
    }
    if (is.list(ref$options) && length(ref$options)) {
        extra$options <- repro_replay__json_simplify_atomic(ref$options)
    }
    if (is.list(periods)) {
        do.call(shift_reference, c(list(periods = periods), extra))
    } else {
        do.call(shift_reference, c(list(years = periods), extra))
    }
}
# }}}

# Reconstruct a `ShiftReanalysisSpec` from a Spec `reanalysis` source or
# `calibration` block, honoring `dataset` (`"era5"` / `"era6"`), `years` /
# `periods`, `product`, `variables`, `frequency`, `access`, and `options`.
# repro_replay__reanalysis_from_spec {{{
repro_replay__reanalysis_from_spec <- function(
    reanalysis,
    periods = NULL,
    include_variables = TRUE,
    include_frequency = TRUE
) {
    if (is.null(reanalysis) || !is.list(reanalysis)) {
        return(NULL)
    }
    checkmate::assert_flag(include_variables)
    checkmate::assert_flag(include_frequency)
    dataset <- tolower(state__nonempty_chr1(
        reanalysis$dataset,
        default = "era5"
    ))
    yrs_raw <- if (!is.null(reanalysis$years)) {
        reanalysis$years
    } else if (!is.null(reanalysis$periods)) {
        reanalysis$periods
    } else {
        periods
    }
    years <- repro_replay__years_from_periods(yrs_raw)
    if (!length(years)) {
        cli::cli_abort(
            "Reanalysis specification requires valid `years` or `periods`."
        )
    }
    product <- state__nonempty_chr1(
        reanalysis$product,
        default = "single_levels"
    )
    access <- state__nonempty_chr1(reanalysis$access, default = "auto")
    if (!access %in% c("auto", "arco", "cds")) {
        access <- "auto"
    }
    variables <- if (isTRUE(include_variables)) {
        repro_replay__str_or_map_from_spec(reanalysis$variables)
    } else {
        NULL
    }
    frequency <- if (isTRUE(include_frequency)) {
        repro_replay__str_or_map_from_spec(reanalysis$frequency)
    } else {
        NULL
    }
    opts <- if (is.list(reanalysis$options) && length(reanalysis$options)) {
        repro_replay__json_simplify_atomic(reanalysis$options)
    } else {
        list()
    }
    args <- c(
        list(
            years = years,
            product = product,
            variables = variables,
            frequency = frequency,
            access = access
        ),
        opts
    )
    if (identical(dataset, "era5")) {
        return(do.call(shift_era5, args))
    }
    if (identical(dataset, "era6")) {
        return(do.call(reanalysis__era6, args))
    }
    cli::cli_abort(
        "Unsupported reanalysis dataset {.val {dataset}}. Expected {.val era5} or {.val era6}."
    )
}
# }}}

# Reconstruct optional `calibration` (`ShiftReanalysisSpec` or `ShiftReferenceSpec`)
# from `spec$calibration`.
# repro_replay__calibration_from_spec {{{
repro_replay__calibration_from_spec <- function(spec) {
    cal <- if (is.list(spec)) spec$calibration else NULL
    if (is.null(cal) || !is.list(cal)) {
        return(NULL)
    }
    mode_val <- state__nonempty_chr1(cal$mode, default = "reanalysis")
    if (!mode_val %in% c("reanalysis", "plan")) {
        cli::cli_abort(
            "Unsupported `calibration$mode`: {.val {mode_val}}. Expected {.val reanalysis} or {.val plan}."
        )
    }
    if (identical(mode_val, "plan")) {
        plan_ids <- repro_replay__str_or_map_from_spec(cal$plan_id)
        if (is.null(plan_ids)) {
            cli::cli_abort(
                "`calibration$plan_id` is required when `calibration$mode` is {.val plan}."
            )
        }
        periods <- repro_replay__periods_from_spec(cal$periods)
        return(shift_reference(
            plan_id = plan_ids,
            periods = periods,
            role = "observed_reference"
        ))
    }
    repro_replay__reanalysis_from_spec(cal, periods = cal$periods)
}
# }}}

# Determine whether strict replay must enforce OPeNDAP-only acquisition (no
# silent HTTP fallback) based on Spec control/acquisition and Lock replicas.
# repro_replay__require_opendap {{{
repro_replay__require_opendap <- function(spec, lock, pipeline) {
    used_protos <- repro_replay__locked_cmip6_protocols(lock)

    if (identical(pipeline, "extract_cmip6")) {
        acq <- if (is.list(spec$sources) && is.list(spec$sources$cmip6)) {
            state__nonempty_chr1(spec$sources$cmip6$acquisition, default = NULL)
        } else {
            NULL
        }
        if (identical(acq, "opendap")) {
            return(TRUE)
        }
        if (acq %in% c("http", "auto")) {
            return(FALSE)
        }
        return(length(used_protos) > 0L && all(used_protos == "opendap"))
    }

    # future_epw
    spec_dl <- if (is.list(spec$control)) {
        state__nonempty_chr1(spec$control$download, default = NULL)
    } else {
        NULL
    }
    if (identical(spec_dl, "never")) {
        return(TRUE)
    }
    if (identical(spec_dl, "always")) {
        return(FALSE)
    }
    length(used_protos) > 0L && all(used_protos == "opendap")
}
# }}}

# Resolve the locked or spec-declared spatial extraction method.
# repro_replay__extraction_method {{{
repro_replay__extraction_method <- function(
    spec,
    lock,
    mode = c("strict", "upgrade")
) {
    mode <- match.arg(mode)
    if (identical(mode, "strict")) {
        # Prefer locked spatial neighborhood extraction_method (exact provenance).
        nbs <- if (is.list(lock$inputs)) {
            lock$inputs$spatial_neighborhoods
        } else {
            list()
        }
        if (length(nbs)) {
            em <- state__nonempty_chr1(
                nbs[[1L]]$extraction_method,
                default = NULL
            )
            if (!is.null(em)) {
                return(em)
            }
        }
        re_opts <- if (is.list(lock$resolved_execution)) {
            lock$resolved_execution$reanalysis_options
        } else {
            NULL
        }
        if (is.list(re_opts)) {
            em <- state__nonempty_chr1(
                re_opts$extraction_method,
                default = NULL
            )
            if (!is.null(em)) {
                return(em)
            }
        }
        re_in <- if (is.list(lock$inputs)) lock$inputs$reanalysis else NULL
        if (is.list(re_in)) {
            em <- state__nonempty_chr1(re_in$extraction_method, default = NULL)
            if (!is.null(em)) {
                return(em)
            }
        }
    }
    ctrl <- if (is.list(spec$control)) spec$control else list()
    state__nonempty_chr1(ctrl$extraction_method, default = "nearest")
}
# }}}

# Execute `future_epw` pipeline for `shift_replay()`.
# repro_replay__exec_future_epw {{{
repro_replay__exec_future_epw <- function(
    spec,
    lock,
    mode,
    dir,
    store,
    baselines = NULL,
    inputs = NULL,
    lock_dir = NULL,
    ui = shift_ui()
) {
    if (is.null(dir)) {
        cli::cli_abort(
            "{.arg dir} is required when replaying a {.val future_epw} workflow."
        )
    }
    dir_norm <- store_normalize_path(dir)
    store_norm <- repro_replay__resolve_store(dir = dir_norm, store = store)
    shift_path__validate_delivery_store_paths(dir_norm, store_norm)

    rebound_baselines <- repro_replay__rebind_baselines(
        spec = spec,
        lock = lock,
        baselines = baselines,
        mode = mode,
        lock_dir = lock_dir
    )
    sites_list <- repro_replay__sites_from_spec(
        spec = spec,
        lock = lock,
        baselines = rebound_baselines,
        mode = mode
    )
    sites <- if (length(sites_list) == 1L) sites_list[[1L]] else sites_list

    climate <- repro_replay__cmip6_from_spec_lock(spec, lock, mode = mode)
    periods <- repro_replay__periods_from_spec(spec$periods)
    transforms <- repro_replay__transforms_from_spec_lock(
        spec,
        lock,
        mode = mode
    )
    reference <- repro_replay__reference_from_spec(spec)
    calibration <- repro_replay__calibration_from_spec(spec)
    aggregate_spec <- repro_replay__aggregate_from_spec_lock(
        spec,
        lock,
        mode = mode
    )

    ctrl_spec <- if (is.list(spec$control)) spec$control else list()
    ext_method <- repro_replay__extraction_method(spec, lock, mode = mode)

    # Enforce strict local reanalysis asset verification and stage local ERA5
    # calibration stores/NetCDFs into `store_norm` when ERA5 calibration or
    # locked reanalysis provenance is present.
    has_reanalysis_cal <- S7::S7_inherits(calibration, ShiftReanalysisSpec) ||
        (is.list(lock) &&
            is.list(lock$inputs) &&
            is.list(lock$inputs$reanalysis))
    use_local_reanalysis <- FALSE
    if (isTRUE(has_reanalysis_cal) || !is.null(inputs)) {
        re_inputs_arg <- if (!is.null(inputs)) {
            inputs
        } else if (file.exists(reanalysis_store__db_path(store_norm))) {
            store_norm
        } else {
            NULL
        }
        rebound_re <- repro_replay__rebind_reanalysis_inputs(
            spec = spec,
            lock = lock,
            inputs = re_inputs_arg,
            mode = mode,
            lock_dir = lock_dir
        )
        if (identical(rebound_re$kind, "store")) {
            if (!identical(rebound_re$source_store, store_norm)) {
                repro_replay__copy_reanalysis_subdir(
                    rebound_re$source_store,
                    store_norm
                )
            }
            use_local_reanalysis <- TRUE
        } else if (identical(rebound_re$kind, "netcdf")) {
            re_prod <- if (S7::S7_inherits(calibration, ShiftReanalysisSpec)) {
                calibration@product
            } else {
                state__nonempty_chr1(
                    lock$inputs$reanalysis$product,
                    default = "single_levels"
                )
            }
            re_vars <- if (S7::S7_inherits(calibration, ShiftReanalysisSpec)) {
                calibration@variables
            } else {
                NULL
            }
            re_yrs <- if (S7::S7_inherits(calibration, ShiftReanalysisSpec)) {
                calibration@years
            } else {
                repro_replay__years_from_periods(spec$calibration$periods)
            }
            re_acc <- if (S7::S7_inherits(calibration, ShiftReanalysisSpec)) {
                calibration@access
            } else {
                "cds"
            }
            repro_replay__stage_reanalysis_netcdfs(
                nc_paths = rebound_re$data,
                sites = sites_list,
                years = re_yrs,
                product = re_prod,
                variables = re_vars,
                access = re_acc,
                extraction_method = ext_method,
                store = store_norm
            )
            use_local_reanalysis <- TRUE
        }
    }

    req_opendap <- identical(mode, "strict") &&
        repro_replay__require_opendap(spec, lock, pipeline = "future_epw")
    dl_policy <- if (isTRUE(req_opendap)) {
        "never"
    } else {
        state__nonempty_chr1(ctrl_spec$download, default = "auto")
    }
    out_layout <- state__nonempty_chr1(
        ctrl_spec$output_layout,
        default = "nested"
    )
    strict_flag <- if (!is.null(ctrl_spec$strict)) {
        isTRUE(ctrl_spec$strict)
    } else {
        TRUE
    }
    allow_partial_flag <- if (!is.null(ctrl_spec$allow_partial)) {
        isTRUE(ctrl_spec$allow_partial)
    } else {
        FALSE
    }

    control <- shift_control(
        strict = strict_flag,
        allow_partial = allow_partial_flag,
        download = dl_policy,
        resume = isTRUE(use_local_reanalysis),
        overwrite = !isTRUE(use_local_reanalysis),
        refresh = !isTRUE(use_local_reanalysis),
        extraction_method = ext_method,
        output_layout = out_layout,
        dry_run = FALSE,
        background = FALSE,
        write_lock = FALSE
    )

    run_fn <- function() {
        shift_epw_future(
            sites = sites,
            climate = climate,
            periods = periods,
            transform = transforms,
            dir = dir_norm,
            reference = reference,
            calibration = calibration,
            store = store_norm,
            control = control,
            ui = ui,
            aggregate = aggregate_spec
        )
    }

    result <- if (identical(mode, "strict")) {
        pin <- repro_replay__make_cmip6_pin(
            lock,
            require_opendap = req_opendap
        )
        shift_run__with_scope(list(cmip6_pin = pin), run_fn())
    } else {
        run_fn()
    }

    list(
        result = result,
        output_dir = dir_norm,
        store = store_norm
    )
}
# }}}

# Execute `extract_cmip6` pipeline for `shift_replay()`.
# repro_replay__exec_extract_cmip6 {{{
repro_replay__exec_extract_cmip6 <- function(
    spec,
    lock,
    mode,
    dir = NULL,
    store = NULL,
    ui = shift_ui()
) {
    store_norm <- repro_replay__resolve_store(dir = dir, store = store)
    sites <- repro_replay__sites_from_spec(spec, lock = lock, mode = mode)
    if (length(sites) == 1L) {
        sites <- sites[[1L]]
    }

    climate <- repro_replay__cmip6_from_spec_lock(spec, lock, mode = mode)
    cm_spec <- if (is.list(spec$sources)) spec$sources$cmip6 else list()
    variables <- repro_replay__str_or_map_from_spec(cm_spec$variables)
    if (is.null(variables) && is.list(lock$inputs$cmip6_files)) {
        variables <- unique(vapply(
            lock$inputs$cmip6_files,
            function(f) state__nonempty_chr1(f$variable_id, default = ""),
            character(1L)
        ))
        variables <- variables[nzchar(variables)]
    }

    # Build per-experiment years from spec$periods (handling historical if present).
    spec_periods <- repro_replay__periods_from_spec(spec$periods)
    years_arg <- spec_periods
    if (is.null(years_arg)) {
        cli::cli_abort("`extract_cmip6` Spec is missing `periods`.")
    }

    ext_method <- repro_replay__extraction_method(spec, lock, mode = mode)
    req_opendap <- identical(mode, "strict") &&
        repro_replay__require_opendap(spec, lock, pipeline = "extract_cmip6")

    spec_acq <- state__nonempty_chr1(cm_spec$acquisition, default = NULL)
    acq_arg <- if (isTRUE(req_opendap)) {
        "opendap"
    } else if (
        !is.null(spec_acq) && spec_acq %in% c("opendap", "auto", "http")
    ) {
        spec_acq
    } else {
        # Map `subset_blocks` or NULL to concrete acquisition protocol from lock.
        locked_protos <- repro_replay__locked_cmip6_protocols(lock)
        if (length(locked_protos) && all(locked_protos == "http")) {
            "http"
        } else if (length(locked_protos) && all(locked_protos == "opendap")) {
            "opendap"
        } else {
            "auto"
        }
    }

    run_fn <- function() {
        shift_extract(
            climate,
            sites = sites,
            years = years_arg,
            variables = variables,
            extraction_method = ext_method,
            overwrite = TRUE,
            resume = FALSE,
            store = store_norm,
            ui = ui,
            acquisition = acq_arg
        )
    }

    result <- if (identical(mode, "strict")) {
        pin <- repro_replay__make_cmip6_pin(
            lock,
            require_opendap = req_opendap
        )
        shift_run__with_scope(list(cmip6_pin = pin), run_fn())
    } else {
        run_fn()
    }

    list(
        result = result,
        output_dir = store_norm,
        store = store_norm
    )
}
# }}}

# Copy an existing `reanalysis/` subdirectory into a clean replay store so
# offline reanalysis replay recomputes extraction/calibration outputs without
# mutating the source store or issuing network calls.
# repro_replay__copy_reanalysis_subdir {{{
repro_replay__copy_reanalysis_subdir <- function(source_store, target_store) {
    src_re <- if (
        file.exists(file.path(
            source_store,
            "reanalysis",
            "reanalysis.duckdb"
        )) ||
            file.exists(file.path(
                source_store,
                "reanalysis",
                "manifest.duckdb"
            ))
    ) {
        file.path(source_store, "reanalysis")
    } else {
        source_store
    }
    dst_re <- file.path(target_store, "reanalysis")
    if (
        identical(
            store_normalize_path(src_re),
            store_normalize_path(dst_re)
        )
    ) {
        return(invisible(dst_re))
    }
    dir.create(dst_re, recursive = TRUE, showWarnings = FALSE)
    entries <- list.files(src_re, all.files = FALSE, full.names = TRUE)
    for (ent in entries) {
        file.copy(ent, dst_re, recursive = TRUE, overwrite = TRUE)
    }
    invisible(dst_re)
}
# }}}

# Stage verified local ERA5 NetCDF file(s) into a replay store so downstream
# `shift_extract()` or ERA5-calibrated `shift_epw_future()` runs read cached
# hourly UTC series without network calls.
# repro_replay__stage_reanalysis_netcdfs {{{
repro_replay__stage_reanalysis_netcdfs <- function(
    nc_paths,
    sites,
    years,
    product,
    variables,
    access,
    extraction_method,
    store
) {
    req_vars <- state__coalesce(
        variables,
        REANALYSIS_STORE_DEFAULT_VARIABLES
    )
    raw_vars <- era5__source_variables(req_vars, product)
    ingest_access <- if (access %in% c("cds", "arco")) access else "cds"
    for (s in sites) {
        for (yr in years) {
            nc_p <- if (length(nc_paths) == 1L) {
                nc_paths[[1L]]
            } else {
                yr_hit <- nc_paths[grepl(
                    sprintf("(^|[^0-9])%04d([^0-9]|$)", yr),
                    basename(nc_paths)
                )]
                if (length(yr_hit)) yr_hit[[1L]] else nc_paths[[1L]]
            }
            nc_sha <- repro__sha256_file(nc_p)
            for (rv in raw_vars) {
                rd <- reanalysis_store__read_raw_netcdf(
                    nc_p,
                    rv,
                    s,
                    extraction_method
                )
                tag <- paste0("replay-", rv, "-", yr)
                asset_row <- data.frame(
                    asset_id = reanalysis_store__asset_id(
                        product,
                        ingest_access,
                        rv,
                        tag
                    ),
                    product = product,
                    access = ingest_access,
                    variable_id = rv,
                    site_key = reanalysis_store__site_key(s@lat, s@lon),
                    year_start = as.integer(yr),
                    year_end = as.integer(yr),
                    request_hash = tag,
                    path = basename(nc_p),
                    sha256 = nc_sha,
                    bytes = as.numeric(file.size(nc_p)),
                    created_at = state__now_utc(),
                    stringsAsFactors = FALSE
                )
                reanalysis_store__ingest_series(
                    store = store,
                    site = s,
                    variable_id = rv,
                    years = as.integer(yr),
                    field_data = rd$data,
                    units = rd$units,
                    product = product,
                    access = ingest_access,
                    extraction_method = extraction_method,
                    asset_rows = asset_row,
                    asset_sha256 = nc_sha,
                    overwrite = TRUE,
                    grid_sources = rd$grid_sources
                )
            }
        }
    }
    invisible(store)
}
# }}}

# Execute `extract_era5` pipeline for `shift_replay()`.
# repro_replay__exec_extract_era5 {{{
repro_replay__exec_extract_era5 <- function(
    spec,
    lock,
    mode,
    dir = NULL,
    store = NULL,
    inputs = NULL,
    lock_dir = NULL,
    ui = shift_ui()
) {
    store_norm <- repro_replay__resolve_store(dir = dir, store = store)
    sites <- repro_replay__sites_from_spec(spec, lock = lock, mode = mode)
    re_spec <- if (is.list(spec$sources)) spec$sources$reanalysis else list()
    era_spec <- repro_replay__reanalysis_from_spec(
        re_spec,
        periods = spec$periods
    )
    ext_method <- repro_replay__extraction_method(spec, lock, mode = mode)

    re_inputs_arg <- if (!is.null(inputs)) {
        inputs
    } else if (file.exists(reanalysis_store__db_path(store_norm))) {
        store_norm
    } else {
        NULL
    }
    rebound <- repro_replay__rebind_reanalysis_inputs(
        spec = spec,
        lock = lock,
        inputs = re_inputs_arg,
        mode = mode,
        lock_dir = lock_dir
    )

    use_local_cached <- FALSE
    if (identical(rebound$kind, "store")) {
        if (!identical(rebound$source_store, store_norm)) {
            repro_replay__copy_reanalysis_subdir(
                rebound$source_store,
                store_norm
            )
        }
        use_local_cached <- TRUE
    } else if (identical(rebound$kind, "netcdf")) {
        repro_replay__stage_reanalysis_netcdfs(
            nc_paths = rebound$data,
            sites = sites,
            years = era_spec@years,
            product = era_spec@product,
            variables = era_spec@variables,
            access = era_spec@access,
            extraction_method = ext_method,
            store = store_norm
        )
        use_local_cached <- TRUE
    }

    sites_arg <- if (length(sites) == 1L) sites[[1L]] else sites

    # When local NetCDF/store slices were staged into a fresh replay store,
    # pass `overwrite = FALSE, resume = TRUE` so `reanalysis_store__acquire()`
    # reads the staged series without network calls while computing fresh
    # extracted outputs in `store_norm`.
    result <- shift_extract(
        era_spec,
        sites = sites_arg,
        extraction_method = ext_method,
        overwrite = !isTRUE(use_local_cached),
        resume = isTRUE(use_local_cached),
        store = store_norm,
        ui = ui
    )

    list(
        result = result,
        output_dir = store_norm,
        store = store_norm
    )
}
# }}}

# Execute `reanalysis_epw` pipeline for `shift_replay()`.
# repro_replay__exec_reanalysis_epw {{{
repro_replay__exec_reanalysis_epw <- function(
    spec,
    lock,
    mode,
    dir,
    store = NULL,
    inputs = NULL,
    lock_dir = NULL,
    ui = shift_ui()
) {
    if (is.null(dir)) {
        cli::cli_abort(
            "{.arg dir} is required when replaying a {.val reanalysis_epw} workflow."
        )
    }
    dir_norm <- store_normalize_path(dir)
    store_norm <- if (!is.null(store)) {
        store_normalize_path(store)
    } else {
        repro_replay__resolve_store(dir = dir_norm, store = NULL)
    }

    re_inputs_arg <- if (!is.null(inputs)) {
        inputs
    } else if (file.exists(reanalysis_store__db_path(store_norm))) {
        store_norm
    } else {
        NULL
    }
    rebound <- repro_replay__rebind_reanalysis_inputs(
        spec = spec,
        lock = lock,
        inputs = re_inputs_arg,
        mode = mode,
        lock_dir = lock_dir
    )
    if (identical(rebound$kind, "store")) {
        if (
            is.null(store) &&
                file.exists(reanalysis_store__db_path(rebound$source_store))
        ) {
            store_norm <- rebound$source_store
        } else if (!identical(rebound$source_store, store_norm)) {
            repro_replay__copy_reanalysis_subdir(
                rebound$source_store,
                store_norm
            )
        }
    }

    sites <- repro_replay__sites_from_spec(spec, lock = lock, mode = mode)
    re_spec <- if (is.list(spec$sources)) spec$sources$reanalysis else list()
    # `shift_epw_reanalysis()` requires `variables = NULL` and `frequency = NULL`.
    era_spec <- repro_replay__reanalysis_from_spec(
        re_spec,
        periods = spec$periods,
        include_variables = FALSE,
        include_frequency = FALSE
    )

    re_opts <- if (
        identical(mode, "strict") &&
            is.list(lock$resolved_execution) &&
            is.list(lock$resolved_execution$reanalysis_options)
    ) {
        lock$resolved_execution$reanalysis_options
    } else if (is.list(spec$control)) {
        spec$control
    } else {
        list()
    }
    leap_day <- state__nonempty_chr1(re_opts$leap_day, default = "drop")
    start_day <- state__nonempty_chr1(re_opts$start_day, default = "calendar")
    precipitation <- state__nonempty_chr1(
        re_opts$precipitation,
        default = "total_water_equivalent"
    )
    ext_method <- repro_replay__extraction_method(spec, lock, mode = mode)

    raw_elev_src <- state__coalesce(
        if (identical(mode, "strict") && is.list(lock$inputs$reanalysis)) {
            state__nonempty_chr1(
                lock$inputs$reanalysis$elevation_source,
                default = NULL
            )
        } else {
            NULL
        },
        if (is.list(spec$control)) {
            state__nonempty_chr1(spec$control$elevation_source, default = NULL)
        } else {
            NULL
        }
    )
    elev_src <- if (
        !is.null(raw_elev_src) &&
            raw_elev_src %in% c("era5_geopotential", "explicit")
    ) {
        raw_elev_src
    } else {
        has_explicit <- all(vapply(
            sites,
            function(s) !is.null(s@metadata$elevation),
            logical(1L)
        ))
        if (isTRUE(has_explicit)) "explicit" else "era5_geopotential"
    }

    sites_arg <- if (length(sites) == 1L) sites[[1L]] else sites
    result <- shift_epw_reanalysis(
        source = era_spec,
        sites = sites_arg,
        dir = dir_norm,
        data = rebound$data,
        leap_day = leap_day,
        start_day = start_day,
        precipitation = precipitation,
        resume = FALSE,
        extraction_method = ext_method,
        store = store_norm,
        elevation_source = elev_src
    )

    list(
        result = result,
        output_dir = dir_norm,
        store = store_norm
    )
}
# }}}

# Execute `aggregate_epw` pipeline for `shift_replay()`.
# repro_replay__exec_aggregate_epw {{{
repro_replay__exec_aggregate_epw <- function(
    spec,
    lock,
    mode,
    dir,
    inputs = NULL,
    lock_dir = NULL,
    ui = shift_ui()
) {
    if (is.null(dir)) {
        cli::cli_abort(
            "{.arg dir} is required when replaying an {.val aggregate_epw} workflow."
        )
    }
    dir_norm <- store_normalize_path(dir)
    rebound_dt <- repro_replay__rebind_input_epws(
        spec = spec,
        lock = lock,
        inputs = inputs,
        mode = mode,
        lock_dir = lock_dir
    )

    method_spec <- repro_replay__aggregate_from_spec_lock(
        spec,
        lock,
        mode = mode
    )
    if (is.null(method_spec)) {
        cli::cli_abort(
            "`aggregate_epw` replay requires a valid `aggregate` specification."
        )
    }

    site_ids <- unique(rebound_dt$site_id)
    result <- shift_epw_aggregate(
        x = rebound_dt,
        method = method_spec,
        dir = dir_norm,
        sites = site_ids,
        overwrite = TRUE,
        resume = FALSE,
        ui = ui
    )

    list(
        result = result,
        output_dir = dir_norm,
        store = NULL
    )
}
# }}}

# Dispatch replay execution across all 5 native pipeline identifiers.
# repro_replay__execute_pipeline {{{
repro_replay__execute_pipeline <- function(
    pipeline,
    spec,
    lock,
    mode = c("strict", "upgrade"),
    dir = NULL,
    store = NULL,
    baselines = NULL,
    inputs = NULL,
    lock_dir = NULL,
    ui = shift_ui()
) {
    mode <- match.arg(mode)
    switch(
        pipeline,
        future_epw = repro_replay__exec_future_epw(
            spec = spec,
            lock = lock,
            mode = mode,
            dir = dir,
            store = store,
            baselines = baselines,
            inputs = inputs,
            lock_dir = lock_dir,
            ui = ui
        ),
        extract_cmip6 = repro_replay__exec_extract_cmip6(
            spec = spec,
            lock = lock,
            mode = mode,
            dir = dir,
            store = store,
            ui = ui
        ),
        extract_era5 = repro_replay__exec_extract_era5(
            spec = spec,
            lock = lock,
            mode = mode,
            dir = dir,
            store = store,
            inputs = inputs,
            lock_dir = lock_dir,
            ui = ui
        ),
        reanalysis_epw = repro_replay__exec_reanalysis_epw(
            spec = spec,
            lock = lock,
            mode = mode,
            dir = dir,
            store = store,
            inputs = inputs,
            lock_dir = lock_dir,
            ui = ui
        ),
        aggregate_epw = repro_replay__exec_aggregate_epw(
            spec = spec,
            lock = lock,
            mode = mode,
            dir = dir,
            inputs = inputs,
            lock_dir = lock_dir,
            ui = ui
        ),
        cli::cli_abort("Unsupported replay pipeline: {.val {pipeline}}.")
    )
}
# }}}

# vim: fdm=marker :
