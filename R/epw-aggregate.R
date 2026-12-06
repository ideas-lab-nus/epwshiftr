#' @include epw-file.R epw-physics.R shift-stage.R
NULL

# Shared Multi-Year EPW TMY Aggregator Engine
#
# Implements ISO 15927-4 ("tmy") and Sandia / Wilcox & Marion 2008 ("tmy3")
# multi-year EPW aggregation with Finkelstein-Schafer ranking, secondary
# tie-breaking / persistence screening, smooth month-boundary blending,
# ASHRAE thermodynamic closure, EPW header recalculation, and content-addressed
# receipt caching.

EPW_AGG__METHODS <- c("tmy", "tmy3")

EPW_AGG__MONTH_DAYS <- c(
    31L,
    28L,
    31L,
    30L,
    31L,
    30L,
    31L,
    31L,
    30L,
    31L,
    30L,
    31L
)

EPW_AGG__MONTH_HOURS <- EPW_AGG__MONTH_DAYS * 24L

EPW_AGG__TMY_DEFAULT_WEIGHTS <- c(
    dry_bulb_temperature = 1 / 3,
    relative_humidity = 1 / 3,
    global_horizontal_radiation = 1 / 3
)

EPW_AGG__TMY3_DEFAULT_WEIGHTS <- c(
    dry_bulb_max = 1 / 20,
    dry_bulb_min = 1 / 20,
    dry_bulb_mean = 2 / 20,
    dew_point_max = 1 / 20,
    dew_point_min = 1 / 20,
    dew_point_mean = 2 / 20,
    wind_speed_max = 1 / 20,
    wind_speed_mean = 1 / 20,
    global_horizontal_radiation = 5 / 20,
    direct_normal_radiation = 5 / 20
)

EPW_AGG__SMOOTH_FIELDS <- c(
    "dry_bulb_temperature",
    "dew_point_temperature",
    "atmospheric_pressure",
    "wind_speed"
)

EPW_AGG__RECEIPT_SCHEMA <- "epwshiftr-epw-aggregate-receipt-1"

# Return canonical default weights for a supported aggregation method.
# epw_agg__default_weights {{{
epw_agg__default_weights <- function(method) {
    switch(
        method,
        tmy = EPW_AGG__TMY_DEFAULT_WEIGHTS,
        tmy3 = EPW_AGG__TMY3_DEFAULT_WEIGHTS,
        cli::cli_abort("Unsupported aggregation method: {.val {method}}.")
    )
}
# }}}

# Validate and normalize aggregation weights against the method's allowed
# daily index keys so callers can supply either unnormalized ratios or exact
# probabilities.
# epw_agg__normalize_weights {{{
epw_agg__normalize_weights <- function(method, weights = NULL) {
    defaults <- epw_agg__default_weights(method)
    if (is.null(weights)) {
        return(defaults)
    }
    if (!is.numeric(weights) || !length(weights)) {
        cli::cli_abort(
            "`weights` must be NULL or a non-empty named non-negative numeric vector."
        )
    }
    nms <- names(weights)
    if (
        is.null(nms) ||
            anyNA(nms) ||
            any(!nzchar(nms)) ||
            anyDuplicated(nms)
    ) {
        cli::cli_abort(
            "`weights` must have unique, non-empty index names."
        )
    }
    if (anyNA(weights) || any(!is.finite(weights)) || any(weights < 0)) {
        cli::cli_abort(
            "`weights` must contain only finite non-negative numbers."
        )
    }
    allowed <- names(defaults)
    unknown <- setdiff(nms, allowed)
    if (length(unknown)) {
        cli::cli_abort(c(
            "Unknown weight index name{?s} for method {.val {method}}: {.val {unknown}}.",
            "i" = "Allowed indices: {.val {allowed}}."
        ))
    }
    total <- collapse::fsum(as.numeric(weights))
    if (!is.finite(total) || total <= 0) {
        cli::cli_abort("`weights` must sum to a strictly positive value.")
    }
    out <- as.numeric(weights) / total
    names(out) <- nms
    out
}
# }}}

# Validate one EpwAggregateSpec instance across construction and mutation.
# epw_agg__spec_error {{{
epw_agg__spec_error <- function(self) {
    if (
        length(self@method) != 1L ||
            is.na(self@method) ||
            !self@method %in% EPW_AGG__METHODS
    ) {
        return("`method` must be one of `tmy` or `tmy3`.")
    }
    if (
        length(self@boundary_smoothing_hours) != 1L ||
            is.na(self@boundary_smoothing_hours) ||
            self@boundary_smoothing_hours < 0L ||
            self@boundary_smoothing_hours > 24L
    ) {
        return("`boundary_smoothing_hours` must be an integer in 0:24.")
    }
    w <- self@weights
    nms <- names(w)
    if (
        !length(w) ||
            is.null(nms) ||
            anyNA(nms) ||
            any(!nzchar(nms)) ||
            anyDuplicated(nms) ||
            anyNA(w) ||
            any(!is.finite(w)) ||
            any(w < 0)
    ) {
        return(
            "`weights` must be a non-empty uniquely named non-negative finite numeric vector."
        )
    }
    allowed <- names(epw_agg__default_weights(self@method))
    if (any(!nms %in% allowed)) {
        return(sprintf(
            "`weights` contains unsupported index name(s) for method `%s`.",
            self@method
        ))
    }
    total <- collapse::fsum(as.numeric(w))
    if (!is.finite(total) || abs(total - 1) > 1e-8) {
        return("`weights` must be normalized to sum to 1.")
    }
    opts <- self@options
    if (
        length(opts) &&
            (is.null(names(opts)) ||
                anyNA(names(opts)) ||
                any(!nzchar(names(opts))) ||
                anyDuplicated(names(opts)))
    ) {
        return("`options` must be a uniquely named list.")
    }
    NULL
}
# }}}

# Internal S7 specification for multi-year EPW aggregation. Extensible via
# `options` so future Phase 3 methods can reuse the same contract cleanly.
# EpwAggregateSpec {{{
EpwAggregateSpec <- S7::new_class(
    "EpwAggregateSpec",
    parent = S7::S7_object,
    properties = list(
        method = S7::new_property(S7::class_character),
        weights = S7::new_property(S7::class_numeric),
        boundary_smoothing_hours = S7::new_property(S7::class_integer),
        options = S7::new_property(S7::class_list, default = list())
    ),
    validator = epw_agg__spec_error
)
# }}}

# Print a concise summary of an EPW aggregation specification (method,
# boundary smoothing width, normalized weights, and optional parameters).
# S7::method(print, EpwAggregateSpec) {{{
S7::method(print, EpwAggregateSpec) <- function(x, ...) {
    method_label <- switch(
        x@method,
        tmy = "tmy (ISO 15927-4)",
        tmy3 = "tmy3 (Sandia / Wilcox & Marion 2008)",
        x@method
    )
    smoothing_label <- if (x@boundary_smoothing_hours == 0L) {
        "disabled (0 hours)"
    } else {
        sprintf("%d hours per side", x@boundary_smoothing_hours)
    }
    weights_label <- paste(
        sprintf("%s=%.3f", names(x@weights), x@weights),
        collapse = ", "
    )
    facts <- list(
        "Method" = method_label,
        "Boundary smoothing" = smoothing_label,
        "Weights" = weights_label
    )
    if (length(x@options)) {
        facts[["Options"]] <- paste(names(x@options), collapse = ", ")
    }
    esg__print_header("EPW Aggregation Spec")
    esg__print_facts(facts)
    invisible(x)
}
# }}}

#' Configure a multi-year EPW aggregation method
#'
#' Construct a validated specification for [shift_epw_aggregate()] describing
#' how multiple annual EPW files are synthesized into a single Typical
#' Meteorological Year (TMY) EPW file.
#'
#' @param method Aggregation algorithm:
#'   * `"tmy"`: ISO 15927-4 test reference year selection using equally weighted
#'     daily mean dry-bulb temperature, daily mean relative humidity, and daily
#'     total global horizontal radiation, with monthly mean wind speed deviation
#'     as the secondary tie-breaker among the top 3 candidates per month.
#'   * `"tmy3"`: Sandia / Wilcox & Marion (2008) TMY3 selection using the
#'     standard 10-index Finkelstein-Schafer weighting and dry-bulb / GHI
#'     persistence screening among the top 5 candidates per month.
#' @param weights Optional named non-negative numeric vector of daily index
#'   weights summing to a strictly positive value (automatically normalized to
#'   sum to 1). Leave `NULL` to use the standard method defaults.
#' @param boundary_smoothing_hours Number of hours on each side of every month
#'   boundary (including December 31 to January 1) blended with a smooth cosine
#'   taper (`0L:24L`, default `6L`). Set to `0L` to disable boundary smoothing.
#' @param ... Optional named method extension parameters stored in the
#'   specification.
#'
#' @return An `EpwAggregateSpec` specification object.
#' @export
# epw_aggregate {{{
epw_aggregate <- function(
    method = c("tmy", "tmy3"),
    weights = NULL,
    boundary_smoothing_hours = 6L,
    ...
) {
    method <- match.arg(method)
    checkmate::assert_int(boundary_smoothing_hours, lower = 0L, upper = 24L)
    norm_weights <- epw_agg__normalize_weights(method, weights)
    options <- list(...)
    if (length(options)) {
        nms <- names(options)
        if (
            is.null(nms) ||
                anyNA(nms) ||
                any(!nzchar(nms)) ||
                anyDuplicated(nms)
        ) {
            cli::cli_abort("Additional `...` options must be uniquely named.")
        }
    }
    EpwAggregateSpec(
        method = method,
        weights = norm_weights,
        boundary_smoothing_hours = as.integer(boundary_smoothing_hours),
        options = options
    )
}
# }}}

# Normalize a `sites` argument to either NULL or a unique non-empty character
# vector of site identifiers.
# epw_agg__resolve_site_filter {{{
epw_agg__resolve_site_filter <- function(sites) {
    if (is.null(sites)) {
        return(NULL)
    }
    if (S7::S7_inherits(sites, ShiftSite)) {
        return(sites@id)
    }
    if (S7::S7_inherits(sites, ShiftSites)) {
        return(collapse::funique(names(sites)))
    }
    if (is.list(sites)) {
        ids <- unlist(
            lapply(sites, function(item) {
                if (S7::S7_inherits(item, ShiftSite)) {
                    return(item@id)
                }
                if (S7::S7_inherits(item, ShiftSites)) {
                    return(names(item))
                }
                checkmate::assert_string(item, min.chars = 1L)
                item
            }),
            use.names = FALSE
        )
        return(collapse::funique(ids))
    }
    checkmate::assert_character(
        sites,
        min.len = 1L,
        any.missing = FALSE,
        min.chars = 1L
    )
    collapse::funique(as.character(sites))
}
# }}}

# Extract a fallback site label from an EPW LOCATION header.
# epw_agg__infer_site_from_epw {{{
epw_agg__infer_site_from_epw <- function(path) {
    loc <- tryCatch(epw_file_read(path)$location(), error = function(e) NULL)
    city <- if (!is.null(loc) && !is.null(loc$city)) {
        trimws(as.character(loc$city[[1L]]))
    } else {
        ""
    }
    if (nzchar(city) && !is.na(city)) {
        city
    } else {
        "site"
    }
}
# }}}

# Validate that all candidate EPW file paths exist and return Windows-normalized
# absolute paths.
# epw_agg__normalize_paths {{{
epw_agg__normalize_paths <- function(paths) {
    paths <- as.character(paths)
    if (!length(paths) || anyNA(paths) || any(!nzchar(paths))) {
        cli::cli_abort("EPW file paths must be non-empty character strings.")
    }
    expanded <- path.expand(paths)
    missing <- !file.exists(expanded)
    if (any(missing)) {
        cli::cli_abort(
            "EPW input file{?s} not found: {.path {paths[missing]}}."
        )
    }
    normalizePath(expanded, winslash = "/", mustWork = TRUE)
}
# }}}

# Resolve one of the supported input shapes (ShiftOutputs/ShiftBatch/ShiftRun,
# data.frame/data.table, character vector, or named list of character vectors)
# into a list of standardized aggregation groups.
# epw_agg__resolve_groups {{{
epw_agg__resolve_groups <- function(x, sites = NULL) {
    site_filter <- epw_agg__resolve_site_filter(sites)

    if (
        S7::S7_inherits(x, ShiftStage) ||
            S7::S7_inherits(x, ShiftBatch)
    ) {
        tbl <- data.table::copy(data.table::as.data.table(shift_outputs(
            x,
            refresh = FALSE
        )))
        if (!nrow(tbl)) {
            cli::cli_abort("No EPW outputs were found in `x`.")
        }
        is_batch <- S7::S7_inherits(x, ShiftBatch)
        child_store_paths <- NULL
        if (is_batch) {
            child_map <- vapply(
                x@meta$children,
                function(ch) ch@store_path,
                character(1L)
            )
            if (
                "child_key" %in%
                    names(tbl) &&
                    length(child_map) &&
                    all(as.character(tbl$child_key) %in% names(child_map))
            ) {
                child_store_paths <- unname(child_map[as.character(
                    tbl$child_key
                )])
            } else if (
                !is.null(x@meta$manifest) &&
                    "store" %in% names(x@meta$manifest) &&
                    "child_key" %in% names(tbl) &&
                    "child_key" %in% names(x@meta$manifest)
            ) {
                m_idx <- match(
                    as.character(tbl$child_key),
                    as.character(x@meta$manifest$child_key)
                )
                child_store_paths <- as.character(x@meta$manifest$store[m_idx])
            }
        }
        store_path <- if (!is_batch && S7::S7_inherits(x, ShiftStage)) {
            x@store_path
        } else {
            NULL
        }
        # Prefer materialized export_path when present and valid, then epw/path.
        path_vec <- rep.int(NA_character_, nrow(tbl))
        for (col in c("export_path", "epw", "output_path", "path")) {
            if (!col %in% names(tbl)) {
                next
            }
            cand <- as.character(tbl[[col]])
            fill <- is.na(path_vec) & !is.na(cand) & nzchar(cand)
            if (any(fill)) {
                resolved <- cand[fill]
                if (identical(col, "path")) {
                    if (!is.null(child_store_paths)) {
                        roots <- child_store_paths[fill]
                        resolved <- vapply(
                            seq_along(resolved),
                            function(k) {
                                if (!is.na(roots[[k]]) && nzchar(roots[[k]])) {
                                    store_abs_path(
                                        resolved[[k]],
                                        root = roots[[k]]
                                    )
                                } else {
                                    resolved[[k]]
                                }
                            },
                            character(1L)
                        )
                    } else if (!is.null(store_path)) {
                        resolved <- vapply(
                            resolved,
                            function(p) store_abs_path(p, root = store_path),
                            character(1L)
                        )
                    }
                }
                path_vec[fill] <- resolved
            }
        }
        data.table::set(tbl, j = "epw", value = path_vec)
        if (!"site" %in% names(tbl)) {
            if ("site_id" %in% names(tbl)) {
                data.table::set(
                    tbl,
                    j = "site",
                    value = as.character(tbl$site_id)
                )
            } else if (
                S7::S7_inherits(x, ShiftStage) &&
                    !is.null(x@meta$site_id)
            ) {
                data.table::set(
                    tbl,
                    j = "site",
                    value = rep.int(
                        as.character(x@meta$site_id[[1L]]),
                        nrow(tbl)
                    )
                )
            }
        }
        x <- tbl
    }

    if (is.character(x)) {
        paths <- epw_agg__normalize_paths(x)
        if (!is.null(site_filter) && length(site_filter) != 1L) {
            cli::cli_abort(
                "When `x` is a character vector of EPW paths, `sites` must be NULL or a single site identifier."
            )
        }
        site_id <- if (!is.null(site_filter)) {
            site_filter[[1L]]
        } else {
            epw_agg__infer_site_from_epw(paths[[1L]])
        }
        return(list(list(
            site = site_id,
            group_key = site_id,
            paths = paths,
            years = rep.int(NA_integer_, length(paths)),
            identity = list()
        )))
    }

    if (is.data.frame(x)) {
        tbl <- data.table::copy(data.table::as.data.table(x))
        if (!nrow(tbl)) {
            cli::cli_abort("Input table `x` has no rows.")
        }
        path_col <- intersect(
            c("epw", "export_path", "output_path", "path"),
            names(tbl)
        )
        if (!length(path_col)) {
            cli::cli_abort(
                "Input data frame `x` must contain an `epw` (or `path`) column."
            )
        }
        epw_col <- path_col[[1L]]
        if ("status" %in% names(tbl)) {
            ok_status <- tolower(as.character(tbl$status)) %in%
                c("complete", "completed", "ok", "written")
            tbl <- tbl[ok_status]
            if (!nrow(tbl)) {
                cli::cli_abort(
                    "Input table `x` has no rows with a complete status."
                )
            }
        }
        epw_vals <- as.character(tbl[[epw_col]])
        valid_epw <- !is.na(epw_vals) & nzchar(epw_vals)
        tbl <- tbl[valid_epw]
        if (!nrow(tbl)) {
            cli::cli_abort("Input table `x` contains no valid EPW paths.")
        }
        norm_paths <- epw_agg__normalize_paths(tbl[[epw_col]])
        data.table::set(tbl, j = ".epw_norm", value = norm_paths)

        site_col <- intersect(c("site", "site_id"), names(tbl))
        if (length(site_col)) {
            site_vals <- as.character(tbl[[site_col[[1L]]]])
        } else if (!is.null(site_filter) && length(site_filter) == 1L) {
            site_vals <- rep.int(site_filter[[1L]], nrow(tbl))
        } else {
            site_vals <- rep.int(
                epw_agg__infer_site_from_epw(norm_paths[[1L]]),
                nrow(tbl)
            )
        }
        data.table::set(tbl, j = ".site", value = site_vals)

        if (!is.null(site_filter)) {
            tbl <- tbl[tbl[[".site"]] %in% site_filter]
            if (!nrow(tbl)) {
                cli::cli_abort(
                    "No EPW rows matched requested `sites`: {.val {site_filter}}."
                )
            }
        }

        id_candidates <- c(
            "source_id",
            "experiment_id",
            "variant_label",
            "grid_label",
            "period",
            "transform_method",
            "method",
            "scale",
            "reconstruction"
        )
        id_cols <- intersect(id_candidates, names(tbl))
        id_cols <- id_cols[vapply(
            id_cols,
            function(col) {
                any(!is.na(tbl[[col]]) & nzchar(as.character(tbl[[col]])))
            },
            logical(1L)
        )]
        if (all(c("transform_method", "method") %in% id_cols)) {
            id_cols <- setdiff(id_cols, "method")
        }
        # When `period` holds 4-digit annual labels (such as "2041", "2042", ...
        # from `shift_epw_future(..., periods = 2041:2060)`) with at most one
        # row per (site, model, scenario, member, grid_label, transform_method,
        # period), treat `period` as the annual-year axis rather than a
        # separate aggregation group so those annual EPWs aggregate together.
        # Named multi-year periods (e.g. "2050s" vs "2080s") stay distinct.
        is_annual_period <- FALSE
        if ("period" %in% id_cols) {
            p_chr <- trimws(as.character(tbl[["period"]]))
            non_empty_p <- p_chr[!is.na(p_chr) & nzchar(p_chr)]
            if (
                length(non_empty_p) &&
                    all(grepl("^[0-9]{4}$", non_empty_p))
            ) {
                g_period <- collapse::GRP(
                    collapse::get_vars(tbl, c(".site", id_cols)),
                    sort = FALSE,
                    return.groups = FALSE,
                    return.order = FALSE
                )
                if (all(g_period$group.sizes <= 1L)) {
                    id_cols <- setdiff(id_cols, "period")
                    is_annual_period <- TRUE
                }
            }
        }
        group_cols <- c(".site", id_cols)

        g <- collapse::GRP(
            collapse::get_vars(tbl, group_cols),
            sort = FALSE,
            return.groups = TRUE,
            return.order = FALSE
        )
        idx_list <- collapse::gsplit(seq_len(nrow(tbl)), g, use.g.names = FALSE)
        groups <- vector("list", length(idx_list))
        for (i in seq_along(idx_list)) {
            rows <- collapse::ss(tbl, idx_list[[i]], check = FALSE)
            site_i <- as.character(rows[[".site"]][[1L]])
            identity <- list()
            key_parts <- character(1L + length(id_cols))
            key_parts[[1L]] <- site_i
            kp_len <- 1L
            for (col in id_cols) {
                val <- state__chr1(rows[[col]][[1L]], default = NA_character_)
                id_name <- if (identical(col, "method")) {
                    "transform_method"
                } else {
                    col
                }
                identity[[id_name]] <- val
                if (!is.na(val) && nzchar(val)) {
                    kp_len <- kp_len + 1L
                    key_parts[[kp_len]] <- val
                }
            }
            key_parts <- key_parts[seq_len(kp_len)]
            years_i <- if ("year" %in% names(rows)) {
                suppressWarnings(as.integer(rows[["year"]]))
            } else {
                rep.int(NA_integer_, nrow(rows))
            }
            if (isTRUE(is_annual_period) && anyNA(years_i)) {
                p_years <- suppressWarnings(as.integer(trimws(as.character(
                    rows[["period"]]
                ))))
                fill_yr <- is.na(years_i) & !is.na(p_years)
                years_i[fill_yr] <- p_years[fill_yr]
            }
            groups[[i]] <- list(
                site = site_i,
                group_key = paste(key_parts, collapse = "-"),
                paths = rows[[".epw_norm"]],
                years = years_i,
                identity = identity
            )
        }
        return(groups)
    }

    if (is.list(x)) {
        nms <- names(x)
        if (
            !length(x) ||
                is.null(nms) ||
                anyNA(nms) ||
                any(!nzchar(nms)) ||
                anyDuplicated(nms)
        ) {
            cli::cli_abort(
                "A list supplied to `x` must be a non-empty uniquely named list of EPW path vectors."
            )
        }
        selected <- if (is.null(site_filter)) {
            nms
        } else {
            intersect(nms, site_filter)
        }
        if (!length(selected)) {
            cli::cli_abort(
                "No list entries matched requested `sites`: {.val {site_filter}}."
            )
        }
        groups <- vector("list", length(selected))
        for (i in seq_along(selected)) {
            nm <- selected[[i]]
            item <- x[[nm]]
            if (!is.character(item) || !length(item)) {
                cli::cli_abort(
                    "List entry {.val {nm}} must be a non-empty character vector of EPW paths."
                )
            }
            paths <- epw_agg__normalize_paths(item)
            groups[[i]] <- list(
                site = nm,
                group_key = nm,
                paths = paths,
                years = rep.int(NA_integer_, length(paths)),
                identity = list()
            )
        }
        return(groups)
    }

    cli::cli_abort(
        "`x` must be a data.frame, ShiftOutputs/ShiftBatch/ShiftRun, character vector of EPW paths, or named list of EPW path vectors."
    )
}
# }}}

# Precompute the canonical 8760-hour non-leap calendar vectors once for
# validation and grouping.
# epw_agg__canonical_calendar {{{
epw_agg__canonical_calendar <- function() {
    month <- rep.int(seq_len(12L), times = EPW_AGG__MONTH_HOURS)
    day_list <- vector("list", 12L)
    for (m in seq_len(12L)) {
        day_list[[m]] <- rep(seq_len(EPW_AGG__MONTH_DAYS[[m]]), each = 24L)
    }
    day <- unlist(day_list, use.names = FALSE)
    hour <- rep.int(seq_len(24L), times = 365L)
    day_of_year <- rep(seq_len(365L), each = 24L)
    list(
        month = month,
        day = day,
        hour = hour,
        day_of_year = day_of_year,
        day_month = rep.int(seq_len(12L), times = EPW_AGG__MONTH_DAYS),
        g_day = collapse::GRP(
            day_of_year,
            sort = FALSE,
            return.groups = FALSE,
            return.order = FALSE
        ),
        g_month = collapse::GRP(
            month,
            sort = FALSE,
            return.groups = FALSE,
            return.order = FALSE
        )
    )
}
# }}}

# Read, leap-normalize (8784 -> 8760), and validate one annual EPW file.
# Keeps both the raw weather table (preserving source sentinels) and a
# calculation-only NA view so missing codes never pollute statistics.
# epw_agg__read_annual_epw {{{
epw_agg__read_annual_epw <- function(path, explicit_year, cal) {
    epw <- epw_file_read(path)
    raw <- epw$data()[, EPW_FILE_COLUMNS, with = FALSE]
    n_rows <- nrow(raw)
    dropped_leap <- FALSE
    if (n_rows == 8784L) {
        is_feb29 <- raw[["month"]] == 2L & raw[["day"]] == 29L
        if (sum(is_feb29, na.rm = TRUE) != 24L) {
            cli::cli_abort(
                "EPW file {.path {path}} has 8784 rows without 24 February 29 hours."
            )
        }
        keep_idx <- collapse::whichv(is_feb29, FALSE)
        raw <- collapse::ss(raw, keep_idx, check = FALSE) |>
            data.table::copy() |>
            data.table::setDT()
        dropped_leap <- TRUE
    } else if (n_rows != 8760L) {
        cli::cli_abort(
            "EPW file {.path {path}} must have 8760 (non-leap) or 8784 (leap) hourly rows, not {n_rows}."
        )
    }

    if (
        !identical(as.integer(raw[["month"]]), cal$month) ||
            !identical(as.integer(raw[["day"]]), cal$day) ||
            !identical(as.integer(raw[["hour"]]), cal$hour)
    ) {
        ord <- order(raw[["month"]], raw[["day"]], raw[["hour"]])
        raw <- collapse::ss(raw, ord, check = FALSE) |>
            data.table::copy() |>
            data.table::setDT()
        if (
            !identical(as.integer(raw[["month"]]), cal$month) ||
                !identical(as.integer(raw[["day"]]), cal$day) ||
                !identical(as.integer(raw[["hour"]]), cal$hour)
        ) {
            cli::cli_abort(
                "EPW file {.path {path}} does not contain a complete 8760-hour non-leap calendar."
            )
        }
    }

    year_val <- if (!is.na(explicit_year)) {
        as.integer(explicit_year)
    } else {
        yrs <- collapse::na_rm(as.integer(raw[["year"]]))
        if (!length(yrs)) {
            cli::cli_abort("EPW file {.path {path}} has no valid year values.")
        }
        u_yrs <- collapse::funique(yrs)
        if (length(u_yrs) == 1L) {
            u_yrs[[1L]]
        } else {
            collapse::fmode(yrs)
        }
    }

    calc <- epw_file__calculation_weather(
        raw,
        fields = c(
            "dry_bulb_temperature",
            "dew_point_temperature",
            "relative_humidity",
            "atmospheric_pressure",
            "global_horizontal_radiation",
            "direct_normal_radiation",
            "diffuse_horizontal_radiation",
            "wind_direction",
            "wind_speed",
            "total_sky_cover",
            "opaque_sky_cover"
        )
    )

    list(
        year = as.integer(year_val),
        path = path,
        sha256 = state__checksum_file(path, "sha256"),
        epw = epw,
        raw = raw,
        calc = calc,
        dropped_leap = dropped_leap
    )
}
# }}}

# Compute daily summary indices for one annual calculation table using collapse.
# epw_agg__daily_indices_one {{{
epw_agg__daily_indices_one <- function(calc, method, cal) {
    clean_num <- function(v) {
        v <- as.numeric(v)
        v[!is.finite(v)] <- NA_real_
        v
    }
    daily_radiation <- function(v) {
        n_obs <- collapse::fnobs(v, g = cal$g_day)
        avg <- collapse::fmean(v, g = cal$g_day, na.rm = TRUE)
        clean_num(data.table::fifelse(n_obs > 0L, avg * 24, NA_real_))
    }

    if (identical(method, "tmy")) {
        return(list(
            indices = list(
                dry_bulb_temperature = clean_num(collapse::fmean(
                    calc[["dry_bulb_temperature"]],
                    g = cal$g_day,
                    na.rm = TRUE
                )),
                relative_humidity = clean_num(collapse::fmean(
                    calc[["relative_humidity"]],
                    g = cal$g_day,
                    na.rm = TRUE
                )),
                global_horizontal_radiation = daily_radiation(
                    calc[["global_horizontal_radiation"]]
                )
            ),
            monthly_wind = clean_num(collapse::fmean(
                calc[["wind_speed"]],
                g = cal$g_month,
                na.rm = TRUE
            ))
        ))
    }

    list(
        indices = list(
            dry_bulb_max = clean_num(collapse::fmax(
                calc[["dry_bulb_temperature"]],
                g = cal$g_day,
                na.rm = TRUE
            )),
            dry_bulb_min = clean_num(collapse::fmin(
                calc[["dry_bulb_temperature"]],
                g = cal$g_day,
                na.rm = TRUE
            )),
            dry_bulb_mean = clean_num(collapse::fmean(
                calc[["dry_bulb_temperature"]],
                g = cal$g_day,
                na.rm = TRUE
            )),
            dew_point_max = clean_num(collapse::fmax(
                calc[["dew_point_temperature"]],
                g = cal$g_day,
                na.rm = TRUE
            )),
            dew_point_min = clean_num(collapse::fmin(
                calc[["dew_point_temperature"]],
                g = cal$g_day,
                na.rm = TRUE
            )),
            dew_point_mean = clean_num(collapse::fmean(
                calc[["dew_point_temperature"]],
                g = cal$g_day,
                na.rm = TRUE
            )),
            wind_speed_max = clean_num(collapse::fmax(
                calc[["wind_speed"]],
                g = cal$g_day,
                na.rm = TRUE
            )),
            wind_speed_mean = clean_num(collapse::fmean(
                calc[["wind_speed"]],
                g = cal$g_day,
                na.rm = TRUE
            )),
            global_horizontal_radiation = daily_radiation(
                calc[["global_horizontal_radiation"]]
            ),
            direct_normal_radiation = daily_radiation(
                calc[["direct_normal_radiation"]]
            )
        ),
        monthly_wind = NULL
    )
}
# }}}

# Compute the Finkelstein-Schafer (FS) statistic for every candidate year in
# one calendar month for a single daily index matrix (days x n_years).
# Uses sorted vectors + findInterval() for exact empirical CDF evaluation with
# proper tie handling and zero elementwise loops over days.
# epw_agg__fs_stat {{{
epw_agg__fs_stat <- function(mat) {
    n_years <- ncol(mat)
    long_vals <- mat[is.finite(mat)]
    n_long <- length(long_vals)
    if (!n_long) {
        return(rep.int(NA_real_, n_years))
    }
    sorted_long <- sort.int(long_vals, method = "quick")
    fs <- numeric(n_years)
    for (j in seq_len(n_years)) {
        col_vals <- mat[, j]
        finite_vals <- col_vals[is.finite(col_vals)]
        n_y <- length(finite_vals)
        if (!n_y) {
            fs[[j]] <- 1
            next
        }
        sorted_y <- sort.int(finite_vals, method = "quick")
        le_y <- findInterval(sorted_y, sorted_y, left.open = FALSE)
        lt_y <- findInterval(sorted_y, sorted_y, left.open = TRUE)
        cdf_y <- 0.5 * (lt_y + le_y) / n_y
        le_long <- findInterval(sorted_y, sorted_long, left.open = FALSE)
        lt_long <- findInterval(sorted_y, sorted_long, left.open = TRUE)
        cdf_long <- 0.5 * (lt_long + le_long) / n_long
        fs[[j]] <- collapse::fmean(abs(cdf_y - cdf_long))
    }
    fs
}
# }}}

# Compute run statistics (longest run and run count) of consecutive TRUE values
# for a daily logical exceedance flag.
# epw_agg__run_stats {{{
epw_agg__run_stats <- function(flag) {
    flag[is.na(flag)] <- FALSE
    if (!any(flag)) {
        return(c(max_run = 0L, n_runs = 0L))
    }
    r <- rle(flag)
    lens <- r$lengths[r$values]
    c(
        max_run = as.integer(collapse::fmax(lens)),
        n_runs = as.integer(length(lens))
    )
}
# }}}

# Apply Wilcox & Marion (2008) §2.3 persistence screening to top-k candidates
# for one month while guaranteeing at least one surviving candidate.
# epw_agg__tmy3_persistence_select {{{
epw_agg__tmy3_persistence_select <- function(
    cand_idx,
    ws_scores,
    years,
    tdb_mat,
    ghi_mat
) {
    k <- length(cand_idx)
    if (k == 1L) {
        return(list(
            chosen = cand_idx[[1L]],
            tie_break_metric = 0
        ))
    }

    tdb_all <- tdb_mat[is.finite(tdb_mat)]
    ghi_all <- ghi_mat[is.finite(ghi_mat)]

    has_tdb <- length(tdb_all) > 0L
    has_ghi <- length(ghi_all) > 0L

    q_tdb <- if (has_tdb) {
        stats::quantile(tdb_all, probs = c(0.33, 0.67), names = FALSE)
    } else {
        c(NA_real_, NA_real_)
    }
    q_ghi <- if (has_ghi) {
        stats::quantile(ghi_all, probs = 0.33, names = FALSE)[[1L]]
    } else {
        NA_real_
    }

    tdb_max_run <- integer(k)
    tdb_n_runs <- integer(k)
    ghi_max_run <- integer(k)
    ghi_n_runs <- integer(k)

    for (pos in seq_len(k)) {
        j <- cand_idx[[pos]]
        if (has_tdb) {
            t_col <- tdb_mat[, j]
            hi <- epw_agg__run_stats(is.finite(t_col) & t_col > q_tdb[[2L]])
            lo <- epw_agg__run_stats(is.finite(t_col) & t_col < q_tdb[[1L]])
            tdb_max_run[[pos]] <- max(hi[["max_run"]], lo[["max_run"]])
            tdb_n_runs[[pos]] <- hi[["n_runs"]] + lo[["n_runs"]]
        }
        if (has_ghi) {
            g_col <- ghi_mat[, j]
            lo_g <- epw_agg__run_stats(is.finite(g_col) & g_col < q_ghi)
            ghi_max_run[[pos]] <- lo_g[["max_run"]]
            ghi_n_runs[[pos]] <- lo_g[["n_runs"]]
        }
    }

    # Evaluate exclusion rules sequentially while ensuring >= 1 survivor.
    # Always compute maxima over surviving `alive` candidates only so earlier
    # eliminations do not mask the remaining worst candidate.
    # Zero-run exclusion runs before most-runs exclusion so a candidate with
    # zero runs cannot outlast a normal candidate with typical run frequency.
    alive <- rep.int(TRUE, k)
    apply_rule <- function(reject_mask) {
        remaining <- alive & !reject_mask
        if (any(remaining)) {
            alive <<- remaining
        }
    }
    apply_max_rule <- function(metric) {
        max_val <- collapse::fmax(metric[alive])
        if (is.finite(max_val) && max_val > 0L) {
            apply_rule(metric == max_val)
        }
    }

    if (has_tdb) {
        apply_max_rule(tdb_max_run)
    }
    if (has_ghi) {
        apply_max_rule(ghi_max_run)
    }
    if (has_tdb) {
        apply_rule(tdb_n_runs == 0L)
    }
    if (has_ghi) {
        apply_rule(ghi_n_runs == 0L)
    }
    if (has_tdb) {
        apply_max_rule(tdb_n_runs)
    }
    if (has_ghi) {
        apply_max_rule(ghi_n_runs)
    }

    surv <- which(alive)
    ord <- order(ws_scores[cand_idx[surv]], years[cand_idx[surv]])
    best_pos <- surv[[ord[[1L]]]]
    list(
        chosen = cand_idx[[best_pos]],
        tie_break_metric = as.numeric(max(
            tdb_max_run[[best_pos]],
            ghi_max_run[[best_pos]]
        ))
    )
}
# }}}

# Run ISO 15927-4 ("tmy") or Sandia ("tmy3") month selection across all 12
# calendar months for one site group.
# epw_agg__select_months {{{
epw_agg__select_months <- function(records, spec, cal) {
    n_years <- length(records)
    years <- vapply(records, `[[`, integer(1L), "year")
    method <- spec@method
    req_weights <- spec@weights
    index_names <- names(req_weights)

    daily_list <- vector("list", n_years)
    for (j in seq_len(n_years)) {
        daily_list[[j]] <- epw_agg__daily_indices_one(
            records[[j]]$calc,
            method,
            cal
        )
    }

    # Build 365 x n_years matrices for all required indices (plus persistence
    # indices needed by tmy3 even if custom weights zeroed them out).
    all_keys <- index_names
    if (identical(method, "tmy3")) {
        all_keys <- collapse::funique(c(
            all_keys,
            "dry_bulb_mean",
            "global_horizontal_radiation"
        ))
    }
    matrices <- stats::setNames(vector("list", length(all_keys)), all_keys)
    for (k in all_keys) {
        mat <- matrix(NA_real_, nrow = 365L, ncol = n_years)
        for (j in seq_len(n_years)) {
            mat[, j] <- daily_list[[j]]$indices[[k]]
        }
        matrices[[k]] <- mat
    }

    # Check globally all-missing weighted indices (e.g. DNI all-missing) and
    # renormalize remaining weights cleanly with a diagnostic note.
    diagnostics <- vector("list", 13L)
    n_diag <- 0L
    active_mask <- vapply(
        index_names,
        function(k) {
            req_weights[[k]] > 0 && any(is.finite(matrices[[k]]))
        },
        logical(1L)
    )
    missing_weighted <- index_names[req_weights > 0 & !active_mask]
    if (length(missing_weighted)) {
        if (!any(active_mask)) {
            cli::cli_abort(
                "All weighted daily indices are completely missing across input EPW files."
            )
        }
        eff_weights <- req_weights[active_mask]
        eff_weights <- eff_weights / collapse::fsum(eff_weights)
        n_diag <- n_diag + 1L
        diagnostics[[n_diag]] <- list(
            severity = "info",
            code = "missing_index_reweighted",
            message = sprintf(
                "Daily index(es) %s were all-missing across inputs; remaining weights were renormalized to sum to 1.",
                paste(missing_weighted, collapse = ", ")
            )
        )
    } else {
        eff_weights <- req_weights[req_weights > 0]
        eff_weights <- eff_weights / collapse::fsum(eff_weights)
    }

    monthly_wind_mat <- NULL
    if (identical(method, "tmy")) {
        monthly_wind_mat <- matrix(NA_real_, nrow = 12L, ncol = n_years)
        for (j in seq_len(n_years)) {
            monthly_wind_mat[, j] <- daily_list[[j]]$monthly_wind
        }
    }

    sel_source_year <- integer(12L)
    sel_record_idx <- integer(12L)
    sel_ws_score <- numeric(12L)
    sel_tie_break <- numeric(12L)

    for (m in seq_len(12L)) {
        day_rows <- collapse::whichv(cal$day_month, m)
        month_weights <- eff_weights
        month_keys <- names(month_weights)

        fs_by_key <- stats::setNames(
            vector("list", length(month_keys)),
            month_keys
        )
        valid_key <- logical(length(month_keys))
        for (ki in seq_along(month_keys)) {
            k <- month_keys[[ki]]
            fs_vec <- epw_agg__fs_stat(matrices[[k]][day_rows, , drop = FALSE])
            if (!collapse::allNA(fs_vec)) {
                fs_by_key[[k]] <- fs_vec
                valid_key[[ki]] <- TRUE
            }
        }
        if (!any(valid_key)) {
            cli::cli_abort(
                "All weighted indices are missing for calendar month {m}."
            )
        }
        if (!all(valid_key)) {
            dropped <- month_keys[!valid_key]
            month_weights <- month_weights[valid_key]
            month_weights <- month_weights / collapse::fsum(month_weights)
            n_diag <- n_diag + 1L
            diagnostics[[n_diag]] <- list(
                severity = "info",
                code = "month_missing_index_reweighted",
                message = sprintf(
                    "Month %d had all-missing index(es) %s; remaining weights were renormalized.",
                    m,
                    paste(dropped, collapse = ", ")
                )
            )
        }

        ws <- numeric(n_years)
        for (k in names(month_weights)) {
            ws <- ws + month_weights[[k]] * fs_by_key[[k]]
        }

        rank_ord <- order(ws, years)
        if (identical(method, "tmy")) {
            top_k <- rank_ord[seq_len(min(3L, n_years))]
            wind_m <- monthly_wind_mat[m, ]
            finite_wind <- wind_m[is.finite(wind_m)]
            if (length(finite_wind)) {
                long_wind <- collapse::fmean(finite_wind)
                wind_dev <- abs(wind_m[top_k] - long_wind)
                wind_dev[!is.finite(wind_dev)] <- Inf
            } else {
                wind_dev <- rep.int(0, length(top_k))
            }
            tie_ord <- order(wind_dev, ws[top_k], years[top_k])
            best <- top_k[[tie_ord[[1L]]]]
            sel_record_idx[[m]] <- best
            sel_source_year[[m]] <- years[[best]]
            sel_ws_score[[m]] <- ws[[best]]
            sel_tie_break[[m]] <- wind_dev[[tie_ord[[1L]]]]
        } else {
            top_k <- rank_ord[seq_len(min(5L, n_years))]
            picked <- epw_agg__tmy3_persistence_select(
                cand_idx = top_k,
                ws_scores = ws,
                years = years,
                tdb_mat = matrices[["dry_bulb_mean"]][day_rows, , drop = FALSE],
                ghi_mat = matrices[["global_horizontal_radiation"]][
                    day_rows,
                    ,
                    drop = FALSE
                ]
            )
            best <- picked$chosen
            sel_record_idx[[m]] <- best
            sel_source_year[[m]] <- years[[best]]
            sel_ws_score[[m]] <- ws[[best]]
            sel_tie_break[[m]] <- picked$tie_break_metric
        }
    }

    selected_months <- data.table::data.table(
        month = seq_len(12L),
        source_year = sel_source_year,
        ws_score = sel_ws_score,
        tie_break_metric = sel_tie_break
    )

    list(
        record_idx = sel_record_idx,
        selected_months = selected_months,
        effective_weights = eff_weights,
        diagnostics = diagnostics[seq_len(n_diag)]
    )
}
# }}}

# Assemble the 12 selected monthly slices into an 8760-hour year, apply smooth
# cosine boundary blending for continuous state variables, recompute RH from
# smoothed (Tdb, Tdp) via ASHRAE saturation vapour pressure, and enforce full
# EPW physical closure + canonical missing sentinels.
# epw_agg__assemble_and_smooth {{{
epw_agg__assemble_and_smooth <- function(records, selection, spec, cal) {
    raw_slices <- vector("list", 12L)
    calc_slices <- vector("list", 12L)
    for (m in seq_len(12L)) {
        rec <- records[[selection$record_idx[[m]]]]
        rows <- collapse::whichv(cal$month, m)
        raw_slices[[m]] <- collapse::ss(rec$raw, rows, check = FALSE)
        calc_slices[[m]] <- collapse::ss(rec$calc, rows, check = FALSE)
    }
    assembled <- data.table::rbindlist(raw_slices, use.names = TRUE)
    calc <- data.table::rbindlist(calc_slices, use.names = TRUE)

    h <- spec@boundary_smoothing_hours
    n_total <- 8760L
    selected_years <- selection$selected_months[["source_year"]]
    smoothed_hours <- rep.int(FALSE, n_total)
    temp_smoothed_hours <- rep.int(FALSE, n_total)
    boundaries_smoothed <- 0L

    if (h > 0L) {
        month_ends <- cumsum(EPW_AGG__MONTH_HOURS)
        t_left <- seq_len(h)
        t_right <- seq.int(h + 1L, 2L * h)
        s_left <- 0.5 * (1 - cos(pi * t_left / (2L * h + 1L)))
        s_right <- 1 - 0.5 * (1 - cos(pi * t_right / (2L * h + 1L)))

        for (m in seq_len(12L)) {
            # Consecutive months from the same calendar year are already
            # naturally continuous except when February dropped a leap day
            # (creating a 24-hour Feb 28 -> Mar 1 gap); Dec 31 -> Jan 1 always
            # wraps across a year.
            if (
                m < 12L &&
                    selected_years[[m]] == selected_years[[m + 1L]] &&
                    !(m == 2L &&
                        isTRUE(
                            records[[selection$record_idx[[2L]]]]$dropped_leap
                        ))
            ) {
                next
            }
            e_idx <- month_ends[[m]]
            s_idx <- (e_idx %% n_total) + 1L
            left_idx <- ((e_idx - h + t_left - 1L) %% n_total) + 1L
            right_idx <- ((s_idx + seq.int(0L, h - 1L) - 1L) %% n_total) + 1L

            boundary_touched <- FALSE
            for (field in EPW_AGG__SMOOTH_FIELDS) {
                vals <- as.numeric(calc[[field]])
                v_left <- vals[[e_idx]]
                v_right <- vals[[s_idx]]
                if (!is.finite(v_left) || !is.finite(v_right)) {
                    next
                }
                delta <- v_right - v_left
                if (abs(delta) <= .Machine$double.eps) {
                    next
                }
                ok_l <- is.finite(vals[left_idx])
                ok_r <- is.finite(vals[right_idx])
                if (any(ok_l)) {
                    vals[left_idx[ok_l]] <- vals[left_idx[ok_l]] +
                        delta * s_left[ok_l]
                }
                if (any(ok_r)) {
                    vals[right_idx[ok_r]] <- vals[right_idx[ok_r]] -
                        delta * s_right[ok_r]
                }
                spec_field <- EPW_FILE_FIELD_SPECS[[field]]
                touched_idx <- c(left_idx[ok_l], right_idx[ok_r])
                vals[touched_idx] <- pmin(
                    spec_field$maximum,
                    pmax(spec_field$minimum, vals[touched_idx])
                )
                data.table::set(calc, j = field, value = vals)
                smoothed_hours[touched_idx] <- TRUE
                if (
                    field %in%
                        c("dry_bulb_temperature", "dew_point_temperature")
                ) {
                    temp_smoothed_hours[touched_idx] <- TRUE
                }
                boundary_touched <- TRUE
            }
            if (isTRUE(boundary_touched)) {
                boundaries_smoothed <- boundaries_smoothed + 1L
            }
        }
    }

    # Thermodynamic closure: enforce Tdp <= Tdb and recompute RH consistently
    # via ASHRAE saturation vapour pressure only where smoothing or clipping
    # altered dry-bulb or dew-point temperatures, then enforce 0 <= RH <= 100.
    tdb <- as.numeric(calc[["dry_bulb_temperature"]])
    tdp <- as.numeric(calc[["dew_point_temperature"]])
    rh <- as.numeric(calc[["relative_humidity"]])

    tdb_bound <- epwphys__bound_field(tdb, "dry_bulb_temperature")
    tdb <- tdb_bound$value
    tdp_bound <- epwphys__bound_field(tdp, "dew_point_temperature")
    tdp <- tdp_bound$value

    both_temp <- is.finite(tdb) & is.finite(tdp)
    tdp_exceed <- both_temp & tdp > tdb
    tdp_clipped <- as.integer(sum(tdp_exceed))
    if (any(tdp_exceed)) {
        tdp[tdp_exceed] <- tdb[tdp_exceed]
    }

    recompute_rh <- both_temp & (temp_smoothed_hours | tdp_exceed)
    if (any(recompute_rh)) {
        rh_calc <- 100 *
            exp(
                epwphys__psychro_ln_pws(tdp[recompute_rh]) -
                    epwphys__psychro_ln_pws(tdb[recompute_rh])
            )
        rh[recompute_rh] <- pmin(100, pmax(0, rh_calc))
    }

    rh_finite <- is.finite(rh)
    rh_clipped <- 0L
    if (any(rh_finite)) {
        rh_before <- rh[rh_finite]
        rh_after <- pmin(100, pmax(0, rh_before))
        rh_clipped <- as.integer(sum(
            abs(rh_after - rh_before) > sqrt(.Machine$double.eps)
        ))
        rh[rh_finite] <- rh_after
    }

    # Physical bounds on pressure, wind, sky cover, and radiation fields
    # (never inventing values for missing sentinels or positive night solar).
    pres_bound <- epwphys__bound_field(
        calc[["atmospheric_pressure"]],
        "atmospheric_pressure"
    )
    wind_bound <- epwphys__bound_field(calc[["wind_speed"]], "wind_speed")
    wdir_bound <- epwphys__bound_field(
        calc[["wind_direction"]],
        "wind_direction"
    )

    ghi <- as.numeric(calc[["global_horizontal_radiation"]])
    dni <- as.numeric(calc[["direct_normal_radiation"]])
    dhi <- as.numeric(calc[["diffuse_horizontal_radiation"]])
    ghi_neg <- as.integer(sum(is.finite(ghi) & ghi < 0))
    dni_neg <- as.integer(sum(is.finite(dni) & dni < 0))
    dhi_neg <- as.integer(sum(is.finite(dhi) & dhi < 0))
    ghi[is.finite(ghi) & ghi < 0] <- 0
    dni[is.finite(dni) & dni < 0] <- 0
    dhi[is.finite(dhi) & dhi < 0] <- 0
    dhi_over_ghi <- is.finite(ghi) & is.finite(dhi) & dhi > ghi
    dhi_clipped <- as.integer(sum(dhi_over_ghi))
    if (any(dhi_over_ghi)) {
        dhi[dhi_over_ghi] <- ghi[dhi_over_ghi]
    }

    tot_sky <- calc[["total_sky_cover"]]
    opq_sky <- calc[["opaque_sky_cover"]]
    tot_sky_bound <- epwphys__bound_field(tot_sky, "total_sky_cover")
    opq_sky_bound <- epwphys__bound_field(opq_sky, "opaque_sky_cover")
    tot_sky_val <- tot_sky_bound$value
    opq_sky_val <- opq_sky_bound$value
    both_sky <- is.finite(tot_sky_val) & is.finite(opq_sky_val)
    opq_over <- both_sky & opq_sky_val > tot_sky_val
    if (any(opq_over)) {
        opq_sky_val[opq_over] <- tot_sky_val[opq_over]
    }

    # Write closed physical fields back onto the assembled raw table only where
    # finite (leaving NA to be converted to canonical EPW missing sentinels).
    updates <- list(
        dry_bulb_temperature = tdb,
        dew_point_temperature = tdp,
        relative_humidity = rh,
        atmospheric_pressure = pres_bound$value,
        wind_speed = wind_bound$value,
        wind_direction = wdir_bound$value,
        global_horizontal_radiation = ghi,
        direct_normal_radiation = dni,
        diffuse_horizontal_radiation = dhi,
        total_sky_cover = tot_sky_val,
        opaque_sky_cover = opq_sky_val
    )
    for (field in names(updates)) {
        data.table::set(assembled, j = field, value = updates[[field]])
    }

    assembled <- epw_file_fill_abnormal(
        assembled,
        missing = TRUE,
        out_of_range = TRUE,
        special = TRUE,
        copy = FALSE
    )
    assembled <- epw_file_normalize_weather(assembled, copy = FALSE)

    list(
        weather = assembled,
        corrections = list(
            boundaries_smoothed = as.integer(boundaries_smoothed),
            hours_smoothed = as.integer(sum(smoothed_hours)),
            dew_point_above_dry_bulb_clipped = tdp_clipped,
            relative_humidity_clipped = rh_clipped,
            temperature_clipped = tdb_bound$clipped,
            pressure_clipped = pres_bound$clipped,
            wind_speed_clipped = wind_bound$clipped,
            radiation_negative_clipped = ghi_neg + dni_neg + dhi_neg,
            radiation_dhi_above_ghi_clipped = dhi_clipped
        )
    )
}
# }}}

# Write an assembled 8760-hour EPW atomically using the template headers,
# recalculated GROUND TEMPERATURES and TYPICAL/EXTREME PERIODS, and a
# COMMENTS 2 provenance note, then verify readback via EpwFile$new().
# epw_agg__write_epw {{{
epw_agg__write_epw <- function(
    template_epw,
    weather,
    spec,
    input_years,
    selected_months,
    path,
    overwrite
) {
    path <- normalizePath(path.expand(path), winslash = "/", mustWork = FALSE)
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)

    headers <- template_epw$headers()
    # Ensure non-leap flag in HOLIDAYS/DAYLIGHT SAVINGS (record 5, field 1).
    if (length(headers[[5L]]$fields) >= 1L) {
        headers[[5L]]$fields[[1L]] <- "No"
        headers[[5L]]$raw <- NA_character_
        headers[[5L]]$dirty <- TRUE
    }

    month_summary <- paste(
        sprintf(
            "%s=%d",
            month.abb[selected_months[["month"]]],
            selected_months[["source_year"]]
        ),
        collapse = "; "
    )
    provenance_note <- sprintf(
        "Generated by epwshiftr epw_aggregate(method='%s'; smoothing=%dh) from years %s; selected months: %s",
        spec@method,
        spec@boundary_smoothing_hours,
        paste(range(input_years), collapse = "-"),
        month_summary
    )
    existing_c2 <- paste(headers[[7L]]$fields, collapse = "; ")
    existing_c2 <- trimws(gsub("[\r\n]+", " ", existing_c2))
    new_c2 <- if (nzchar(existing_c2)) {
        paste(existing_c2, provenance_note, sep = " | ")
    } else {
        provenance_note
    }
    headers[[7L]]$fields <- gsub(",", ";", new_c2, fixed = TRUE)
    headers[[7L]]$raw <- NA_character_
    headers[[7L]]$dirty <- TRUE

    stage_tmp <- tempfile(
        "epw-agg-stage-",
        tmpdir = dirname(path),
        fileext = ".epw"
    )
    on.exit(unlink(stage_tmp), add = TRUE)
    writeLines(
        vapply(headers, epw_file__serialize_header, character(1L)),
        stage_tmp,
        useBytes = TRUE
    )
    data.table::fwrite(
        weather[, EPW_FILE_COLUMNS, with = FALSE],
        stage_tmp,
        append = TRUE,
        col.names = FALSE,
        quote = FALSE,
        na = ""
    )

    out_epw <- EpwFile$new(stage_tmp)
    epw_file__apply_morph_headers(
        out_epw,
        weather,
        options = list(
            ground_temperatures = "recalculate",
            typical_extreme_periods = "recalculate"
        )
    )
    out_epw$save(path, overwrite = overwrite)

    # Verify readback of the published EPW file.
    verified <- EpwFile$new(path)
    if (nrow(verified$data()) != 8760L) {
        cli::cli_abort(
            "Published aggregated EPW {.path {path}} failed 8760-hour readback verification."
        )
    }
    normalizePath(path, winslash = "/", mustWork = TRUE)
}
# }}}

# Compute the deterministic cache key for one aggregation group + specification.
# epw_agg__cache_key {{{
epw_agg__cache_key <- function(spec, input_years, input_sha256s) {
    ord <- order(input_years, input_sha256s)
    state__hash_object(
        list(
            schema = EPW_AGG__RECEIPT_SCHEMA,
            method = spec@method,
            weights = spec@weights,
            boundary_smoothing_hours = spec@boundary_smoothing_hours,
            options = spec@options,
            input_years = as.integer(input_years[ord]),
            input_sha256s = as.character(input_sha256s[ord])
        ),
        version = 2L
    )
}
# }}}

# Check whether an existing EPW + receipt pair satisfies content-addressed reuse.
# epw_agg__try_reuse {{{
epw_agg__try_reuse <- function(epw_path, receipt_path, cache_key) {
    if (!file.exists(epw_path) || !file.exists(receipt_path)) {
        return(NULL)
    }
    prev <- tryCatch(
        jsonlite::read_json(receipt_path, simplifyVector = TRUE),
        error = function(e) NULL
    )
    if (
        is.null(prev) ||
            !identical(prev$schema, EPW_AGG__RECEIPT_SCHEMA) ||
            !identical(prev$status, "complete") ||
            !identical(prev$cache_key, cache_key) ||
            !checkmate::test_string(prev$output_sha256, min.chars = 1L)
    ) {
        return(NULL)
    }
    actual_sha <- tryCatch(
        state__checksum_file(epw_path, "sha256"),
        error = function(e) NULL
    )
    if (!identical(actual_sha, prev$output_sha256)) {
        return(NULL)
    }
    sel_tbl <- data.table::as.data.table(prev$selected_months)
    if (
        nrow(sel_tbl) != 12L ||
            !all(
                c("month", "source_year", "ws_score", "tie_break_metric") %in%
                    names(sel_tbl)
            )
    ) {
        return(NULL)
    }
    data.table::set(sel_tbl, j = "month", value = as.integer(sel_tbl$month))
    data.table::set(
        sel_tbl,
        j = "source_year",
        value = as.integer(sel_tbl$source_year)
    )
    data.table::set(
        sel_tbl,
        j = "ws_score",
        value = as.numeric(sel_tbl$ws_score)
    )
    data.table::set(
        sel_tbl,
        j = "tie_break_metric",
        value = as.numeric(sel_tbl$tie_break_metric)
    )
    sel_years <- stats::setNames(
        as.integer(sel_tbl$source_year),
        month.abb[sel_tbl$month]
    )
    list(
        selected_months = sel_tbl,
        selected_years = sel_years
    )
}
# }}}

#' Aggregate multi-year EPW files into a Typical Meteorological Year (TMY) EPW
#'
#' Synthesize a single 8760-hour Typical Meteorological Year EPW file per site
#' (or site/scenario group) from multiple annual EPW files using ISO 15927-4
#' (`"tmy"`) or Sandia / Wilcox & Marion 2008 (`"tmy3"`).
#'
#' @param x Multi-year EPW input in one of four forms:
#'   * A `data.frame` / `data.table` such as the output of
#'     [shift_epw_reanalysis()] (containing `epw` and optional `site`, `year`,
#'     `status`).
#'   * A `ShiftOutputs`, `ShiftBatch`, or `ShiftRun` object (resolved via
#'     [shift_outputs()] and grouped by site and scenario identity when present).
#'   * A character vector of local `.epw` file paths for a single site.
#'   * A named `list` of character vectors of local `.epw` file paths for
#'     multiple sites.
#' @param method An [epw_aggregate()] specification (default
#'   `epw_aggregate("tmy")`), or a method name string (`"tmy"` or `"tmy3"`).
#' @param dir Output directory where `<site>-<method>.epw` and
#'   `<site>-<method>.receipt.json` files are written.
#' @param sites Optional site identifier(s), [shift_site()] object(s), or a
#'   [shift_sites()] collection used to label a single-site character-vector
#'   input or filter multi-site inputs.
#' @param overwrite Logical; if `TRUE`, recompute and overwrite existing outputs.
#' @param resume Logical; if `TRUE` (default) and `overwrite = FALSE`, reuse
#'   existing outputs whose receipt inputs, specification, and output SHA-256
#'   match.
#' @param ui A [shift_ui()] options object controlling progress presentation.
#'
#' @return A `data.table` with one row per aggregated site/group containing
#'   `site`, `method`, `n_years`, `status`, `reused`, `epw`, `receipt`,
#'   `selected_years` (list-column of 12 named integer source years), and
#'   `selected_months` (list-column of 12-row month-selection tables).
#' @export
# shift_epw_aggregate {{{
shift_epw_aggregate <- function(
    x,
    method = epw_aggregate("tmy"),
    dir,
    sites = NULL,
    overwrite = FALSE,
    resume = TRUE,
    ui = shift_ui()
) {
    if (is.character(method) && length(method) == 1L) {
        method <- epw_aggregate(method)
    }
    if (!S7::S7_inherits(method, EpwAggregateSpec)) {
        cli::cli_abort(
            "`method` must be created by {.fn epw_aggregate} or be `'tmy'` / `'tmy3'`."
        )
    }
    checkmate::assert_string(dir, min.chars = 1L)
    checkmate::assert_flag(overwrite)
    checkmate::assert_flag(resume)
    if (is.null(ui)) {
        ui <- shift_ui()
    }
    if (!S7::S7_inherits(ui, ShiftUiOptions)) {
        cli::cli_abort("`ui` must be created by {.fn shift_ui}.")
    }

    groups <- epw_agg__resolve_groups(x, sites = sites)
    dir.create(path.expand(dir), recursive = TRUE, showWarnings = FALSE)
    out_dir <- normalizePath(path.expand(dir), winslash = "/", mustWork = TRUE)
    cal <- epw_agg__canonical_calendar()

    n_groups <- length(groups)
    rows <- vector("list", n_groups)

    # Disambiguate output stems deterministically when group keys contain
    # sanitized characters or would collide across groups (including case-
    # insensitive filesystems).
    safe_keys <- character(n_groups)
    for (gi in seq_len(n_groups)) {
        raw_key <- groups[[gi]]$group_key
        sanitized <- morpher__safe_path(raw_key)
        safe_keys[[gi]] <- if (!identical(sanitized, raw_key)) {
            paste0(sanitized, "-", substr(state__hash(raw_key), 1L, 8L))
        } else {
            sanitized
        }
    }
    lower_keys <- tolower(safe_keys)
    dup_keys <- duplicated(lower_keys) | duplicated(lower_keys, fromLast = TRUE)
    if (any(dup_keys)) {
        for (gi in which(dup_keys)) {
            grp_i <- groups[[gi]]
            safe_keys[[gi]] <- paste0(
                safe_keys[[gi]],
                "-",
                substr(
                    state__hash(list(
                        site = grp_i$site,
                        group_key = grp_i$group_key,
                        identity = grp_i$identity
                    )),
                    1L,
                    8L
                )
            )
        }
    }

    for (gi in seq_len(n_groups)) {
        grp <- groups[[gi]]
        n_paths <- length(grp$paths)
        if (n_paths < 2L) {
            cli::cli_abort(
                "EPW aggregation for site {.val {grp$site}} requires at least 2 unique years; found {n_paths} file(s)."
            )
        }

        stem <- paste0(safe_keys[[gi]], "-", method@method)
        epw_path <- normalizePath(
            file.path(out_dir, paste0(stem, ".epw")),
            winslash = "/",
            mustWork = FALSE
        )
        receipt_path <- normalizePath(
            file.path(out_dir, paste0(stem, ".receipt.json")),
            winslash = "/",
            mustWork = FALSE
        )

        # Read and validate all annual EPW files for this group.
        records <- vector("list", n_paths)
        for (pi in seq_len(n_paths)) {
            records[[pi]] <- epw_agg__read_annual_epw(
                grp$paths[[pi]],
                grp$years[[pi]],
                cal
            )
        }

        input_years <- vapply(records, `[[`, integer(1L), "year")
        if (anyDuplicated(input_years)) {
            dups <- collapse::funique(input_years[duplicated(input_years)])
            cli::cli_abort(
                "Duplicate calendar year(s) found for site {.val {grp$site}}: {.val {dups}}."
            )
        }
        ord_years <- order(input_years)
        records <- records[ord_years]
        input_years <- input_years[ord_years]
        n_years <- length(input_years)
        if (n_years < 2L) {
            cli::cli_abort(
                "EPW aggregation for site {.val {grp$site}} requires at least 2 unique years; found {n_years}."
            )
        }

        input_sha256s <- vapply(records, `[[`, character(1L), "sha256")
        input_paths <- vapply(records, `[[`, character(1L), "path")
        cache_key <- epw_agg__cache_key(method, input_years, input_sha256s)

        reused_info <- NULL
        if (!isTRUE(overwrite) && file.exists(epw_path)) {
            if (isTRUE(resume)) {
                reused_info <- epw_agg__try_reuse(
                    epw_path,
                    receipt_path,
                    cache_key
                )
            }
            if (is.null(reused_info)) {
                cli::cli_abort(c(
                    "Aggregated EPW output already exists and cannot be reused: {.path {epw_path}}.",
                    "i" = "Pass `overwrite = TRUE` to recompute and replace it."
                ))
            }
        }

        if (!is.null(reused_info)) {
            row <- data.table::data.table(
                site = grp$site,
                method = method@method,
                n_years = as.integer(n_years),
                status = "complete",
                reused = TRUE,
                epw = normalizePath(epw_path, winslash = "/", mustWork = TRUE),
                receipt = normalizePath(
                    receipt_path,
                    winslash = "/",
                    mustWork = TRUE
                ),
                selected_years = list(reused_info$selected_years),
                selected_months = list(reused_info$selected_months)
            )
        } else {
            base_diags <- vector("list", 2L)
            n_base_diags <- 0L
            if (n_years < 10L) {
                msg <- sprintf(
                    "Site '%s' has only %d input year(s); at least 10 years are recommended for stable TMY selection.",
                    grp$site,
                    n_years
                )
                n_base_diags <- n_base_diags + 1L
                base_diags[[n_base_diags]] <- list(
                    severity = "warning",
                    code = "few_input_years",
                    message = msg
                )
                cli::cli_warn(msg)
            }

            n_leap <- sum(vapply(records, `[[`, logical(1L), "dropped_leap"))
            if (n_leap > 0L) {
                n_base_diags <- n_base_diags + 1L
                base_diags[[n_base_diags]] <- list(
                    severity = "info",
                    code = "leap_days_dropped",
                    message = sprintf(
                        "Dropped February 29 from %d leap-year EPW input(s) to normalize to 8760 hours.",
                        n_leap
                    )
                )
            }

            selection <- epw_agg__select_months(records, method, cal)
            diagnostics <- c(
                base_diags[seq_len(n_base_diags)],
                selection$diagnostics
            )

            assembled <- epw_agg__assemble_and_smooth(
                records,
                selection,
                method,
                cal
            )

            epw_written <- epw_agg__write_epw(
                template_epw = records[[1L]]$epw,
                weather = assembled$weather,
                spec = method,
                input_years = input_years,
                selected_months = selection$selected_months,
                path = epw_path,
                overwrite = overwrite
            )
            out_sha256 <- state__checksum_file(epw_written, "sha256")

            receipt_payload <- list(
                schema = EPW_AGG__RECEIPT_SCHEMA,
                status = "complete",
                cache_key = cache_key,
                site = grp$site,
                group_key = grp$group_key,
                method = method@method,
                weights = as.list(selection$effective_weights),
                requested_weights = as.list(method@weights),
                boundary_smoothing_hours = method@boundary_smoothing_hours,
                options = method@options,
                input_years = as.integer(input_years),
                input_files = data.frame(
                    year = as.integer(input_years),
                    path = input_paths,
                    sha256 = input_sha256s,
                    stringsAsFactors = FALSE
                ),
                selected_months = as.data.frame(selection$selected_months),
                corrections = assembled$corrections,
                output_epw = epw_written,
                output_sha256 = out_sha256,
                diagnostics = diagnostics,
                created_at = format(
                    state__now_utc(),
                    "%Y-%m-%dT%H:%M:%SZ",
                    tz = "UTC"
                ),
                epwshiftr_version = as.character(utils::packageVersion(
                    "epwshiftr"
                ))
            )
            receipt_written <- state__write_json_atomic(
                receipt_payload,
                receipt_path,
                auto_unbox = TRUE,
                pretty = TRUE,
                null = "null",
                digits = NA,
                allow_copy = TRUE,
                error_message = "Cannot publish EPW aggregation receipt {.path {receipt_path}}."
            )
            receipt_written <- normalizePath(
                receipt_written,
                winslash = "/",
                mustWork = TRUE
            )

            sel_years <- stats::setNames(
                as.integer(selection$selected_months[["source_year"]]),
                month.abb[selection$selected_months[["month"]]]
            )
            row <- data.table::data.table(
                site = grp$site,
                method = method@method,
                n_years = as.integer(n_years),
                status = "complete",
                reused = FALSE,
                epw = epw_written,
                receipt = receipt_written,
                selected_years = list(sel_years),
                selected_months = list(selection$selected_months)
            )
        }

        if (length(grp$identity)) {
            for (nm in names(grp$identity)) {
                data.table::set(row, j = nm, value = grp$identity[[nm]])
            }
        }
        rows[[gi]] <- row
    }

    out <- data.table::rbindlist(rows, use.names = TRUE, fill = TRUE)
    out[]
}
# }}}

# vim: fdm=marker :
