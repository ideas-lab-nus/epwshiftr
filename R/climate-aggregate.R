#' @include state-primitives.R
NULL

# Signal-Level Multi-Year Climate Aggregation Engine
#
# Provides the reusable ClimateAggregateSpec S7 contract and vectorized
# collapse-backed evaluators used across monthly and daily climatology
# backends to replace hardcoded multi-year arithmetic means while preserving
# bit-for-bit parity for the default "mean" strategy and deterministic
# content-addressed cache identities for every built-in and custom strategy.

CLIMATE_AGG__METHODS <- c(
    "mean",
    "median",
    "quantile",
    "trimmed_mean",
    "weighted_mean",
    "custom"
)

# Process-local registry keeping live R closures for custom climate_aggregate()
# specs keyed by cache_key so JSON persistence and intra-session restoration
# can serialize deterministic descriptors without attempting to serialize
# arbitrary closure environments.
CLIMATE_AGG__FN_REGISTRY <- new.env(parent = emptyenv())

# Compute a deterministic SHA-256 hash of a custom aggregation function's
# formal arguments and body, independent of source references or enclosing
# environment pointers.
# climate_agg__fn_hash {{{
climate_agg__fn_hash <- function(fn) {
    checkmate::assert_function(fn)
    cleaned <- fn
    attributes(cleaned) <- NULL
    state__hash_object(
        list(
            formals = as.list(formals(cleaned)),
            body = paste(deparse(body(cleaned)), collapse = "\n")
        ),
        version = 2L
    )
}
# }}}

# Normalize and validate year weights for climate_aggregate("weighted_mean").
# Accepts either the keyword "linear_trend" or a named non-negative finite
# numeric vector keyed by integer calendar year strings.
# climate_agg__normalize_weights {{{
climate_agg__normalize_weights <- function(weights) {
    if (identical(weights, "linear_trend")) {
        return("linear_trend")
    }
    if (!is.numeric(weights) || !length(weights)) {
        cli::cli_abort(
            "`weights` must be {.val linear_trend} or a non-empty named non-negative numeric vector keyed by year."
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
            "`weights` must have unique, non-empty year names (for example, `c(\"2041\" = 1, \"2042\" = 2)`)."
        )
    }
    parsed_years <- suppressWarnings(as.integer(nms))
    if (anyNA(parsed_years) || !identical(as.character(parsed_years), nms)) {
        cli::cli_abort(
            "`weights` names must be integer calendar years formatted as strings."
        )
    }
    if (anyNA(weights) || any(!is.finite(weights)) || any(weights < 0)) {
        cli::cli_abort(
            "`weights` must contain only finite non-negative numbers."
        )
    }
    total <- collapse::fsum(as.numeric(weights))
    if (!is.finite(total) || total <= 0) {
        cli::cli_abort("`weights` must sum to a strictly positive value.")
    }
    ord <- order(parsed_years)
    out <- as.numeric(weights[ord])
    names(out) <- as.character(parsed_years[ord])
    out
}
# }}}

# Build a canonical identifier and cache key for one ClimateAggregateSpec.
# climate_agg__identity {{{
climate_agg__identity <- function(
    method,
    id = NULL,
    probs = NULL,
    type = 7L,
    trim = NULL,
    weights = NULL,
    fn_hash = ""
) {
    resolved_id <- if (!is.null(id)) {
        as.character(id)[[1L]]
    } else {
        switch(
            method,
            mean = "mean",
            median = "median",
            quantile = sprintf(
                "quantile_p%s_t%d",
                format(probs, trim = TRUE),
                as.integer(type)
            ),
            trimmed_mean = sprintf(
                "trimmed_mean_%s",
                format(trim, trim = TRUE)
            ),
            weighted_mean = if (identical(weights, "linear_trend")) {
                "weighted_mean_linear_trend"
            } else {
                "weighted_mean_custom"
            },
            custom = NA_character_
        )
    }
    payload <- list(
        schema = "epwshiftr-climate-aggregate-1",
        method = method,
        id = resolved_id,
        probs = if (identical(method, "quantile")) as.numeric(probs) else NULL,
        type = if (identical(method, "quantile")) as.integer(type) else NULL,
        trim = if (identical(method, "trimmed_mean")) {
            as.numeric(trim)
        } else {
            NULL
        },
        weights = if (identical(method, "weighted_mean")) {
            if (identical(weights, "linear_trend")) {
                "linear_trend"
            } else {
                list(
                    years = names(weights),
                    values = unname(as.numeric(weights))
                )
            }
        } else {
            NULL
        },
        fn_hash = if (identical(method, "custom")) fn_hash else ""
    )
    list(
        id = resolved_id,
        cache_key = state__hash_object(payload, version = 2L)
    )
}
# }}}

# Validate one ClimateAggregateSpec instance across construction and mutation.
# climate_agg__spec_error {{{
climate_agg__spec_error <- function(self) {
    if (
        length(self@method) != 1L ||
            is.na(self@method) ||
            !self@method %in% CLIMATE_AGG__METHODS
    ) {
        return(sprintf(
            "`method` must be one of %s.",
            paste(CLIMATE_AGG__METHODS, collapse = ", ")
        ))
    }
    if (!checkmate::test_string(self@id, min.chars = 1L)) {
        return("`id` must be a non-empty character string.")
    }
    if (!checkmate::test_string(self@cache_key, min.chars = 1L)) {
        return("`cache_key` must be a non-empty character string.")
    }
    if (identical(self@method, "quantile")) {
        if (
            !checkmate::test_number(
                self@probs,
                lower = 0,
                upper = 1,
                finite = TRUE
            )
        ) {
            return("`probs` must be a finite number in [0, 1].")
        }
        if (!checkmate::test_int(self@type, lower = 1L, upper = 9L)) {
            return("`type` must be an integer in 1:9.")
        }
    }
    if (identical(self@method, "trimmed_mean")) {
        if (
            !checkmate::test_number(
                self@trim,
                lower = 0,
                upper = 0.5,
                finite = TRUE
            )
        ) {
            return("`trim` must be a finite number in [0, 0.5].")
        }
    }
    if (identical(self@method, "weighted_mean")) {
        if (!identical(self@weights, "linear_trend")) {
            w <- self@weights
            if (
                !is.numeric(w) ||
                    !length(w) ||
                    is.null(names(w)) ||
                    anyNA(w) ||
                    any(!is.finite(w)) ||
                    any(w < 0) ||
                    collapse::fsum(as.numeric(w)) <= 0
            ) {
                return(
                    "`weights` must be `linear_trend` or a valid named non-negative numeric vector."
                )
            }
        }
    }
    if (identical(self@method, "custom")) {
        if (!checkmate::test_string(self@fn_hash, min.chars = 1L)) {
            return("Custom climate aggregation requires a non-empty `fn_hash`.")
        }
        if (!is.null(self@fn) && !is.function(self@fn)) {
            return("`fn` must be a function or NULL for restored metadata.")
        }
    }
    NULL
}
# }}}

# Internal S7 specification for signal-level multi-year climate aggregation.
# ClimateAggregateSpec {{{
ClimateAggregateSpec <- S7::new_class(
    "ClimateAggregateSpec",
    parent = S7::S7_object,
    properties = list(
        method = S7::new_property(S7::class_character),
        id = S7::new_property(S7::class_character),
        probs = S7::new_property(S7::class_any, default = NULL),
        type = S7::new_property(S7::class_integer, default = 7L),
        trim = S7::new_property(S7::class_any, default = NULL),
        weights = S7::new_property(S7::class_any, default = NULL),
        fn = S7::new_property(S7::class_any, default = NULL),
        fn_hash = S7::new_property(S7::class_character, default = ""),
        cache_key = S7::new_property(S7::class_character)
    ),
    validator = climate_agg__spec_error
)
# }}}

# Print a concise summary of a signal-level climate aggregation specification.
# S7::method(print, ClimateAggregateSpec) {{{
S7::method(print, ClimateAggregateSpec) <- function(x, ...) {
    facts <- list(
        "Method" = x@method,
        "ID" = x@id
    )
    if (identical(x@method, "quantile")) {
        facts[["Quantile"]] <- sprintf(
            "p = %s (type %d)",
            format(x@probs, trim = TRUE),
            x@type
        )
    } else if (identical(x@method, "trimmed_mean")) {
        facts[["Trim"]] <- format(x@trim, trim = TRUE)
    } else if (identical(x@method, "weighted_mean")) {
        facts[["Weights"]] <- if (identical(x@weights, "linear_trend")) {
            "linear_trend"
        } else {
            sprintf("%d named year weight(s)", length(x@weights))
        }
    } else if (identical(x@method, "custom")) {
        facts[["Function hash"]] <- substr(x@fn_hash, 1L, 12L)
    }
    esg__print_header("Climate Aggregation Spec")
    esg__print_facts(facts)
    invisible(x)
}
# }}}

#' Configure signal-level multi-year climate aggregation
#'
#' Construct a validated specification controlling how multi-year GCM climate
#' values (such as all January values or circular daily-window samples across
#' 2041--2060) are summarized into a period climatology inside monthly and
#' daily transformation methods.
#'
#' @param method Multi-year aggregation strategy:
#'   * `"mean"` (default): arithmetic mean across finite samples (bit-for-bit
#'     identical to standard climatology averaging).
#'   * `"median"`: sample median across finite samples (`collapse::fmedian()`),
#'     robust against single-year outliers.
#'   * `"quantile"`: sample quantile at `probs` using `stats::quantile()` type
#'     `type` (for example `probs = 0.9` for a warm P90 climate signal).
#'   * `"trimmed_mean"`: symmetric trimmed arithmetic mean discarding fraction
#'     `trim` from each tail.
#'   * `"weighted_mean"`: year-weighted arithmetic mean using either
#'     `weights = "linear_trend"` (weights increasing linearly across sorted
#'     years in each period) or a named non-negative numeric vector keyed by
#'     calendar year strings (for example `c("2041" = 1, "2042" = 2)`).
#'   * `"custom"`: user-supplied aggregation function `fn(x, years)` (or
#'     `fn(x)`) paired with a mandatory explicit `id`. The `id` and normalized
#'     function hash enter the cache key and output receipt.
#' @param probs Numeric probability in `[0, 1]` used when `method = "quantile"`
#'   (default `0.5`).
#' @param type Quantile algorithm integer in `1:9` passed to
#'   [stats::quantile()] when `method = "quantile"` (default `7L`).
#' @param trim Fraction of observations in `[0, 0.5]` trimmed from each end
#'   when `method = "trimmed_mean"` (default `0.1`).
#' @param weights Weight specification for `method = "weighted_mean"`: either
#'   `"linear_trend"` (default) or a named non-negative numeric vector keyed by
#'   calendar year strings.
#' @param fn User-supplied function for `method = "custom"`. Receives the
#'   finite numeric vector `x` (and, when `fn` accepts a second argument or
#'   `...`, the aligned integer vector `years`), and must return a single
#'   finite numeric scalar.
#' @param id Explicit identifier string required when `method = "custom"` (and
#'   optional override for built-in methods). Must start with an alphanumeric
#'   character and contain only `[A-Za-z0-9._-]`.
#'
#' @return A `ClimateAggregateSpec` specification object.
#'
#' @details
#' For non-linear marginal aggregators (`"median"`, `"quantile"`, `"custom"`),
#' aggregating `tas`, `tasmin`, and `tasmax` independently can occasionally
#' invert `tasmin <= tas <= tasmax`. Backends automatically guard and repair
#' such inversions and record an explicit diagnostic warning.
#'
#' Distribution-mapping and multi-year sequence methods (such as
#' `daily_transform("qdm", output = "multi_year")` or
#' `hourly_transform("kernel_qdm")`) operate on the full multi-year sample
#' distribution rather than a pre-collapsed climatology; use [epw_aggregate()]
#' and [shift_epw_aggregate()] to aggregate their annual EPW outputs instead.
#'
#' @seealso [monthly_transform()], [daily_transform()], [epw_aggregate()],
#'   [shift_epw_aggregate()]
#' @export
# climate_aggregate {{{
climate_aggregate <- function(
    method = c(
        "mean",
        "median",
        "quantile",
        "trimmed_mean",
        "weighted_mean",
        "custom"
    ),
    probs = 0.5,
    type = 7L,
    trim = 0.1,
    weights = "linear_trend",
    fn = NULL,
    id = NULL
) {
    method <- match.arg(method)
    if (!is.null(id)) {
        checkmate::assert_string(
            id,
            pattern = "^[A-Za-z0-9][A-Za-z0-9._-]*$"
        )
    }

    resolved_probs <- NULL
    resolved_type <- 7L
    resolved_trim <- NULL
    resolved_weights <- NULL
    resolved_fn <- NULL
    fn_hash <- ""

    if (identical(method, "quantile")) {
        checkmate::assert_number(probs, lower = 0, upper = 1, finite = TRUE)
        checkmate::assert_int(type, lower = 1L, upper = 9L)
        resolved_probs <- as.numeric(probs)
        resolved_type <- as.integer(type)
    } else if (identical(method, "trimmed_mean")) {
        checkmate::assert_number(trim, lower = 0, upper = 0.5, finite = TRUE)
        resolved_trim <- as.numeric(trim)
    } else if (identical(method, "weighted_mean")) {
        resolved_weights <- climate_agg__normalize_weights(weights)
    } else if (identical(method, "custom")) {
        if (is.null(id)) {
            cli::cli_abort(
                '`climate_aggregate("custom")` requires an explicit non-empty `id` for cache and receipt provenance.'
            )
        }
        checkmate::assert_function(fn)
        fmls <- formals(fn)
        if (!length(fmls)) {
            cli::cli_abort(
                "`fn` must accept at least one argument `(x)` or `(x, years)`."
            )
        }
        resolved_fn <- fn
        fn_hash <- climate_agg__fn_hash(fn)
    }

    ident <- climate_agg__identity(
        method = method,
        id = id,
        probs = resolved_probs,
        type = resolved_type,
        trim = resolved_trim,
        weights = resolved_weights,
        fn_hash = fn_hash
    )
    if (identical(method, "custom")) {
        assign(ident$cache_key, resolved_fn, envir = CLIMATE_AGG__FN_REGISTRY)
    }

    ClimateAggregateSpec(
        method = method,
        id = ident$id,
        probs = resolved_probs,
        type = resolved_type,
        trim = resolved_trim,
        weights = resolved_weights,
        fn = resolved_fn,
        fn_hash = fn_hash,
        cache_key = ident$cache_key
    )
}
# }}}

# Return TRUE when a ClimateAggregateSpec represents the canonical default
# arithmetic mean (enabling zero-overhead bit-for-bit fast paths and preserving
# existing cache keys).
# climate_agg__is_default_mean {{{
climate_agg__is_default_mean <- function(spec) {
    if (is.null(spec) || identical(spec, "mean")) {
        return(TRUE)
    }
    if (S7::S7_inherits(spec, ClimateAggregateSpec)) {
        return(
            identical(spec@method, "mean") && identical(spec@id, "mean")
        )
    }
    if (is.list(spec) && isTRUE(spec[[".__epwshiftr_climate_aggregate__"]])) {
        return(
            identical(spec$method, "mean") && identical(spec$id, "mean")
        )
    }
    FALSE
}
# }}}

# Resolve an aligned integer calendar-year vector from a climate table,
# prioritizing native CF year (`cf_year`) over surrogate `year` and UTC-formatted
# `time` timestamps so non-Gregorian calendars stay exact.
# climate_agg__resolve_years {{{
climate_agg__resolve_years <- function(dt) {
    if ("cf_year" %in% names(dt)) {
        return(as.integer(dt[["cf_year"]]))
    }
    if ("year" %in% names(dt)) {
        return(as.integer(dt[["year"]]))
    }
    if ("time" %in% names(dt)) {
        return(as.integer(format(dt[["time"]], "%Y", tz = "UTC")))
    }
    NULL
}
# }}}

# Resolve the effective ClimateAggregateSpec for a specific climate input role.
# Observed references always use canonical arithmetic mean. Historical GCM
# periods fall back to canonical mean when an explicit year-keyed weight map
# does not cover the historical period's years (for example, when callers
# supply weights keyed to future period years such as 2041:2060).
# climate_agg__for_role {{{
climate_agg__for_role <- function(
    spec,
    role = c("model_future", "model_historical", "observed_reference"),
    available_years = NULL
) {
    role <- match.arg(role)
    agg <- climate_agg__normalize(spec)
    if (climate_agg__is_default_mean(agg)) {
        return(agg)
    }
    if (identical(role, "observed_reference")) {
        return(climate_aggregate("mean"))
    }
    if (
        identical(role, "model_historical") &&
            identical(agg@method, "weighted_mean") &&
            !identical(agg@weights, "linear_trend") &&
            !is.null(available_years)
    ) {
        yrs <- collapse::funique(
            collapse::na_rm(as.integer(available_years)),
            sort = FALSE
        )
        if (length(yrs)) {
            w_years <- as.integer(names(agg@weights))
            if (anyNA(collapse::fmatch(yrs, w_years, overid = 2L))) {
                return(climate_aggregate("mean"))
            }
        }
    }
    agg
}
# }}}

# Serialize a ClimateAggregateSpec into a plain JSON-safe list for persistence
# inside recipe options, workflow snapshots, and receipts.
# climate_agg__to_spec {{{
climate_agg__to_spec <- function(spec) {
    if (is.null(spec)) {
        return(NULL)
    }
    if (is.list(spec) && isTRUE(spec[[".__epwshiftr_climate_aggregate__"]])) {
        return(spec)
    }
    if (!S7::S7_inherits(spec, ClimateAggregateSpec)) {
        cli::cli_abort(
            "`climate_aggregate` must be created by {.fn climate_aggregate}."
        )
    }
    if (identical(spec@method, "custom") && is.function(spec@fn)) {
        assign(spec@cache_key, spec@fn, envir = CLIMATE_AGG__FN_REGISTRY)
    }
    weights_payload <- if (identical(spec@method, "weighted_mean")) {
        if (identical(spec@weights, "linear_trend")) {
            "linear_trend"
        } else {
            list(
                years = as.character(names(spec@weights)),
                values = unname(as.numeric(spec@weights))
            )
        }
    } else {
        NULL
    }
    list(
        .__epwshiftr_climate_aggregate__ = TRUE,
        method = spec@method,
        id = spec@id,
        probs = spec@probs,
        type = as.integer(spec@type),
        trim = spec@trim,
        weights = weights_payload,
        fn_hash = spec@fn_hash,
        cache_key = spec@cache_key
    )
}
# }}}

# Restore a ClimateAggregateSpec from a persisted plain-list descriptor.
# Built-in specs reconstruct identically across sessions; custom specs restore
# their live closure from the process registry when available.
# climate_agg__from_spec {{{
climate_agg__from_spec <- function(x) {
    if (is.null(x)) {
        return(NULL)
    }
    if (S7::S7_inherits(x, ClimateAggregateSpec)) {
        return(x)
    }
    if (!is.list(x) || !isTRUE(x[[".__epwshiftr_climate_aggregate__"]])) {
        cli::cli_abort("Invalid persisted climate aggregation specification.")
    }
    method <- as.character(x$method)[[1L]]
    id <- as.character(x$id)[[1L]]
    if (identical(method, "mean")) {
        return(climate_aggregate("mean", id = id))
    }
    if (identical(method, "median")) {
        return(climate_aggregate("median", id = id))
    }
    if (identical(method, "quantile")) {
        return(climate_aggregate(
            "quantile",
            probs = as.numeric(x$probs)[[1L]],
            type = as.integer(x$type)[[1L]],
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
        w <- if (identical(x$weights, "linear_trend")) {
            "linear_trend"
        } else {
            stats::setNames(
                as.numeric(unlist(x$weights$values, use.names = FALSE)),
                as.character(unlist(x$weights$years, use.names = FALSE))
            )
        }
        return(climate_aggregate("weighted_mean", weights = w, id = id))
    }
    if (identical(method, "custom")) {
        cache_key <- as.character(x$cache_key)[[1L]]
        fn <- if (
            exists(
                cache_key,
                envir = CLIMATE_AGG__FN_REGISTRY,
                inherits = FALSE
            )
        ) {
            get(cache_key, envir = CLIMATE_AGG__FN_REGISTRY, inherits = FALSE)
        } else {
            NULL
        }
        return(ClimateAggregateSpec(
            method = "custom",
            id = id,
            probs = NULL,
            type = 7L,
            trim = NULL,
            weights = NULL,
            fn = fn,
            fn_hash = as.character(x$fn_hash)[[1L]],
            cache_key = cache_key
        ))
    }
    cli::cli_abort(
        "Unknown persisted climate aggregation method {.val {method}}."
    )
}
# }}}

# Normalize NULL, string shorthand, serialized descriptor, or
# ClimateAggregateSpec into a validated ClimateAggregateSpec.
# climate_agg__normalize {{{
climate_agg__normalize <- function(x = NULL) {
    if (is.null(x)) {
        return(climate_aggregate("mean"))
    }
    if (S7::S7_inherits(x, ClimateAggregateSpec)) {
        return(x)
    }
    if (is.character(x) && length(x) == 1L && !is.na(x)) {
        if (x %in% c("mean", "median")) {
            return(climate_aggregate(x))
        }
        cli::cli_abort(c(
            "String shorthand for `climate_aggregate` only supports {.val mean} or {.val median}.",
            "i" = "Use {.fn climate_aggregate} to configure {.val {x}} with its parameters."
        ))
    }
    if (is.list(x) && isTRUE(x[[".__epwshiftr_climate_aggregate__"]])) {
        return(climate_agg__from_spec(x))
    }
    cli::cli_abort(
        "`climate_aggregate` must be NULL, {.val mean}, {.val median}, or a {.cls ClimateAggregateSpec} created by {.fn climate_aggregate}."
    )
}
# }}}

# Normalize a climate_aggregate option value for storage inside recipe options.
# Returns NULL for default "mean" so canonical default recipes remain identical
# to legacy option envelopes and preserve every existing cache key.
# climate_agg__option_value {{{
climate_agg__option_value <- function(x = NULL) {
    if (is.null(x)) {
        return(NULL)
    }
    spec <- climate_agg__normalize(x)
    if (climate_agg__is_default_mean(spec)) {
        return(NULL)
    }
    climate_agg__to_spec(spec)
}
# }}}

# Resolve per-observation weights from a parallel integer year vector for
# climate_aggregate("weighted_mean"). Fails explicitly if any required year
# lacks a declared weight rather than silently zero-filling.
# climate_agg__row_weights {{{
climate_agg__row_weights <- function(years, weights) {
    if (is.null(years)) {
        cli::cli_abort(
            "`climate_aggregate(\"weighted_mean\")` requires calendar year metadata alongside climate values."
        )
    }
    yrs <- as.integer(years)
    if (anyNA(yrs)) {
        cli::cli_abort(
            "`climate_aggregate(\"weighted_mean\")` received missing calendar year values."
        )
    }
    if (identical(weights, "linear_trend")) {
        u_yrs <- collapse::funique(yrs, sort = TRUE)
        k <- length(u_yrs)
        if (k <= 1L) {
            return(rep.int(1, length(yrs)))
        }
        idx <- collapse::fmatch(yrs, u_yrs, overid = 2L)
        return(as.numeric(idx) / collapse::fsum(seq_len(k)))
    }
    w_years <- as.integer(names(weights))
    idx <- collapse::fmatch(yrs, w_years, overid = 2L)
    if (anyNA(idx)) {
        missing_yrs <- collapse::funique(
            yrs[collapse::whichNA(idx)],
            sort = TRUE
        )
        cli::cli_abort(c(
            "Calendar year(s) missing from `climate_aggregate(\"weighted_mean\", weights = ...)`: {.val {missing_yrs}}.",
            "i" = "Provide an explicit non-negative weight for every year in the target period or use `weights = \"linear_trend\"`."
        ))
    }
    as.numeric(weights)[idx]
}
# }}}

# Invoke a custom aggregation closure on one finite vector and optional year
# vector, strictly validating that it returns a single finite numeric scalar.
# climate_agg__call_custom {{{
climate_agg__call_custom <- function(spec, vals, yrs = NULL) {
    fn <- spec@fn
    if (is.null(fn)) {
        cli::cli_abort(c(
            "Custom `climate_aggregate` function {.val {spec@id}} is not registered in this R session.",
            "i" = "Re-create the transform with `climate_aggregate(\"custom\", id = ..., fn = ...)` before recomputing."
        ))
    }
    fmls <- formals(fn)
    takes_years <- length(fmls) >= 2L || "..." %in% names(fmls)
    res <- if (takes_years) {
        fn(vals, yrs)
    } else {
        fn(vals)
    }
    if (
        !is.numeric(res) ||
            length(res) != 1L ||
            is.na(res) ||
            !is.finite(res)
    ) {
        cli::cli_abort(
            "Custom `climate_aggregate` function {.val {spec@id}} must return a single finite numeric scalar."
        )
    }
    as.numeric(res)
}
# }}}

# Aggregate one numeric vector (with optional aligned calendar years) using a
# ClimateAggregateSpec. Non-finite values are excluded; empty inputs yield NA.
# climate_agg__apply_vector {{{
climate_agg__apply_vector <- function(x, years = NULL, spec = NULL) {
    spec <- climate_agg__normalize(spec)
    x_num <- as.numeric(x)
    keep <- is.finite(x_num)
    if (!any(keep)) {
        return(NA_real_)
    }
    vals <- x_num[keep]
    yrs <- if (!is.null(years)) as.integer(years)[keep] else NULL

    switch(
        spec@method,
        mean = mean(vals),
        median = collapse::fmedian(vals, na.rm = FALSE),
        quantile = as.numeric(stats::quantile(
            vals,
            probs = spec@probs,
            type = spec@type,
            na.rm = FALSE,
            names = FALSE
        )),
        trimmed_mean = mean(vals, trim = spec@trim),
        weighted_mean = {
            w <- climate_agg__row_weights(yrs, spec@weights)
            if (collapse::fsum(w) <= 0) {
                NA_real_
            } else {
                collapse::fmean(vals, w = w, na.rm = FALSE)
            }
        },
        custom = climate_agg__call_custom(spec, vals, yrs)
    )
}
# }}}

# Aggregate a numeric vector across a collapse::GRP grouping using a
# ClimateAggregateSpec. Preserves exact collapse::fmean() parity for "mean".
# climate_agg__apply_grouped {{{
climate_agg__apply_grouped <- function(x, g, years = NULL, spec = NULL) {
    spec <- climate_agg__normalize(spec)
    val_clean <- collapse::replace_inf(as.numeric(x), value = NA_real_)
    if (identical(spec@method, "mean")) {
        return(collapse::fmean(
            val_clean,
            g = g,
            na.rm = TRUE,
            use.g.names = FALSE
        ))
    }
    if (identical(spec@method, "median")) {
        return(collapse::fmedian(
            val_clean,
            g = g,
            na.rm = TRUE,
            use.g.names = FALSE
        ))
    }
    if (identical(spec@method, "weighted_mean")) {
        if (is.null(years)) {
            climate_agg__row_weights(NULL, spec@weights)
        }
        if (identical(spec@weights, "linear_trend")) {
            # Linear trend weights are computed over each group's unique years
            # so multi-period inputs (e.g. 2041:2060 and 2081:2100 in one table)
            # each receive their own 1..K trend weights cleanly.
            val_groups <- collapse::gsplit(val_clean, g, use.g.names = FALSE)
            yr_groups <- collapse::gsplit(
                as.integer(years),
                g,
                use.g.names = FALSE
            )
            n_grp <- length(val_groups)
            out <- rep.int(NA_real_, n_grp)
            for (i in seq_len(n_grp)) {
                out[[i]] <- climate_agg__apply_vector(
                    val_groups[[i]],
                    years = yr_groups[[i]],
                    spec = spec
                )
            }
            return(out)
        }
        finite_idx <- collapse::whichNA(val_clean, invert = TRUE)
        if (!length(finite_idx)) {
            return(rep.int(NA_real_, g$N.groups))
        }
        w <- rep.int(0, length(val_clean))
        w[finite_idx] <- climate_agg__row_weights(
            years[finite_idx],
            spec@weights
        )
        out <- collapse::fmean(
            val_clean,
            g = g,
            w = w,
            na.rm = TRUE,
            use.g.names = FALSE
        )
        w_sum <- collapse::fsum(w, g = g, na.rm = TRUE, use.g.names = FALSE)
        zero_w <- which(!is.finite(out) | w_sum <= 0)
        if (length(zero_w)) {
            out[zero_w] <- NA_real_
        }
        return(out)
    }

    val_groups <- collapse::gsplit(val_clean, g, use.g.names = FALSE)
    yr_groups <- if (!is.null(years)) {
        collapse::gsplit(as.integer(years), g, use.g.names = FALSE)
    } else {
        NULL
    }
    n_grp <- length(val_groups)
    out <- rep.int(NA_real_, n_grp)
    for (i in seq_len(n_grp)) {
        out[[i]] <- climate_agg__apply_vector(
            val_groups[[i]],
            years = if (!is.null(yr_groups)) yr_groups[[i]] else NULL,
            spec = spec
        )
    }
    out
}
# }}}

# Guard and repair marginal temperature-ordering inversions (tasmin <= tas <=
# tasmax) that can arise when applying non-linear aggregators (median,
# quantile, or custom functions) independently to tas, tasmin, and tasmax.
# Returns repaired vectors plus exact violation counts for diagnostics.
# climate_agg__repair_temp_order {{{
climate_agg__repair_temp_order <- function(tas, tasmin, tasmax) {
    tas_num <- as.numeric(tas)
    min_num <- as.numeric(tasmin)
    max_num <- as.numeric(tasmax)
    low_viol <- is.finite(tas_num) & is.finite(min_num) & (min_num > tas_num)
    high_viol <- is.finite(tas_num) & is.finite(max_num) & (max_num < tas_num)
    pair_viol <- !is.finite(tas_num) &
        is.finite(min_num) &
        is.finite(max_num) &
        (min_num > max_num)
    if (any(low_viol)) {
        min_num[low_viol] <- tas_num[low_viol]
    }
    if (any(high_viol)) {
        max_num[high_viol] <- tas_num[high_viol]
    }
    if (any(pair_viol)) {
        mid <- (min_num[pair_viol] + max_num[pair_viol]) / 2
        min_num[pair_viol] <- mid
        max_num[pair_viol] <- mid
    }
    list(
        tasmin = min_num,
        tasmax = max_num,
        n_repaired = as.integer(sum(low_viol | high_viol | pair_viol)),
        low_idx = which(low_viol | pair_viol),
        high_idx = which(high_viol | pair_viol)
    )
}
# }}}

# vim: fdm=marker :
