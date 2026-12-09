#' @include state-primitives.R
NULL

# Deterministic, path-independent product identifier construction shared across
# future EPW outputs, multi-year aggregated EPWs, and downstream reproducibility
# locks. Every product_id uses '--' to separate sanitized human-readable
# semantic segments from a trailing 12-character lowercase SHA-256 content hash
# computed over recursively canonicalized JSON.

PRODUCT_ID_SCHEMA <- "epwshiftr-product-id-1"
PRODUCT_ID_HASH_LENGTH <- 12L

# Sanitize one scalar metadata value into a '--'-safe readable segment.
# Any character outside [A-Za-z0-9._-] becomes '-', runs of two or more
# hyphens collapse to a single '-' so '--' remains strictly reserved as the
# segment delimiter, and NA/empty inputs return NA_character_.
# product_id__token {{{
product_id__token <- function(x) {
    val <- state__nonempty_chr1(x, default = NA_character_)
    if (is.na(val)) {
        return(NA_character_)
    }
    val <- trimws(val)
    if (!nzchar(val)) {
        return(NA_character_)
    }
    val <- gsub("[^A-Za-z0-9._-]+", "-", val)
    val <- gsub("-{2,}", "-", val)
    val <- gsub("^-+|-+$", "", val)
    if (!nzchar(val)) {
        return(NA_character_)
    }
    val
}
# }}}

# Coerce a scalar value to trimmed non-empty character or NULL for canonical
# JSON hashing so NA, "", and NULL hash identically.
# product_id__scalar_chr {{{
product_id__scalar_chr <- function(x, default = NULL) {
    val <- state__nonempty_chr1(x, default = NA_character_)
    if (is.na(val)) {
        return(default)
    }
    val <- trimws(val)
    if (!nzchar(val)) default else val
}
# }}}

# Coerce a scalar integer value or return default (NULL when absent/NA).
# product_id__scalar_int {{{
product_id__scalar_int <- function(x, default = NULL) {
    if (is.null(x) || !length(x)) {
        return(default)
    }
    val <- suppressWarnings(as.integer(x[[1L]]))
    if (!length(val) || is.na(val)) {
        return(default)
    }
    val
}
# }}}

# Recursively canonicalize an R object so hash digests are deterministic across
# R versions, locales, and list key insertion orders. Named vectors become
# key-sorted lists so jsonlite preserves names; data frames become key-sorted
# column lists; functions reduce to a source-text hash.
# product_id__canonicalize {{{
product_id__canonicalize <- function(x) {
    if (is.null(x)) {
        return(NULL)
    }
    if (is.function(x)) {
        return(list(
            `__fn_hash` = state__hash(
                paste(deparse(args(x)), collapse = "\n"),
                paste(deparse(body(x)), collapse = "\n")
            )
        ))
    }
    if (inherits(x, "POSIXt")) {
        return(format(x, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"))
    }
    if (inherits(x, "Date")) {
        return(format(x, "%Y-%m-%d"))
    }
    if (is.factor(x)) {
        x <- as.character(x)
    }
    if (is.data.frame(x)) {
        cols <- names(x)
        if (!length(cols)) {
            return(stats::setNames(list(), character()))
        }
        ord <- order(cols, method = "radix")
        out <- lapply(cols[ord], function(col) {
            product_id__canonicalize(x[[col]])
        })
        names(out) <- cols[ord]
        return(out)
    }
    if (is.list(x)) {
        if (!length(x)) {
            return(
                if (is.null(names(x))) {
                    list()
                } else {
                    stats::setNames(list(), character())
                }
            )
        }
        nms <- names(x)
        if (!is.null(nms)) {
            ord <- order(nms, method = "radix")
            out <- lapply(x[ord], product_id__canonicalize)
            names(out) <- nms[ord]
            return(out)
        }
        return(lapply(x, product_id__canonicalize))
    }
    if (is.atomic(x)) {
        if (is.double(x)) {
            # Normalize negative zero to positive zero for byte-stable JSON.
            neg_zero <- !is.na(x) & x == 0
            if (any(neg_zero)) {
                x[neg_zero] <- 0
            }
        }
        nms <- names(x)
        if (!is.null(nms) && length(x) > 0L) {
            ord <- order(nms, method = "radix")
            out <- as.list(unname(x[ord]))
            names(out) <- nms[ord]
            return(lapply(out, product_id__canonicalize))
        }
        return(unname(x))
    }
    as.character(x)
}
# }}}

# Encode a payload into canonical compact JSON with fixed floating precision
# and deterministic ASCII key ordering.
# product_id__canonical_json {{{
product_id__canonical_json <- function(payload) {
    as.character(jsonlite::toJSON(
        product_id__canonicalize(payload),
        auto_unbox = TRUE,
        null = "null",
        na = "null",
        digits = 15
    ))
}
# }}}

# Compute the truncated lowercase SHA-256 hex digest of a canonical payload.
# product_id__short_hash {{{
product_id__short_hash <- function(payload, length = PRODUCT_ID_HASH_LENGTH) {
    checkmate::assert_count(length, positive = TRUE)
    digest <- state__checksum_bytes(
        charToRaw(product_id__canonical_json(payload)),
        "sha256"
    )
    substr(digest, 1L, as.integer(length))
}
# }}}

# Combine sanitized semantic prefix segments and a canonical short hash using
# '--' as the sole delimiter.
# product_id__assemble {{{
product_id__assemble <- function(
    segments,
    payload,
    hash_length = PRODUCT_ID_HASH_LENGTH
) {
    tokens <- vapply(segments, product_id__token, character(1L))
    tokens <- tokens[!is.na(tokens) & nzchar(tokens)]
    hash <- product_id__short_hash(payload, length = hash_length)
    paste(c(tokens, hash), collapse = "--")
}
# }}}

# Resolve canonical scientific transform identity from a persisted recipe JSON
# object and optional explicit method/scale/reconstruction metadata so
# ShiftOutputs, ShiftRun, and ShiftBatch produce identical transform hashes.
# product_id__resolve_transform_identity {{{
product_id__resolve_transform_identity <- function(
    recipe = NULL,
    method = NULL,
    scale = NULL,
    reconstruction = NULL
) {
    if (is.character(recipe) && length(recipe) == 1L) {
        recipe <- if (!is.na(recipe) && nzchar(recipe)) {
            tryCatch(
                jsonlite::fromJSON(recipe, simplifyVector = FALSE),
                error = function(e) NULL
            )
        } else {
            NULL
        }
    }
    if (!is.list(recipe)) {
        recipe <- list()
    }

    recipe_name <- product_id__scalar_chr(
        state__coalesce(recipe$name, recipe$recipe_spec)
    )
    resolved_method <- product_id__scalar_chr(method)
    resolved_scale <- product_id__scalar_chr(scale)
    resolved_recon <- product_id__scalar_chr(reconstruction)

    if (
        !is.null(recipe_name) &&
            (is.null(resolved_method) ||
                is.null(resolved_scale) ||
                is.null(resolved_recon))
    ) {
        catalog <- tryCatch(
            weather_method__catalog(),
            error = function(e) list()
        )
        entry <- catalog[[tolower(recipe_name)]]
        if (is.list(entry)) {
            if (is.null(resolved_method)) {
                resolved_method <- product_id__scalar_chr(entry$method)
            }
            if (is.null(resolved_scale)) {
                resolved_scale <- product_id__scalar_chr(entry$scale)
            }
            if (is.null(resolved_recon)) {
                resolved_recon <- product_id__scalar_chr(entry$reconstruction)
            }
        }
    }

    list(
        scale = resolved_scale,
        method = resolved_method,
        reconstruction = resolved_recon,
        recipe = recipe_name,
        recipe_version = product_id__scalar_int(recipe$recipe_version),
        backend = product_id__scalar_chr(recipe$backend),
        profile = product_id__scalar_chr(recipe$profile),
        methods = if (is.list(recipe$methods) && length(recipe$methods)) {
            recipe$methods
        } else {
            NULL
        },
        options = if (is.list(recipe$options) && length(recipe$options)) {
            recipe$options
        } else {
            NULL
        },
        policy = if (is.list(recipe$policy) && length(recipe$policy)) {
            recipe$policy
        } else {
            NULL
        }
    )
}
# }}}

# Normalize integer years from an atomic vector, list, or JSON array string
# into a sorted unique integer vector (or NULL when empty/unparseable).
# product_id__canonical_years {{{
product_id__canonical_years <- function(x) {
    if (is.null(x) || !length(x)) {
        return(NULL)
    }
    if (is.character(x) && length(x) == 1L) {
        val <- trimws(x)
        if (is.na(val) || !nzchar(val)) {
            return(NULL)
        }
        x <- tryCatch(
            jsonlite::fromJSON(val, simplifyVector = TRUE),
            error = function(e) suppressWarnings(as.integer(val))
        )
    } else if (is.character(x)) {
        x <- unlist(
            lapply(x, function(el) {
                if (is.na(el) || !nzchar(trimws(el))) {
                    return(integer())
                }
                tryCatch(
                    jsonlite::fromJSON(el, simplifyVector = TRUE),
                    error = function(e) suppressWarnings(as.integer(el))
                )
            }),
            use.names = FALSE
        )
    }
    raw <- suppressWarnings(as.integer(unlist(x, use.names = FALSE)))
    raw <- collapse::na_rm(raw)
    if (!length(raw)) {
        return(NULL)
    }
    collapse::funique(raw, sort = TRUE)
}
# }}}

# Normalize a character vector or list into radix-sorted unique trimmed
# non-empty strings (or NULL when empty) for order-independent JSON hashing.
# product_id__canonical_chr_set {{{
product_id__canonical_chr_set <- function(x) {
    if (is.null(x) || !length(x)) {
        return(NULL)
    }
    vals <- trimws(as.character(unlist(x, use.names = FALSE)))
    vals <- vals[!is.na(vals) & nzchar(vals)]
    if (!length(vals)) {
        return(NULL)
    }
    vals <- collapse::funique(vals, sort = FALSE)
    vals[order(vals, method = "radix")]
}
# }}}

# Extract sorted unique period labels and integer years from either a period
# data frame (`period`, `year`) or a named period-to-years list.
# product_id__extract_periods {{{
product_id__extract_periods <- function(periods) {
    if (is.null(periods) || !length(periods)) {
        return(list(period = NULL, years = NULL))
    }
    if (is.data.frame(periods)) {
        per <- if ("period" %in% names(periods)) {
            product_id__canonical_chr_set(periods[["period"]])
        } else {
            NULL
        }
        yrs <- if ("year" %in% names(periods)) {
            product_id__canonical_years(periods[["year"]])
        } else {
            NULL
        }
        return(list(period = per, years = yrs))
    }
    if (is.list(periods)) {
        return(list(
            period = product_id__canonical_chr_set(names(periods)),
            years = product_id__canonical_years(periods)
        ))
    }
    list(period = NULL, years = product_id__canonical_years(periods))
}
# }}}

# Resolve a path- and store-independent canonical model_historical reference
# identity (experiment, period, and sorted years) from a ShiftReferenceSpec or
# plain list, returning NULL when no reference applies. Query filter policies
# such as `match` are intentionally excluded so ShiftRun (shift_run.spec_json)
# and standalone ShiftOutputs (epw_climate_summary) hash identically.
# product_id__resolve_reference_identity {{{
product_id__resolve_reference_identity <- function(reference = NULL) {
    if (is.null(reference)) {
        return(NULL)
    }
    if (S7::S7_inherits(reference, ShiftReferenceSpec)) {
        per_info <- product_id__extract_periods(reference@periods)
        reference <- list(
            experiment = reference@experiment,
            period = per_info$period,
            years = per_info$years
        )
    }
    if (!is.list(reference)) {
        return(NULL)
    }
    per_info <- product_id__extract_periods(reference[["periods"]])
    experiment <- product_id__canonical_chr_set(c(
        reference[["experiment"]],
        reference[["experiment_id"]]
    ))
    period <- product_id__canonical_chr_set(c(
        reference[["period"]],
        per_info$period
    ))
    years <- product_id__canonical_years(c(
        product_id__canonical_years(reference[["years"]]),
        product_id__canonical_years(reference[["years_json"]]),
        per_info$years
    ))
    if (is.null(experiment) && is.null(period) && is.null(years)) {
        return(NULL)
    }
    list(
        experiment = experiment,
        period = period,
        years = years
    )
}
# }}}

# Parse canonical reanalysis (dataset, product) identifiers from a persisted
# table_id / dataset_id such as "reanalysis-era5-single-levels-timeseries" or
# "reanalysis-era5-land". Mixed ARCO/CDS table IDs for the same dataset and
# product collapse to a single canonical pair.
# product_id__reanalysis_from_table_id {{{
product_id__reanalysis_from_table_id <- function(table_id) {
    vals <- product_id__canonical_chr_set(table_id)
    if (is.null(vals)) {
        return(list(dataset = NULL, product = NULL))
    }
    lower_vals <- tolower(vals)
    matched <- regexec(
        "^reanalysis-([a-z0-9]+)-(.+?)(?:-timeseries)?$",
        lower_vals,
        perl = TRUE
    )
    parts <- regmatches(lower_vals, matched)
    datasets <- character()
    products <- character()
    for (p in parts) {
        if (length(p) >= 3L) {
            datasets <- c(datasets, p[[2L]])
            products <- c(products, gsub("-", "_", p[[3L]], fixed = TRUE))
        }
    }
    datasets <- product_id__canonical_chr_set(datasets)
    products <- product_id__canonical_chr_set(products)
    list(
        dataset = if (length(datasets) == 1L) datasets[[1L]] else NULL,
        product = if (length(products) == 1L) products[[1L]] else NULL
    )
}
# }}}

# Resolve a path- and store-independent canonical calibration /
# observed_reference identity for either reanalysis (dataset, product, sorted
# years) or a non-reanalysis observed climate summary (source, experiment,
# period, sorted years, variables). Transport options (`access`, `options`) and
# method-inferred `variables`/`frequency` are excluded from reanalysis identity
# so ShiftRun (`shift_run.spec_json`), standalone ShiftOutputs
# (`epw_climate_summary`), and no-store fallback emit identical payloads.
# product_id__resolve_calibration_identity {{{
product_id__resolve_calibration_identity <- function(calibration = NULL) {
    if (is.null(calibration)) {
        return(NULL)
    }
    if (S7::S7_inherits(calibration, ShiftReanalysisSpec)) {
        calibration <- list(
            kind = "reanalysis",
            dataset = calibration@dataset,
            product = calibration@product,
            years = calibration@years
        )
    } else if (S7::S7_inherits(calibration, ShiftReferenceSpec)) {
        per_info <- product_id__extract_periods(calibration@periods)
        calibration <- list(
            kind = "observed_summary",
            experiment = calibration@experiment,
            period = per_info$period,
            years = per_info$years
        )
    }
    if (!is.list(calibration)) {
        return(NULL)
    }

    parsed_table <- product_id__reanalysis_from_table_id(
        calibration[["table_id"]]
    )
    variant_vals <- product_id__canonical_chr_set(
        calibration[["variant_label"]]
    )
    is_reanalysis_variant <- !is.null(variant_vals) &&
        identical(tolower(variant_vals), "reanalysis")
    is_reanalysis <- identical(
        product_id__scalar_chr(calibration[["kind"]]),
        "reanalysis"
    ) ||
        identical(
            product_id__scalar_chr(calibration[["mode"]]),
            "reanalysis"
        ) ||
        !is.null(product_id__scalar_chr(calibration[["dataset"]])) ||
        !is.null(parsed_table$dataset) ||
        is_reanalysis_variant

    per_info <- product_id__extract_periods(calibration[["periods"]])
    years <- product_id__canonical_years(c(
        product_id__canonical_years(calibration[["years"]]),
        product_id__canonical_years(calibration[["years_json"]]),
        per_info$years
    ))

    if (isTRUE(is_reanalysis)) {
        source_vals <- product_id__canonical_chr_set(c(
            calibration[["source"]],
            calibration[["source_id"]]
        ))
        source_fallback <- if (length(source_vals) == 1L) {
            source_vals[[1L]]
        } else {
            NULL
        }
        dataset <- state__coalesce(
            product_id__scalar_chr(calibration[["dataset"]]),
            state__coalesce(parsed_table$dataset, source_fallback)
        )
        if (!is.null(dataset)) {
            dataset <- tolower(dataset)
        }
        product <- state__coalesce(
            product_id__scalar_chr(calibration[["product"]]),
            parsed_table$product
        )
        if (!is.null(product)) {
            product <- gsub("-", "_", tolower(product), fixed = TRUE)
        }
        if (is.null(dataset) && is.null(product) && is.null(years)) {
            return(NULL)
        }
        return(list(
            kind = "reanalysis",
            dataset = dataset,
            product = product,
            years = years
        ))
    }

    source <- product_id__canonical_chr_set(c(
        calibration[["source"]],
        calibration[["source_id"]]
    ))
    experiment <- product_id__canonical_chr_set(c(
        calibration[["experiment"]],
        calibration[["experiment_id"]]
    ))
    period <- product_id__canonical_chr_set(c(
        calibration[["period"]],
        per_info$period
    ))
    variables <- product_id__canonical_chr_set(c(
        calibration[["variables"]],
        calibration[["variable_id"]]
    ))
    if (
        is.null(source) &&
            is.null(experiment) &&
            is.null(period) &&
            is.null(years) &&
            is.null(variables)
    ) {
        return(NULL)
    }
    list(
        kind = "observed_summary",
        source = source,
        experiment = experiment,
        period = period,
        years = years,
        variables = variables
    )
}
# }}}

# Compute the deterministic, path-independent product_id for one future EPW
# output. Strictly excludes local paths, store directories, run/morph/output
# IDs, timestamps, and package versions so identical scientific inputs produce
# the exact same identifier across output directories and package upgrades,
# while distinguishing period year spans, reference configurations, and
# calibration / observed-reference configurations.
# product_id__future_epw {{{
product_id__future_epw <- function(
    identity = list(),
    transform = NULL,
    reference = NULL,
    calibration = NULL
) {
    if (!is.list(identity)) {
        identity <- list()
    }
    if (!is.list(transform)) {
        transform <- product_id__resolve_transform_identity(transform)
    }
    if (is.null(reference)) {
        reference <- identity[["reference"]]
    }
    if (is.null(calibration)) {
        calibration <- state__coalesce(
            identity[["calibration"]],
            identity[["observed_reference"]]
        )
    }

    norm_site <- product_id__scalar_chr(identity[["site_id"]])
    norm_baseline <- product_id__scalar_chr(identity[["baseline_epw_sha256"]])
    norm_source <- product_id__scalar_chr(identity[["source_id"]])
    norm_exp <- product_id__scalar_chr(identity[["experiment_id"]])
    norm_member <- product_id__scalar_chr(identity[["variant_label"]])
    norm_grid <- product_id__scalar_chr(identity[["grid_label"]])
    norm_period <- product_id__scalar_chr(identity[["period"]])
    norm_period_years <- product_id__canonical_years(identity[["period_years"]])
    norm_extract <- product_id__scalar_chr(identity[["extraction_method"]])
    norm_type <- product_id__scalar_chr(
        identity[["output_type"]],
        default = "representative_year"
    )
    norm_seq <- product_id__scalar_chr(identity[["sequence_id"]])
    norm_year <- product_id__scalar_int(identity[["weather_year"]])
    norm_cal <- product_id__scalar_chr(identity[["calendar"]])
    norm_seed <- product_id__scalar_int(identity[["stochastic_seed"]])
    norm_members <- product_id__scalar_int(
        identity[["member_count"]],
        default = 1L
    )
    norm_reference <- product_id__resolve_reference_identity(reference)
    norm_calibration <- product_id__resolve_calibration_identity(calibration)

    method_label <- state__coalesce(
        transform$method,
        state__coalesce(transform$recipe, transform$backend)
    )
    year_label <- if (!is.null(norm_year)) as.character(norm_year) else NULL
    type_label <- if (
        !identical(norm_type, "representative_year") &&
            is.null(norm_seq) &&
            is.null(year_label)
    ) {
        norm_type
    } else {
        NULL
    }

    segments <- list(
        "future_epw",
        state__coalesce(norm_site, "site"),
        norm_source,
        norm_member,
        norm_grid,
        norm_exp,
        norm_period,
        method_label,
        norm_seq,
        year_label,
        type_label
    )

    payload <- list(
        schema = PRODUCT_ID_SCHEMA,
        kind = "future_epw",
        site_id = norm_site,
        baseline_epw_sha256 = norm_baseline,
        source_id = norm_source,
        experiment_id = norm_exp,
        variant_label = norm_member,
        grid_label = norm_grid,
        period = norm_period,
        period_years = norm_period_years,
        transform = transform,
        reference = norm_reference,
        calibration = norm_calibration,
        extraction_method = norm_extract,
        output_type = norm_type,
        sequence_id = norm_seq,
        weather_year = norm_year,
        calendar = norm_cal,
        stochastic_seed = norm_seed,
        member_count = norm_members
    )

    product_id__assemble(segments, payload)
}
# }}}

# Compute the deterministic, path-independent product_id for one multi-year
# aggregated EPW output (tmy, tmy3, xmy, select_year, custom). Changes whenever
# site identity, upstream scenario/method identity, aggregation parameters,
# custom function hash, or any input annual EPW content SHA-256 changes.
# product_id__aggregated_epw {{{
product_id__aggregated_epw <- function(
    site_id,
    agg_method,
    agg_id = NULL,
    fn_hash = NULL,
    weights = numeric(),
    boundary_smoothing_hours = 0L,
    options = list(),
    input_years = integer(),
    input_sha256s = character(),
    identity = list()
) {
    norm_site <- product_id__scalar_chr(site_id)
    norm_method <- product_id__scalar_chr(agg_method)
    norm_id <- product_id__scalar_chr(agg_id)
    norm_fn_hash <- product_id__scalar_chr(fn_hash)

    years_vec <- as.integer(input_years)
    sha_vec <- as.character(input_sha256s)
    if (length(years_vec) && length(years_vec) == length(sha_vec)) {
        ord <- order(years_vec, sha_vec, method = "radix")
        years_vec <- years_vec[ord]
        sha_vec <- sha_vec[ord]
    }

    norm_identity <- list(
        source_id = product_id__scalar_chr(identity$source_id),
        experiment_id = product_id__scalar_chr(identity$experiment_id),
        variant_label = product_id__scalar_chr(identity$variant_label),
        grid_label = product_id__scalar_chr(identity$grid_label),
        period = product_id__scalar_chr(identity$period),
        transform_method = product_id__scalar_chr(identity$transform_method),
        scale = product_id__scalar_chr(identity$scale),
        reconstruction = product_id__scalar_chr(identity$reconstruction)
    )

    id_segment <- if (!is.null(norm_id) && !identical(norm_id, norm_method)) {
        norm_id
    } else {
        NULL
    }
    segments <- list(
        "aggregated_epw",
        state__coalesce(norm_site, "site"),
        norm_identity$source_id,
        norm_identity$variant_label,
        norm_identity$grid_label,
        norm_identity$experiment_id,
        norm_identity$period,
        norm_identity$transform_method,
        norm_method,
        id_segment
    )

    payload <- list(
        schema = PRODUCT_ID_SCHEMA,
        kind = "aggregated_epw",
        site_id = norm_site,
        identity = norm_identity,
        agg_method = norm_method,
        agg_id = norm_id,
        fn_hash = norm_fn_hash,
        weights = if (length(weights)) as.list(weights) else NULL,
        boundary_smoothing_hours = product_id__scalar_int(
            boundary_smoothing_hours,
            default = 0L
        ),
        options = if (is.list(options) && length(options)) options else NULL,
        input_years = years_vec,
        input_sha256s = sha_vec
    )

    product_id__assemble(segments, payload)
}
# }}}

# vim: fdm=marker :
