#' @include shift-stage.R
NULL

# Primitive persistence helpers shared across plan and stage envelopes.
# shift_persist__periods_value {{{
shift_persist__periods_value <- function(periods) {
    if (is.null(periods)) {
        return(NULL)
    }
    periods <- shift_spec__periods_from_input(periods)
    split(as.integer(periods$year), periods$period)
}
# }}}

# shift_persist__periods_or_null {{{
shift_persist__periods_or_null <- function(x) {
    if (is.null(x)) {
        return(NULL)
    }
    if (is.list(x) && !is.data.frame(x)) {
        x <- lapply(x, function(value) {
            if (is.list(value)) unlist(value, use.names = FALSE) else value
        })
    }
    shift_spec__periods_from_input(x)
}
# }}}

# shift_persist__chr_or_null {{{
shift_persist__chr_or_null <- function(x) {
    state__chr(x, default = NULL)
}
# }}}

# shift_persist__chr_vec {{{
shift_persist__chr_vec <- function(x) {
    state__chr_vec(x)
}
# }}}

# Preserve variable names across JSON round-trips because jsonlite serializes
# named atomic vectors as arrays when auto_unbox = TRUE.
# shift_persist__named_value {{{
shift_persist__named_value <- function(x) {
    if (!is.null(names(x))) as.list(x) else x
}
# }}}

# Serialize an explicit workflow reference with the role assigned by its
# execution argument. ShiftClimate stages do not otherwise carry enough
# provenance to distinguish model output from observations.
# shift_persist__reference_spec_value {{{
shift_persist__reference_spec_value <- function(reference, role) {
    if (is.null(reference)) {
        return(NULL)
    }
    checkmate::assert_choice(role, SHIFT_REFERENCE_ROLES)
    if (S7::S7_inherits(reference, ShiftReanalysisSpec)) {
        if (!identical(role, "observed_reference")) {
            cli::cli_abort(
                "A reanalysis source cannot be persisted as {.val {role}}."
            )
        }
        return(reanalysis__spec_value(reference))
    }
    if (S7::S7_inherits(reference, ShiftClimate)) {
        return(list(
            mode = "plan",
            role = role,
            plan_id = shift_inspect__ids(reference)$plan_id,
            periods = shift_persist__periods_value(reference@meta$periods)
        ))
    }
    if (!S7::S7_inherits(reference, ShiftReferenceSpec)) {
        cli::cli_abort("Cannot persist an unsupported shift reference object.")
    }
    if (!identical(reference@role, role)) {
        cli::cli_abort(
            "Cannot persist reference role {.val {reference@role}} as {.val {role}}."
        )
    }
    list(
        mode = reference@mode,
        role = reference@role,
        plan_id = reference@plan_id,
        periods = shift_persist__periods_value(reference@periods),
        experiment = reference@experiment,
        activity = reference@activity,
        match = reference@match,
        filters = reference@filters,
        options = reference@options,
        collect = reference@collect,
        extract = reference@extract
    )
}
# }}}

# Rebuild only the reference mode that was serialized; a missing value remains
# missing and is never converted into a historical reference.
# shift_persist__reference_from_spec {{{
shift_persist__reference_from_spec <- function(spec) {
    if (is.null(spec)) {
        return(NULL)
    }
    if (is.null(spec$role)) {
        cli::cli_abort(
            "Persisted reference is missing its semantic input role."
        )
    }
    if (identical(spec$mode, "reanalysis")) {
        if (!identical(as.character(spec$role), "observed_reference")) {
            cli::cli_abort(
                "Persisted reanalysis input has an invalid semantic role."
            )
        }
        return(reanalysis__from_spec(spec))
    }
    periods <- shift_spec__periods_from_input(
        spec$periods,
        arg = "reference$periods"
    )
    if (identical(spec$mode, "plan")) {
        return(shift_reference(
            plan_id = as.character(spec$plan_id),
            periods = periods,
            role = as.character(spec$role)
        ))
    }
    if (identical(spec$mode, "historical")) {
        if (
            !identical(
                as.character(spec$role),
                "model_historical"
            )
        ) {
            cli::cli_abort(
                "Persisted automatic historical reference has an invalid semantic role."
            )
        }
        return(shift_reference__historical(
            periods = periods,
            experiment = as.character(spec$experiment),
            activity = as.character(spec$activity),
            match = as.character(spec$match),
            filters = shift_stage__coalesce(spec$filters, list()),
            options = shift_stage__coalesce(spec$options, list()),
            collect = shift_stage__coalesce(spec$collect, list()),
            extract = shift_stage__coalesce(spec$extract, list())
        ))
    }
    cli::cli_abort("Unsupported persisted reference mode: {.val {spec$mode}}.")
}
# }}}

# Serialize the complete CMIP6 identity as the sole scientific source of truth;
# the lower-level request is derived from this value when a run is resumed.
# shift_persist__climate_spec_value {{{
shift_persist__climate_spec_value <- function(climate) {
    if (is.null(climate)) {
        return(NULL)
    }
    spec <- list(
        provider = "cmip6",
        model = climate@model,
        n_models = if (is.null(climate@model)) climate@n_models else NULL,
        scenarios = climate@scenarios,
        member = climate@member,
        grid = climate@grid,
        frequency = shift_persist__named_value(climate@frequency),
        table = shift_persist__named_value(climate@table),
        activity = climate@activity,
        index_nodes = climate@index_nodes,
        data_node = climate@data_node,
        filters = climate@filters
    )
    # Omit the historical default so existing common-pool task hashes and
    # receipts remain valid. Only a different selection policy changes intent.
    if (!climate@common) {
        spec$common <- climate@common
    }
    spec
}
# }}}

# Rebuild only explicitly supported climate specifications from persisted task
# intent instead of inferring provider or model fields from request artifacts.
# shift_persist__climate_from_spec {{{
shift_persist__climate_from_spec <- function(spec) {
    if (is.null(spec)) {
        return(NULL)
    }
    if (!identical(as.character(spec$provider), "cmip6")) {
        cli::cli_abort(
            "Unsupported persisted climate provider: {.val {spec$provider}}."
        )
    }
    # Persisted specifications retain a private count field so plans created by
    # earlier development builds can be resumed through the public `model`
    # argument without reintroducing `n_models` into the user API.
    arguments <- spec[setdiff(names(spec), c("provider", "n_models"))]
    model <- if (!is.null(spec$model)) {
        shift_persist__chr_vec(spec$model)
    } else if (!is.null(spec$n_models)) {
        as.integer(unlist(spec$n_models, use.names = FALSE))
    } else {
        NULL
    }
    # Single-bracket assignment preserves an explicit NULL list element;
    # `$<- NULL` would delete it and accidentally restore the default count.
    arguments["model"] <- list(model)
    do.call(shift_cmip6, arguments)
}
# }}}

# Preserve variable names on request frequency mappings because jsonlite
# serializes named atomic vectors as arrays when automatic unboxing is enabled.
# shift_persist__request_spec_value {{{
shift_persist__request_spec_value <- function(request) {
    if (is.null(request)) {
        return(NULL)
    }
    out <- request@meta
    out$frequency <- shift_persist__named_value(out$frequency)
    out
}
# }}}

# Restore request frequencies without allowing character coercion to discard
# names from a JSON object that represents a variable-specific mapping.
# shift_persist__request_frequency_from_spec {{{
shift_persist__request_frequency_from_spec <- function(value) {
    if (is.null(value)) {
        return(NULL)
    }
    value <- unlist(value, use.names = TRUE)
    value_names <- names(value)
    value <- as.character(value)
    names(value) <- value_names
    value
}
# }}}

# Convert a plan into a canonical, JSON-safe task specification. Identical
# resumable intent resolves to the original run ID, while explicit refresh or
# overwrite requests remain distinct executions.
# shift_persist__plan_spec {{{
shift_persist__plan_spec <- function(x) {
    meta <- x@meta
    request <- meta$request@meta
    transform <- meta$transform
    control <- meta$control
    climate <- meta$climate
    epw_path <- if (
        is.character(meta$site@epw) && length(meta$site@epw) == 1L
    ) {
        normalizePath(
            path.expand(meta$site@epw),
            winslash = "/",
            mustWork = FALSE
        )
    } else {
        shift_stage__coalesce(meta$epw_identity$path, NULL)
    }
    epw_stage <- meta$epw
    if (is.list(epw_stage) && !is.null(epw_stage$export_dir)) {
        exp_str <- state__nonempty_chr1(epw_stage$export_dir, default = NULL)
        if (!is.null(exp_str)) {
            epw_stage$export_dir <- shift_path__canonical_workflow_path(exp_str)
        }
    }
    spec <- list(
        version = STATE_SHIFT_PLAN_SCHEMA_VERSION,
        # Earlier completed runs may have omitted a failed mandatory fragment.
        # Invalidate their run receipts while retaining reusable source extracts.
        coverage_version = STATE_SHIFT_PLAN_COVERAGE_VERSION,
        task = "future_epw",
        request = if (is.null(climate)) {
            shift_persist__request_spec_value(meta$request)
        } else {
            NULL
        },
        site = list(
            id = meta$site@id,
            lon = meta$site@lon,
            lat = meta$site@lat,
            label = meta$site@label,
            epw = epw_path,
            metadata = meta$site@metadata,
            identity = meta$epw_identity
        ),
        periods = shift_persist__periods_value(meta$periods),
        transform = transform__spec_value(transform),
        reference = shift_persist__reference_spec_value(
            meta$reference,
            role = "model_historical"
        ),
        observed_reference = shift_persist__reference_spec_value(
            meta$observed_reference,
            role = "observed_reference"
        ),
        climate = shift_persist__climate_spec_value(climate),
        # Runtime lock-export preference (`write_lock`) is intentionally
        # excluded from `spec` / `spec_hash` and persisted separately on
        # `shift_run.write_lock`.
        control = list(
            strict = control@strict,
            allow_partial = control@allow_partial,
            download = control@download,
            resume = control@resume,
            overwrite = control@overwrite,
            refresh = control@refresh,
            extraction_method = control@extraction_method,
            output_layout = control@output_layout,
            keep_internal_outputs = isTRUE(control@keep_internal_outputs)
        ),
        store = x@store_path,
        stages = list(
            collect = meta$collect,
            download = meta$download,
            extract = meta$extract,
            morph = meta$morph,
            epw = epw_stage
        )
    )
    # Only resolved batch children carry shared inputs; ordinary task identity
    # stays independent of batch scheduling.
    spec$stages$shared_inputs <- meta$shared_inputs
    # Candidate explanations are execution evidence, not scientific intent.
    # Child registration persists them separately before a worker is launched.
    if (!is.null(spec$stages$shared_inputs)) {
        spec$stages$shared_inputs$selection_records <- NULL
    }
    spec
}
# }}}

# Encode workflow specs with stable key order inherited from the constructor
# lists so identical scientific intent produces the same hash.
# shift_persist__spec_json {{{
shift_persist__spec_json <- function(spec) {
    as.character(jsonlite::toJSON(
        spec,
        auto_unbox = TRUE,
        null = "null",
        na = "null",
        digits = NA,
        POSIXt = "ISO8601"
    ))
}
# }}}

# Convert one site into the JSON-safe identity required by later extraction and
# morph steps. EPW objects are persisted through their backing path only.
# shift_persist__site_ref {{{
shift_persist__site_ref <- function(site) {
    if (is.null(site)) {
        return(NULL)
    }
    if (!S7::S7_inherits(site, ShiftSite)) {
        cli::cli_abort("Cannot persist a non-ShiftSite task target.")
    }
    epw <- site@epw
    epw_path <- if (shift_spec__is_epw_path(epw)) {
        normalizePath(path.expand(epw), winslash = "/", mustWork = FALSE)
    } else if (shift_spec__is_epw_object(epw)) {
        epw_file_coerce(epw)$path()
    } else {
        NULL
    }
    list(
        id = site@id,
        lon = site@lon,
        lat = site@lat,
        label = site@label,
        epw = epw_path,
        metadata = site@metadata
    )
}
# }}}

# Rebuild a persisted site without inferring or replacing a missing EPW path.
# shift_persist__site_from_ref {{{
shift_persist__site_from_ref <- function(ref) {
    if (is.null(ref)) {
        return(NULL)
    }
    shift_site(
        id = as.character(ref$id),
        lon = as.numeric(ref$lon),
        lat = as.numeric(ref$lat),
        label = shift_persist__chr_or_null(ref$label),
        epw = shift_persist__chr_or_null(ref$epw),
        metadata = shift_stage__coalesce(ref$metadata, list())
    )
}
# }}}

# Serialize a single ShiftSite, a ShiftSites collection, or a list of ShiftSite
# objects while preserving the single-site JSON structure for backward-compatible
# run hashes.
# shift_persist__sites_ref {{{
shift_persist__sites_ref <- function(sites) {
    if (is.null(sites)) {
        return(NULL)
    }
    if (S7::S7_inherits(sites, ShiftSite)) {
        return(shift_persist__site_ref(sites))
    }
    if (S7::S7_inherits(sites, ShiftSites)) {
        return(list(
            type = "sites",
            sites = lapply(sites@sites, shift_persist__site_ref)
        ))
    }
    if (is.data.frame(sites)) {
        site_list <- reanalysis_store__normalize_sites(sites)
        return(list(
            type = "sites",
            sites = lapply(site_list, shift_persist__site_ref)
        ))
    }
    if (
        is.list(sites) &&
            length(sites) == 1L &&
            S7::S7_inherits(sites[[1L]], ShiftSite)
    ) {
        return(shift_persist__site_ref(sites[[1L]]))
    }
    if (
        is.list(sites) &&
            length(sites) > 1L &&
            all(vapply(sites, S7::S7_inherits, logical(1L), class = ShiftSite))
    ) {
        return(list(
            type = "sites",
            sites = lapply(sites, shift_persist__site_ref)
        ))
    }
    cli::cli_abort("Cannot persist a non-ShiftSite task target.")
}
# }}}

# Restore either a single ShiftSite or a ShiftSites collection from its
# persisted JSON representation, handling both unsimplified list arrays and
# data frames produced by jsonlite::fromJSON(simplifyVector = TRUE).
# shift_persist__sites_from_ref {{{
shift_persist__sites_from_ref <- function(ref) {
    if (is.null(ref)) {
        return(NULL)
    }
    if (is.list(ref) && identical(as.character(ref$type), "sites")) {
        items <- ref$sites
        if (is.data.frame(items)) {
            n <- nrow(items)
            site_list <- vector("list", n)
            scalar_or_null <- function(col, i) {
                if (!col %in% names(items)) {
                    return(NULL)
                }
                val <- items[[col]][[i]]
                if (is.null(val) || (length(val) == 1L && is.na(val))) {
                    return(NULL)
                }
                val
            }
            for (i in seq_len(n)) {
                meta_i <- if ("metadata" %in% names(items)) {
                    m <- items$metadata
                    if (is.data.frame(m)) {
                        row_m <- as.list(m[i, , drop = FALSE])
                        keep <- !vapply(
                            row_m,
                            function(v) {
                                is.null(v) || (length(v) == 1L && is.na(v))
                            },
                            logical(1L)
                        )
                        row_m[keep]
                    } else if (is.list(m)) {
                        shift_stage__coalesce(m[[i]], list())
                    } else {
                        list()
                    }
                } else {
                    list()
                }
                site_list[[i]] <- shift_persist__site_from_ref(list(
                    id = items$id[[i]],
                    lon = items$lon[[i]],
                    lat = items$lat[[i]],
                    label = scalar_or_null("label", i),
                    epw = scalar_or_null("epw", i),
                    metadata = meta_i
                ))
            }
            return(ShiftSites(sites = site_list))
        }
        return(ShiftSites(
            sites = lapply(items, shift_persist__site_from_ref)
        ))
    }
    shift_persist__site_from_ref(ref)
}
# }}}

# Encode extraction arguments once for both ordinary stage execution and
# existing-plan receipts. Named NULL fields and their order remain part of the
# saved task specification; only the site and period representations change.
# shift_persist__extract_spec {{{
shift_persist__extract_spec <- function(args) {
    args[c("sites", "periods")] <- list(
        shift_persist__sites_ref(args$sites),
        shift_persist__periods_value(args$periods)
    )
    if (!is.null(args$transform)) {
        args$transform <- if (is.list(args$transform)) {
            lapply(args$transform, function(tr) {
                if (S7::S7_inherits(tr, WeatherTransformSpec)) {
                    transform__spec_value(tr)
                } else {
                    tr
                }
            })
        } else if (S7::S7_inherits(args$transform, WeatherTransformSpec)) {
            transform__spec_value(args$transform)
        } else {
            args$transform
        }
    }
    args
}
# }}}

# Restore saved extraction arguments for the public method. Resume reuses the
# original input and plans while public validation still owns illegal values.
# shift_persist__extract_args {{{
shift_persist__extract_args <- function(spec) {
    list(
        sites = shift_persist__sites_from_ref(shift_stage__coalesce(
            spec$sites,
            spec$site
        )),
        periods = shift_persist__periods_or_null(spec$periods),
        variables = shift_persist__chr_or_null(spec$variables),
        time = spec$time,
        filters = shift_stage__coalesce(spec$filters, list()),
        extraction_method = as.character(shift_stage__coalesce(
            spec$extraction_method,
            spec$method
        )),
        fallback = as.character(spec$fallback),
        overwrite = isTRUE(spec$overwrite),
        resume = TRUE
    )
}
# }}}

# Keep the executable morph arguments separate from their persisted form.
# Session-local baselines stay usable for this call but have no saved path;
# the caller uses that distinction to mark the task as non-resumable.
# shift_persist__morph_spec {{{
shift_persist__morph_spec <- function(args) {
    args[c("baseline", "transform", "reference", "calibration")] <- list(
        if (shift_spec__is_epw_path(args$baseline)) args$baseline else NULL,
        transform__spec_value(args$transform),
        shift_persist__reference_spec_value(
            args$reference,
            role = "model_historical"
        ),
        shift_persist__reference_spec_value(
            args$calibration,
            role = "observed_reference"
        )
    )
    args
}
# }}}

# Decode the same morph task representation without borrowing the broader
# baseline representation used by completed artifact references.
# shift_persist__morph_args {{{
shift_persist__morph_args <- function(spec) {
    list(
        baseline = shift_persist__chr_or_null(spec$baseline),
        transform = transform__from_spec(spec$transform),
        reference = shift_persist__reference_from_spec(spec$reference),
        calibration = shift_persist__reference_from_spec(shift_stage__coalesce(
            spec$calibration,
            spec$observed_reference
        )),
        strict = isTRUE(spec$strict),
        complete_only = isTRUE(spec$complete_only),
        by = as.character(spec$by),
        overwrite = isTRUE(spec$overwrite),
        resume = TRUE
    )
}
# }}}

# Pack and unpack the common stage persistence envelope shared by every stage
# reference round-trip.
# shift_persist__stage_envelope {{{
shift_persist__stage_envelope <- function(x, meta = list()) {
    list(
        version = STATE_SHIFT_STAGE_ENVELOPE_VERSION,
        class = class(x)[[1L]],
        stage = x@stage,
        store_path = x@store_path,
        ids = x@ids,
        meta = meta
    )
}
# }}}

# shift_persist__stage_unpack {{{
shift_persist__stage_unpack <- function(ref) {
    list(
        stage = as.character(ref$stage),
        store_path = shift_persist__chr_or_null(ref$store_path),
        ids = lapply(shift_stage__coalesce(ref$ids, list()), function(value) {
            unlist(value, use.names = FALSE)
        }),
        meta = shift_stage__coalesce(ref$meta, list())
    )
}
# }}}

# Reduce a stage to stable store IDs plus the minimum scientific metadata
# required to continue the normal collect-to-export chain in another session.
# shift_persist__stage_ref {{{
shift_persist__stage_ref <- function(x) {
    if (is.null(x)) {
        return(NULL)
    }
    shift_stage__assert_stage(x)
    meta <- if (S7::S7_inherits(x, ShiftRequest)) {
        x@meta
    } else if (S7::S7_inherits(x, ShiftDatasets)) {
        list(
            request = shift_persist__stage_ref(x@meta$request),
            dataset_count = x@meta$dataset_count,
            result_path = x@meta$result_path
        )
    } else if (S7::S7_inherits(x, ShiftFiles)) {
        list(
            request = shift_persist__stage_ref(x@meta$request),
            dataset_count = x@meta$dataset_count,
            file_count = x@meta$file_count,
            variables = x@meta$variables,
            fields = x@meta$fields
        )
    } else if (S7::S7_inherits(x, ShiftDownload)) {
        list(files = shift_persist__stage_ref(x@meta$files))
    } else if (S7::S7_inherits(x, ShiftClimate)) {
        upstream <- shift_stage__coalesce(x@meta$download, x@meta$files)
        climate_meta <- list(
            upstream = shift_persist__stage_ref(upstream),
            site = shift_persist__sites_ref(x@meta$site),
            periods = shift_persist__periods_value(x@meta$periods),
            variables = x@meta$variables
        )
        if (S7::S7_inherits(x@meta$source, ShiftReanalysisSpec)) {
            climate_meta$source <- reanalysis__spec_value(x@meta$source)
            if (!is.null(x@meta$complete)) {
                climate_meta$complete <- isTRUE(x@meta$complete)
            }
            if (!is.null(x@meta$acquired_series)) {
                climate_meta$acquired_series <- as.integer(
                    x@meta$acquired_series
                )
            }
            if (!is.null(x@meta$reused_series)) {
                climate_meta$reused_series <- as.integer(x@meta$reused_series)
            }
            if (!is.null(x@meta$failed_series)) {
                climate_meta$failed_series <- as.integer(x@meta$failed_series)
            }
        }
        if (identical(x@meta$storage, "subset_blocks")) {
            climate_meta$storage <- "subset_blocks"
            climate_meta$sites <- shift_persist__sites_ref(x@meta$sites)
            climate_meta$acquisition <- x@meta$acquisition
            climate_meta$extraction_method <- x@meta$extraction_method
            climate_meta$years <- x@meta$years
            climate_meta$frequencies <- x@meta$frequencies
            climate_meta$complete <- isTRUE(x@meta$complete)
        }
        climate_meta
    } else if (S7::S7_inherits(x, ShiftMorphed)) {
        baseline <- x@meta$baseline
        list(
            climate = shift_persist__stage_ref(x@meta$climate),
            baseline = if (S7::S7_inherits(baseline, ShiftSite)) {
                list(type = "site", value = shift_persist__site_ref(baseline))
            } else if (is.character(baseline) && length(baseline) == 1L) {
                list(
                    type = "path",
                    value = normalizePath(
                        path.expand(baseline),
                        winslash = "/",
                        mustWork = FALSE
                    )
                )
            } else {
                NULL
            },
            transform = transform__spec_value(x@meta$transform),
            reference = shift_persist__reference_spec_value(
                shift_stage__coalesce(
                    x@meta$reference_spec,
                    x@meta$reference
                ),
                role = "model_historical"
            ),
            observed_reference = shift_persist__reference_spec_value(
                shift_stage__coalesce(
                    x@meta$observed_reference_spec,
                    x@meta$observed_reference
                ),
                role = "observed_reference"
            ),
            reference_plan_id = x@meta$reference_plan_id,
            reference_periods = shift_persist__periods_value(
                x@meta$reference_periods
            ),
            observed_plan_id = x@meta$observed_plan_id,
            observed_periods = shift_persist__periods_value(
                x@meta$observed_periods
            )
        )
    } else if (S7::S7_inherits(x, ShiftOutputs)) {
        outputs <- data.table::as.data.table(shift_stage__coalesce(
            x@meta$outputs,
            data.table::data.table()
        ))
        has_exports <- all(c("output_id", "export_path") %in% names(outputs)) &&
            any(!is.na(outputs$export_path) & nzchar(outputs$export_path))
        exports <- if (has_exports) {
            list(
                output_id = outputs$output_id,
                export_path = outputs$export_path
            )
        } else {
            NULL
        }
        output_ids <- if ("output_id" %in% names(outputs)) {
            state__chr_nonempty(outputs$output_id)
        } else {
            NULL
        }
        list(
            morphed = shift_persist__stage_ref(x@meta$morphed),
            format = x@meta$format,
            paths = x@meta$paths,
            export_dir = x@meta$export_dir,
            output_ids = output_ids,
            exports = exports
        )
    } else {
        list()
    }
    shift_persist__stage_envelope(x, meta)
}
# }}}

# Reconstruct a lightweight but actionable stage from persisted IDs. Large
# datasets and workflow objects are queried from the store instead of being
# embedded in JSON step rows.
# shift_persist__stage_from_ref {{{
shift_persist__stage_from_ref <- function(ref) {
    if (is.null(ref)) {
        return(NULL)
    }
    env <- shift_persist__stage_unpack(ref)
    meta <- env$meta
    build <- function(class, stage_meta) {
        shift_stage__new(
            class,
            env$stage,
            store_path = env$store_path,
            ids = env$ids,
            meta = stage_meta
        )
    }
    switch(
        env$stage,
        request = {
            # Standalone resume intentionally decodes nested stage JSON without
            # simplification. Restore the request's atomic-vector fields before
            # calling its public validator, retaining NULL and any mapping names.
            for (field in c(
                "source",
                "model",
                "experiment",
                "scenarios",
                "variant",
                "member",
                "variables",
                "frequency",
                "time"
            )) {
                if (is.list(meta[[field]])) {
                    meta[[field]] <- unlist(meta[[field]], recursive = FALSE)
                }
            }
            req_args <- list(
                provider = meta$provider,
                project = meta$project,
                model = shift_stage__coalesce(meta$model, meta$source),
                scenarios = shift_stage__coalesce(
                    meta$scenarios,
                    meta$experiment
                ),
                member = shift_stage__coalesce(meta$member, meta$variant),
                variables = meta$variables,
                frequency = meta$frequency,
                time = meta$time,
                filters = shift_stage__coalesce(meta$filters, list()),
                options = shift_stage__coalesce(meta$options, list())
            )
            do.call(shift_request, req_args)
        },
        datasets = build(
            ShiftDatasets,
            list(
                request = shift_persist__stage_from_ref(meta$request),
                dataset_count = as.integer(meta$dataset_count),
                result_path = as.character(meta$result_path)
            )
        ),
        files = build(
            ShiftFiles,
            list(
                request = shift_persist__stage_from_ref(meta$request),
                dataset_count = as.integer(meta$dataset_count),
                file_count = as.integer(meta$file_count),
                variables = shift_persist__chr_vec(meta$variables),
                fields = shift_persist__chr_vec(meta$fields)
            )
        ),
        download = build(
            ShiftDownload,
            list(
                files = shift_persist__stage_from_ref(meta$files),
                session = NULL
            )
        ),
        climate = {
            upstream <- shift_persist__stage_from_ref(meta$upstream)
            # Coverage is a computed store view rather than a persisted table.
            # Subset-block and failed/partial reanalysis stages can have empty plan_id.
            coverage <- if (!length(env$ids$plan_id)) {
                data.table::data.table()
            } else {
                shift_inspect__with_store(
                    env$store_path,
                    function(store) store$coverage(plan_id = env$ids$plan_id)
                )
            }
            site_val <- shift_persist__sites_from_ref(meta$site)
            source_val <- if (!is.null(meta$source)) {
                reanalysis__from_spec(meta$source)
            } else {
                NULL
            }
            upstream_part <- if (S7::S7_inherits(upstream, ShiftDownload)) {
                list(download = upstream)
            } else if (
                !is.null(upstream) ||
                    (is.null(source_val) &&
                        !identical(meta$storage, "subset_blocks"))
            ) {
                list(files = upstream)
            } else {
                list()
            }
            stage_meta <- c(
                upstream_part,
                list(
                    site = site_val,
                    periods = shift_persist__periods_or_null(meta$periods),
                    variables = shift_persist__chr_vec(meta$variables),
                    coverage = coverage
                )
            )
            if (identical(meta$storage, "subset_blocks")) {
                stage_meta$storage <- "subset_blocks"
                stage_meta$sites <- shift_persist__sites_from_ref(meta$sites)
                stage_meta$acquisition <- meta$acquisition
                stage_meta$extraction_method <- meta$extraction_method
                stage_meta$years <- meta$years
                stage_meta$frequencies <- meta$frequencies
                stage_meta$complete <- isTRUE(meta$complete)
            }
            if (!is.null(source_val)) {
                stage_meta$sites <- if (S7::S7_inherits(site_val, ShiftSites)) {
                    site_val@sites
                } else if (S7::S7_inherits(site_val, ShiftSite)) {
                    list(site_val)
                } else {
                    NULL
                }
                stage_meta$source <- source_val
                if (!is.null(meta$complete)) {
                    stage_meta$complete <- isTRUE(meta$complete)
                }
                if (!is.null(meta$acquired_series)) {
                    stage_meta$acquired_series <- as.integer(
                        meta$acquired_series
                    )
                }
                if (!is.null(meta$reused_series)) {
                    stage_meta$reused_series <- as.integer(meta$reused_series)
                }
                if (!is.null(meta$failed_series)) {
                    stage_meta$failed_series <- as.integer(meta$failed_series)
                }
            }
            build(ShiftClimate, stage_meta)
        },
        morphed = {
            climate <- shift_persist__stage_from_ref(meta$climate)
            transform <- transform__from_spec(meta$transform)
            baseline <- if (is.null(meta$baseline)) {
                shift_inspect__target(climate)
            } else if (identical(as.character(meta$baseline$type), "site")) {
                shift_persist__site_from_ref(meta$baseline$value)
            } else {
                as.character(meta$baseline$value)
            }
            build(
                ShiftMorphed,
                list(
                    climate = climate,
                    baseline = baseline,
                    transform = transform,
                    recipe = transform__recipe(transform),
                    reference = shift_persist__reference_from_spec(
                        meta$reference
                    ),
                    observed_reference = shift_persist__reference_from_spec(
                        meta$observed_reference
                    ),
                    reference_plan_id = unlist(
                        meta$reference_plan_id,
                        use.names = FALSE
                    ),
                    reference_periods = shift_persist__periods_or_null(
                        meta$reference_periods
                    ),
                    observed_plan_id = unlist(
                        meta$observed_plan_id,
                        use.names = FALSE
                    ),
                    observed_periods = shift_persist__periods_or_null(
                        meta$observed_periods
                    )
                )
            )
        },
        outputs = {
            export_dir <- shift_persist__chr_or_null(meta$export_dir)
            stage_oids <- state__chr_nonempty(c(
                shift_persist__chr_vec(meta$output_ids),
                if (!is.null(meta$exports)) {
                    shift_persist__chr_vec(meta$exports$output_id)
                } else {
                    character()
                }
            ))
            outputs <- shift_inspect__with_store(
                env$store_path,
                function(store) {
                    raw <- shift_inspect__epw_output_rows(
                        store,
                        env$ids$morph_id
                    )
                    filtered <- shift_inspect__filter_run_outputs(
                        raw,
                        export_dir = export_dir,
                        output_ids = stage_oids
                    )
                    if (
                        !length(stage_oids) &&
                            length(meta$paths) &&
                            nrow(filtered)
                    ) {
                        meta_paths <- normalizePath(
                            path.expand(shift_persist__chr_vec(meta$paths)),
                            winslash = "/",
                            mustWork = FALSE
                        )
                        res_paths <- normalizePath(
                            shift_stage__resolve_output_paths(
                                filtered,
                                store_path = env$store_path
                            ),
                            winslash = "/",
                            mustWork = FALSE
                        )
                        keep <- res_paths %in% meta_paths
                        if (any(keep)) {
                            filtered <- filtered[keep]
                        }
                    }
                    filtered
                }
            )
            if (!is.null(meta$exports)) {
                exports <- data.table::data.table(
                    output_id = shift_persist__chr_vec(meta$exports$output_id),
                    export_path = shift_persist__chr_vec(
                        meta$exports$export_path
                    )
                )
                outputs <- shift_outputs_enrich__attach_export_path(
                    outputs,
                    exports,
                    overwrite = TRUE
                )
            } else if (is.null(export_dir)) {
                outputs <- shift_outputs_enrich__clear_internal_export_fields(
                    outputs
                )
            }
            build(
                ShiftOutputs,
                list(
                    morphed = shift_persist__stage_from_ref(meta$morphed),
                    format = as.character(shift_stage__coalesce(
                        meta$format,
                        "epw"
                    )),
                    outputs = outputs,
                    paths = shift_persist__chr_vec(meta$paths),
                    export_dir = export_dir
                )
            )
        },
        cli::cli_abort("Unsupported persisted shift stage: {.val {env$stage}}.")
    )
}
# }}}

# Verify that a persisted run's baseline EPW file on disk still matches the
# SHA-256 recorded in its specification before resuming or repairing outputs.
# shift_persist__verify_baseline_identity {{{
shift_persist__verify_baseline_identity <- function(spec) {
    site_spec <- if (is.list(spec)) spec$site else NULL
    if (!is.list(site_spec)) {
        return(invisible(TRUE))
    }
    expected_sha <- state__chr1(
        if (is.list(site_spec$identity)) site_spec$identity$checksum else NULL
    )
    epw_path <- state__chr1(site_spec$epw)
    if (
        is.na(expected_sha) ||
            !nzchar(expected_sha) ||
            is.na(epw_path) ||
            !nzchar(epw_path)
    ) {
        return(invisible(TRUE))
    }
    current_sha <- tryCatch(
        checksum_file(path.expand(epw_path)),
        error = function(e) NA_character_
    )
    if (
        is.na(current_sha) ||
            !identical(tolower(current_sha), tolower(expected_sha))
    ) {
        cli::cli_abort(
            c(
                "Baseline EPW changed since this run was created.",
                "x" = "Checksum mismatch for {.path {epw_path}}.",
                "i" = "Restore the original baseline EPW file or launch a new {.fn shift_epw_future} run."
            ),
            class = "epwshiftr_baseline_changed"
        )
    }
    invisible(TRUE)
}
# }}}

# Reconstruct a persisted plan for cross-session resume. A baseline EPW object
# without a path cannot be recovered and therefore fails with a targeted error.
# shift_persist__plan_from_spec {{{
shift_persist__plan_from_spec <- function(spec, store = NULL) {
    version <- as.integer(shift_stage__coalesce(spec$version, 1L))
    if (!identical(version, STATE_SHIFT_PLAN_SCHEMA_VERSION)) {
        cli::cli_abort(c(
            "Persisted future-weather plan uses unsupported schema version {.val {version}}.",
            "i" = "Create a new plan with the weather transform API."
        ))
    }
    site_spec <- spec$site
    if (is.null(site_spec$epw) || !nzchar(as.character(site_spec$epw))) {
        cli::cli_abort(
            "This run cannot be resumed across sessions because its baseline EPW was not persisted as a file path."
        )
    }
    site <- shift_persist__site_from_ref(site_spec)
    transform <- transform__from_spec(spec$transform)
    reference <- shift_persist__reference_from_spec(spec$reference)
    observed_reference <- shift_persist__reference_from_spec(
        spec$observed_reference
    )
    control <- do.call(shift_control, spec$control)
    climate <- shift_persist__climate_from_spec(spec$climate)
    if (is.null(climate)) {
        request_spec <- spec$request
        request <- do.call(
            shift_request,
            list(
                provider = as.character(request_spec$provider),
                project = shift_persist__chr_or_null(request_spec$project),
                model = shift_persist__chr_or_null(shift_stage__coalesce(
                    request_spec$model,
                    request_spec$source
                )),
                scenarios = shift_persist__chr_or_null(shift_stage__coalesce(
                    request_spec$scenarios,
                    request_spec$experiment
                )),
                member = shift_persist__chr_or_null(shift_stage__coalesce(
                    request_spec$member,
                    request_spec$variant
                )),
                variables = shift_persist__chr_or_null(request_spec$variables),
                frequency = shift_persist__request_frequency_from_spec(
                    request_spec$frequency
                ),
                time = request_spec$time,
                filters = shift_stage__coalesce(request_spec$filters, list()),
                options = shift_stage__coalesce(request_spec$options, list())
            )
        )
    } else {
        # The persisted climate spec is authoritative; regenerate request fields
        # so model/scenario/member constraints cannot diverge during resume.
        request <- shift_spec__request_from_cmip6(
            climate,
            shift_spec__periods_from_input(spec$periods),
            transform
        )
    }
    stage <- shift_stage__coalesce(spec$stages, list())
    plan <- shift_spec__plan(
        request = request,
        site = site,
        periods = spec$periods,
        store = shift_stage__coalesce(store, spec$store),
        transform = transform,
        reference = reference,
        observed_reference = observed_reference,
        control = control,
        collect = shift_stage__coalesce(stage$collect, list()),
        download = shift_stage__coalesce(stage$download, list()),
        extract = shift_stage__coalesce(stage$extract, list()),
        morph = shift_stage__coalesce(stage$morph, list()),
        epw = shift_stage__coalesce(stage$epw, list())
    )
    if (!is.null(climate)) {
        plan@meta$climate <- climate
    }
    plan@meta$epw_identity <- site_spec$identity
    plan@meta$shared_inputs <- stage$shared_inputs
    plan
}
# }}}

# Canonicalize a workflow directory without requiring its final components to
# exist. The deepest existing ancestor is resolved first so aliases introduced
# by symbolic links cannot bypass output/store isolation.
# shift_path__canonical_workflow_path {{{
shift_path__canonical_workflow_path <- function(path) {
    checkmate::assert_string(path, min.chars = 1L)

    current <- normalizePath(
        path.expand(path),
        winslash = "/",
        mustWork = FALSE
    )
    suffix <- character()

    # Walk upward until normalizePath() can resolve the real filesystem
    # identity. Retain missing components for reconstruction below.
    while (!file.exists(current)) {
        parent <- dirname(current)
        if (identical(parent, current)) {
            break
        }
        suffix <- c(basename(current), suffix)
        current <- parent
    }
    if (file.exists(current)) {
        current <- normalizePath(current, winslash = "/", mustWork = TRUE)
    }

    # Rebuild unresolved components one at a time. Handling dot components here
    # is necessary because normalizePath(..., mustWork = FALSE) leaves them in
    # paths whose descendants do not exist yet.
    for (component in suffix) {
        if (!nzchar(component) || identical(component, ".")) {
            next
        }
        if (identical(component, "..")) {
            current <- dirname(current)
        } else {
            current <- file.path(current, component)
        }
    }
    normalizePath(current, winslash = "/", mustWork = FALSE)
}
# }}}

# Flip one alphabetic character in a basename so the containing filesystem can
# be checked for case-sensitive path identity without creating check files.
# shift_path__path_case_variant {{{
shift_path__path_case_variant <- function(path) {
    name <- basename(path)
    chars <- strsplit(name, "", fixed = TRUE)[[1L]]
    positions <- which(grepl("[[:alpha:]]", chars))
    if (!length(positions)) {
        return(NA_character_)
    }
    position <- positions[[1L]]
    char <- chars[[position]]
    chars[[position]] <- if (identical(char, toupper(char))) {
        tolower(char)
    } else {
        toupper(char)
    }
    file.path(dirname(path), paste0(chars, collapse = ""))
}
# }}}

# Detect the case-comparison semantics of the filesystem containing a
# canonical path. Windows is defined as case-insensitive; other platforms are
# detected from an existing ancestor so case-sensitive macOS volumes remain
# distinguishable from the usual case-insensitive ones.
# shift_path__workflow_path_case_sensitive {{{
shift_path__workflow_path_case_sensitive <- function(path) {
    if (identical(.Platform$OS.type, "windows")) {
        return(FALSE)
    }

    current <- path
    while (!file.exists(current)) {
        parent <- dirname(current)
        if (identical(parent, current)) {
            return(TRUE)
        }
        current <- parent
    }
    current <- normalizePath(current, winslash = "/", mustWork = TRUE)

    repeat {
        variant <- shift_path__path_case_variant(current)
        if (!is.na(variant) && file.exists(variant)) {
            resolved <- normalizePath(variant, winslash = "/", mustWork = TRUE)
            if (identical(resolved, current)) {
                return(FALSE)
            }
        }
        parent <- dirname(current)
        if (identical(parent, current)) {
            return(TRUE)
        }
        current <- parent
    }
}
# }}}

# Test an ancestor relationship at a complete path-component boundary, rather
# than by a raw prefix that would confuse sibling names such as output and
# output-cache.
# shift_path__workflow_path_contains {{{
shift_path__workflow_path_contains <- function(parent, child) {
    if (identical(parent, child)) {
        return(TRUE)
    }
    prefix <- if (endsWith(parent, "/")) parent else paste0(parent, "/")
    startsWith(child, prefix)
}
# }}}

# Enforce the high-level workflow contract that the delivery directory contains
# exported EPWs only and never overlaps persistent store artifacts.
# shift_path__validate_delivery_store_paths {{{
shift_path__validate_delivery_store_paths <- function(dir, store) {
    checkmate::assert_string(dir, min.chars = 1L)
    if (inherits(store, "EsgStore")) {
        store <- store$path
    }
    checkmate::assert_string(store, min.chars = 1L)

    paths <- list(
        dir = shift_path__canonical_workflow_path(dir),
        store = shift_path__canonical_workflow_path(store)
    )

    # Case folding is used only when either path is on a case-insensitive
    # filesystem. Overlapping paths necessarily share that filesystem.
    case_sensitive <- c(
        shift_path__workflow_path_case_sensitive(paths$dir),
        shift_path__workflow_path_case_sensitive(paths$store)
    )
    comparable <- paths
    if (!all(case_sensitive)) {
        comparable <- lapply(comparable, tolower)
    }

    overlap <- shift_path__workflow_path_contains(
        comparable$dir,
        comparable$store
    ) ||
        shift_path__workflow_path_contains(comparable$store, comparable$dir)
    if (isTRUE(overlap)) {
        cli::cli_abort(c(
            "{.arg dir} and {.arg store} must be separate, non-overlapping directories.",
            "x" = "{.arg dir} resolves to {.path {paths$dir}} and {.arg store} resolves to {.path {paths$store}}.",
            "i" = "{.arg dir} receives exported EPW files only.",
            "i" = "Use a separate {.arg store} directory, or omit {.arg store} to use {.code epwshiftr.dir.store}."
        ))
    }
    invisible(paths)
}
# }}}

# Resolve a store object or deferred path without creating filesystem state.
# shift_path__store_path_value {{{
shift_path__store_path_value <- function(store) {
    if (inherits(store, "EsgStore")) {
        store <- store$path
    }
    checkmate::assert_string(store, min.chars = 1L)
    shift_path__canonical_workflow_path(store)
}
# }}}

# vim: fdm=marker :
