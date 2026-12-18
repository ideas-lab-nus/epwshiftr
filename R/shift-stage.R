#' @include state-primitives.R query.R store.R epw-morpher.R utils.R weather-transform.R
#' @include source-reanalysis.R
NULL

# shift_stage__diagnostics_empty {{{
shift_stage__diagnostics_empty <- function() {
    state__diagnostics_empty(STATE_SHIFT_DIAGNOSTIC_SCHEMA)
}
# }}}

# shift_stage__diagnostics_normalize {{{
shift_stage__diagnostics_normalize <- function(x = NULL) {
    state__diagnostics_normalize(x, STATE_SHIFT_DIAGNOSTIC_SCHEMA)
}
# }}}

# shift_stage__diagnostic {{{
shift_stage__diagnostic <- function(
    stage,
    severity,
    code,
    message,
    ...,
    action = NA_character_
) {
    state__diagnostic(
        stage = stage,
        severity = severity,
        code = code,
        message = message,
        ...,
        action = action,
        schema = STATE_SHIFT_DIAGNOSTIC_SCHEMA
    )
}
# }}}

# shift_stage__bind_diagnostics {{{
shift_stage__bind_diagnostics <- function(...) {
    state__bind_diagnostics(..., schema = STATE_SHIFT_DIAGNOSTIC_SCHEMA)
}
# }}}

# shift_stage__has_errors {{{
shift_stage__has_errors <- function(x) {
    state__diagnostics_has_errors(x, STATE_SHIFT_DIAGNOSTIC_SCHEMA)
}
# }}}

# shift_stage__abort_diagnostics {{{
shift_stage__abort_diagnostics <- function(diagnostics) {
    state__abort_diagnostics(
        diagnostics,
        message = "Blocking shift workflow diagnostic(s) were found.",
        schema = STATE_SHIFT_DIAGNOSTIC_SCHEMA
    )
}
# }}}

# shift S7 stage classes
# ShiftDiagnostics {{{
ShiftDiagnostics <- S7::new_S3_class("data.frame")
# }}}

# shift_stage__prop_string {{{
shift_stage__prop_string <- function(
    null.ok = FALSE,
    min.chars = NULL,
    default = NULL
) {
    checkmate_property(
        S7::class_any,
        checkmate::check_string,
        null.ok = null.ok,
        min.chars = min.chars,
        default = default
    )
}
# }}}

# shift_stage__prop_number {{{
shift_stage__prop_number <- function(lower = -Inf, upper = Inf) {
    checkmate_property(
        S7::class_any,
        checkmate::check_number,
        lower = lower,
        upper = upper,
        finite = TRUE
    )
}
# }}}

# shift_stage__prop_char_vec {{{
shift_stage__prop_char_vec <- function(
    null.ok = FALSE,
    default = if (isTRUE(null.ok)) NULL else character()
) {
    checkmate_property(
        if (isTRUE(null.ok)) S7::class_any else S7::class_character,
        checkmate::check_character,
        any.missing = FALSE,
        min.len = 1L,
        min.chars = 1L,
        unique = TRUE,
        null.ok = null.ok,
        default = default
    )
}
# }}}

# ShiftStage {{{
ShiftStage <- S7::new_class(
    "ShiftStage",
    abstract = TRUE,
    properties = list(
        stage = shift_stage__prop_string(min.chars = 1L),
        store_path = shift_stage__prop_string(
            null.ok = TRUE,
            min.chars = 1L,
            default = NULL
        ),
        ids = S7::new_property(S7::class_list, default = list()),
        meta = S7::new_property(S7::class_list, default = list()),
        diagnostics = S7::new_property(
            ShiftDiagnostics,
            default = quote(shift_stage__diagnostics_empty())
        )
    )
)
# }}}

# ShiftRequest {{{
ShiftRequest <- S7::new_class("ShiftRequest", parent = ShiftStage)
# }}}
# ShiftDatasets is an internal persistence envelope for a standalone Dataset
# catalog query. The public API continues to return EsgResultDataset so its
# established query-result methods remain available without an adapter layer.
# ShiftDatasets {{{
ShiftDatasets <- S7::new_class("ShiftDatasets", parent = ShiftStage)
# }}}
# ShiftFiles {{{
ShiftFiles <- S7::new_class("ShiftFiles", parent = ShiftStage)
# }}}
# ShiftDownload {{{
ShiftDownload <- S7::new_class("ShiftDownload", parent = ShiftStage)
# }}}
# ShiftClimate {{{
ShiftClimate <- S7::new_class("ShiftClimate", parent = ShiftStage)
# }}}
# ShiftMorphed {{{
ShiftMorphed <- S7::new_class("ShiftMorphed", parent = ShiftStage)
# }}}
# ShiftOutputs {{{
ShiftOutputs <- S7::new_class("ShiftOutputs", parent = ShiftStage)
# }}}
# ShiftPlan stores a deferred end-to-end workflow that can be explained or run.
# ShiftPlan {{{
ShiftPlan <- S7::new_class("ShiftPlan", parent = ShiftStage)
# }}}
# ShiftRun is a lightweight handle to a persisted end-to-end workflow run.
# ShiftRun {{{
ShiftRun <- S7::new_class("ShiftRun", parent = ShiftStage)
# }}}

# Reference roles distinguish historical model output from observations before
# either source is attached to a reusable transformation.
SHIFT_REFERENCE_ROLES <- c("model_historical", "observed_reference")

# ShiftReferenceSpec {{{
ShiftReferenceSpec <- S7::new_class(
    "ShiftReferenceSpec",
    properties = list(
        mode = shift_stage__prop_string(min.chars = 1L),
        role = shift_stage__prop_string(min.chars = 1L),
        plan_id = S7::new_property(S7::class_any, default = NULL),
        periods = S7::new_property(S7::class_any, default = NULL),
        experiment = shift_stage__prop_string(
            null.ok = TRUE,
            min.chars = 1L,
            default = NULL
        ),
        activity = shift_stage__prop_string(
            null.ok = TRUE,
            min.chars = 1L,
            default = NULL
        ),
        match = S7::new_property(S7::class_character, default = character()),
        filters = S7::new_property(S7::class_list, default = list()),
        options = S7::new_property(S7::class_list, default = list()),
        collect = S7::new_property(S7::class_list, default = list()),
        extract = S7::new_property(S7::class_list, default = list())
    ),
    # validator {{{
    validator = function(self) {
        if (!self@mode %in% c("historical", "plan")) {
            return("`mode` must be `historical` or `plan`.")
        }
        if (!self@role %in% SHIFT_REFERENCE_ROLES) {
            return(
                "`role` must be `model_historical` or `observed_reference`."
            )
        }
        if (
            identical(self@mode, "historical") &&
                !identical(self@role, "model_historical")
        ) {
            return(
                "Automatic historical resolution can only provide model_historical input."
            )
        }
        NULL
    }
    # }}}
)
# }}}

# ShiftSite {{{
ShiftSite <- S7::new_class(
    "ShiftSite",
    parent = S7::S7_object,
    properties = list(
        id = shift_stage__prop_string(min.chars = 1L),
        lon = shift_stage__prop_number(lower = -180, upper = 360),
        lat = shift_stage__prop_number(lower = -90, upper = 90),
        label = shift_stage__prop_string(
            null.ok = TRUE,
            min.chars = 1L,
            default = NULL
        ),
        epw = S7::new_property(S7::class_any, default = NULL),
        metadata = S7::new_property(S7::class_list, default = list())
    )
)
# }}}

# Validated container holding a non-empty list of unique-ID ShiftSite objects
# shared across extraction, reference EPW, aggregation, and morphing stages.
# ShiftSites {{{
ShiftSites <- S7::new_class(
    "ShiftSites",
    parent = S7::S7_object,
    properties = list(
        sites = S7::new_property(S7::class_list, default = list())
    ),
    # validator {{{
    validator = function(self) {
        sites <- self@sites
        if (!is.list(sites) || !length(sites)) {
            return("`sites` must be a non-empty list of ShiftSite objects.")
        }
        if (
            !all(vapply(
                sites,
                S7::S7_inherits,
                logical(1L),
                class = ShiftSite
            ))
        ) {
            return("Every element of `sites` must be a ShiftSite object.")
        }
        ids <- vapply(sites, function(site) site@id, character(1L))
        if (anyNA(ids) || any(!nzchar(trimws(ids)))) {
            return(
                "Every site ID must be a non-empty, non-whitespace string."
            )
        }
        if (anyDuplicated(ids)) {
            dups <- unique(ids[duplicated(ids)])
            return(sprintf(
                "Site IDs must be unique; duplicated: %s.",
                paste(dups, collapse = ", ")
            ))
        }
        NULL
    }
    # }}}
)
# }}}

# Return the number of sites stored in a ShiftSites collection.
# S7::method(length, ShiftSites) {{{
S7::method(length, ShiftSites) <- function(x) {
    length(x@sites)
}
# }}}

# Return the character vector of site IDs in collection order.
# S7::method(names, ShiftSites) {{{
S7::method(names, ShiftSites) <- function(x) {
    vapply(x@sites, function(site) site@id, character(1L))
}
# }}}

# Subset a ShiftSites collection by ID, position, or logical mask, always
# returning a non-empty ShiftSites container.
# S7::method(`[`, ShiftSites) {{{
S7::method(`[`, ShiftSites) <- function(x, i, ...) {
    if (missing(i)) {
        return(x)
    }
    sites <- x@sites
    if (is.character(i)) {
        ids <- vapply(sites, function(site) site@id, character(1L))
        idx <- match(i, ids)
        if (anyNA(idx)) {
            unknown <- unique(i[collapse::whichNA(idx)])
            cli::cli_abort("Unknown site ID(s): {.val {unknown}}.")
        }
        selected <- sites[idx]
    } else if (is.numeric(i) || is.logical(i)) {
        if (anyNA(i)) {
            cli::cli_abort("Site subsetting indices cannot contain `NA`.")
        }
        selected <- sites[i]
        if (any(vapply(selected, is.null, logical(1L)))) {
            cli::cli_abort("Site subsetting index is out of bounds.")
        }
    } else {
        cli::cli_abort(
            "Site subsetting index must be numeric, logical, or character."
        )
    }
    if (!length(selected)) {
        cli::cli_abort(
            "Subsetting a {.cls ShiftSites} object must select at least one site."
        )
    }
    ShiftSites(sites = unname(selected))
}
# }}}

# Extract a single ShiftSite from a ShiftSites collection by ID or position.
# S7::method(`[[`, ShiftSites) {{{
S7::method(`[[`, ShiftSites) <- function(x, i, ...) {
    sites <- x@sites
    if (is.character(i)) {
        checkmate::assert_string(i, min.chars = 1L)
        ids <- vapply(sites, function(site) site@id, character(1L))
        idx <- match(i, ids)
        if (is.na(idx)) {
            cli::cli_abort("Unknown site ID: {.val {i}}.")
        }
        return(sites[[idx]])
    }
    if (is.numeric(i)) {
        checkmate::assert_count(i, positive = TRUE)
        if (i > length(sites)) {
            cli::cli_abort(
                "Site index {i} is out of bounds for {length(sites)} site(s)."
            )
        }
        return(sites[[as.integer(i)]])
    }
    cli::cli_abort(
        "Site index must be a positive integer or a single site ID."
    )
}
# }}}

# Validate a normalized scalar or fully named variable mapping without coercion.
# Constructors handle list input; the same invariant also protects S7 mutation.
# shift_stage__check_mapping {{{
shift_stage__check_mapping <- function(x, null.ok = TRUE) {
    valid <- checkmate::check_character(
        x,
        any.missing = FALSE,
        min.len = 1L,
        min.chars = 1L,
        null.ok = null.ok
    )
    if (!isTRUE(valid) || is.null(x)) {
        return(valid)
    }
    nms <- names(x)
    if (is.null(nms)) {
        if (length(x) != 1L) {
            return("An unnamed mapping must contain exactly one value.")
        }
    } else {
        valid <- checkmate::check_names(nms, type = "unique")
        if (!isTRUE(valid)) return(valid)
    }
    TRUE
}
# }}}

# ShiftCmip6Spec keeps future-climate identity together and validates both
# construction and subsequent field assignments.
# ShiftCmip6Spec {{{
ShiftCmip6Spec <- S7::new_class(
    "ShiftCmip6Spec",
    properties = list(
        model = shift_stage__prop_char_vec(null.ok = TRUE),
        n_models = checkmate_property(
            check = checkmate::check_integer,
            lower = 1L,
            len = 1L,
            any.missing = FALSE,
            null.ok = TRUE
        ),
        scenarios = shift_stage__prop_char_vec(),
        member = shift_stage__prop_char_vec(null.ok = TRUE),
        grid = shift_stage__prop_string(null.ok = TRUE, min.chars = 1L),
        frequency = checkmate_property(
            check = shift_stage__check_mapping,
            null.ok = TRUE
        ),
        table = checkmate_property(
            check = shift_stage__check_mapping,
            null.ok = TRUE
        ),
        activity = shift_stage__prop_string(min.chars = 1L),
        index_nodes = shift_stage__prop_char_vec(),
        data_node = shift_stage__prop_string(null.ok = TRUE, min.chars = 1L),
        filters = checkmate_property(
            S7::class_list,
            checkmate::check_list,
            names = "unique",
            default = list()
        ),
        common = checkmate_property(
            S7::class_logical,
            checkmate::check_flag,
            default = TRUE
        )
    ),
    # validator {{{
    validator = function(self) {
        if (!is.null(self@model) && !is.null(self@n_models)) {
            return(
                "Explicit model IDs and an automatic model count cannot be combined."
            )
        }
        NULL
    }
    # }}}
)
# }}}

# ShiftControl centralises workflow-wide execution and fulfilment policies so
# stage option lists cannot silently override them.
# ShiftControl {{{
ShiftControl <- S7::new_class(
    "ShiftControl",
    properties = list(
        strict = S7::new_property(S7::class_logical),
        allow_partial = S7::new_property(S7::class_logical),
        download = shift_stage__prop_string(min.chars = 1L),
        resume = S7::new_property(S7::class_logical),
        overwrite = S7::new_property(S7::class_logical),
        refresh = S7::new_property(S7::class_logical),
        extraction_method = shift_stage__prop_string(min.chars = 1L),
        output_layout = shift_stage__prop_string(min.chars = 1L),
        dry_run = S7::new_property(S7::class_logical, default = FALSE),
        background = S7::new_property(S7::class_logical, default = FALSE),
        write_lock = S7::new_property(S7::class_logical, default = FALSE),
        internal_outputs = S7::new_property(
            S7::class_logical,
            default = FALSE
        )
    ),
    # validator {{{
    validator = function(self) {
        if (isTRUE(self@dry_run) && isTRUE(self@background)) {
            return(
                "`dry_run = TRUE` cannot be combined with `background = TRUE`."
            )
        }
        NULL
    }
    # }}}
)
# }}}

# shift_stage__new {{{
shift_stage__new <- function(
    class,
    stage,
    store_path = NULL,
    ids = list(),
    meta = list(),
    diagnostics = NULL,
    ...
) {
    class(
        stage = stage,
        store_path = store_path,
        ids = ids,
        meta = meta,
        diagnostics = shift_stage__diagnostics_normalize(diagnostics),
        ...
    )
}
# }}}

# shift_stage__assert_stage {{{
shift_stage__assert_stage <- function(x) {
    if (!S7::S7_inherits(x, ShiftStage)) {
        cli::cli_abort("`x` must be a shift stage object.")
    }
    invisible(x)
}
# }}}

# shift_stage__coalesce {{{
shift_stage__coalesce <- function(x, y) {
    state__coalesce(x, y)
}
# }}}

# shift_stage__sql_string {{{
shift_stage__sql_string <- function(x) {
    paste0("'", gsub("'", "''", as.character(x), fixed = TRUE), "'")
}
# }}}

# shift_stage__query_ids {{{
shift_stage__query_ids <- function(ids) {
    ids <- ids[!is.na(ids) & nzchar(ids)]
    if (!length(ids)) {
        return("NULL")
    }
    paste(vapply(ids, shift_stage__sql_string, character(1L)), collapse = ", ")
}
# }}}

# shift_stage__root {{{
shift_stage__root <- function(x) {
    if (!S7::S7_inherits(x, ShiftStage)) {
        return(NULL)
    }
    meta <- x@meta
    for (name in c("request", "files", "download", "climate", "morphed")) {
        value <- meta[[name]]
        if (S7::S7_inherits(value, ShiftStage)) {
            root <- shift_stage__root(value)
            if (!is.null(root)) {
                return(root)
            }
        }
    }
    if (S7::S7_inherits(x, ShiftRequest)) {
        return(x)
    }
    NULL
}
# }}}

# shift_stage__value {{{
shift_stage__value <- function(x, name) {
    if (!S7::S7_inherits(x, ShiftStage)) {
        return(NULL)
    }
    if (name %in% names(x@meta)) {
        return(x@meta[[name]])
    }
    root <- shift_stage__root(x)
    if (!is.null(root) && name %in% names(root@meta)) {
        return(root@meta[[name]])
    }
    NULL
}
# }}}

# shift_stage__variables {{{
shift_stage__variables <- function(x) {
    for (name in c("variables", "variable_id")) {
        value <- shift_stage__value(x, name)
        if (!is.null(value)) {
            return(as.character(value))
        }
    }
    NULL
}
# }}}

# shift_stage__nested {{{
shift_stage__nested <- function(x, classes = list()) {
    if (!S7::S7_inherits(x, ShiftStage)) {
        return(NULL)
    }
    if (
        !length(classes) ||
            any(vapply(
                classes,
                function(class) S7::S7_inherits(x, class),
                logical(1L)
            ))
    ) {
        return(x)
    }
    for (name in c("files", "download", "climate", "morphed")) {
        value <- x@meta[[name]]
        if (S7::S7_inherits(value, ShiftStage)) {
            hit <- shift_stage__nested(value, classes)
            if (!is.null(hit)) {
                return(hit)
            }
        }
    }
    NULL
}
# }}}

# Wrap top-level stage calls in one durable task/reporter boundary; nested
# calls already own a reporter and dispatch straight to their S7 method.
# shift_stage__run_if_top {{{
shift_stage__run_if_top <- function(
    task,
    x,
    fn,
    args = list(),
    store = NULL,
    ui = NULL,
    spec = args,
    resumable = TRUE,
    nonresumable_reason = NULL,
    auto_complete = FALSE,
    pass_store = FALSE
) {
    shift_run__task_execute(
        task,
        x,
        store = store,
        ui = ui,
        spec = spec,
        resumable = resumable,
        nonresumable_reason = nonresumable_reason,
        auto_complete = auto_complete,
        code = function(reporter, task_store) {
            call_args <- c(
                list(x = x),
                if (isTRUE(pass_store)) list(store = task_store),
                args
            )
            shift_run__with_reporter(reporter, do.call(fn, call_args))
        }
    )
}
# }}}

# generics
#' @rdname shift_api
#' @param x A shift stage object.
#' @param store An [esg_store()] object, store path, or `NULL`.
#' @param fields File fields collected from Dataset records. The default
#'   requests all fields and lets the result/store layers preserve and validate
#'   provider response metadata.
#' @param all,limit Collection controls passed to the ESGF query layer. If a
#'   numeric `limit` is supplied without explicitly setting `all`, it caps the
#'   Dataset result count. With `all = TRUE`, a numeric `limit` retains the
#'   low-level meaning of pagination page size.
#' @param label Optional label recorded with collected File records.
#' @export
shift_collect <- S7::new_generic(
    "shift_collect",
    "x",
    function(
        x,
        store = NULL,
        fields = "*",
        all = TRUE,
        limit = FALSE,
        label = NULL,
        ui = shift_ui(),
        ...
    ) {
        # At the task API, a bare numeric limit means a user-facing result cap.
        # Callers that need the low-level ESGF page-size meaning can request it
        # explicitly with `all = TRUE, limit = n`.
        if (
            missing(all) &&
                is.numeric(limit) &&
                length(limit) == 1L &&
                !is.na(limit) &&
                is.finite(limit)
        ) {
            all <- FALSE
        }
        if (is.null(shift_run__current_reporter())) {
            options <- list(...)
            args <- list(
                fields = fields,
                all = all,
                limit = limit,
                label = label
            )
            return(shift_stage__run_if_top(
                "collect",
                x,
                shift_collect,
                args = c(args, options),
                store = store,
                ui = ui,
                spec = c(args, list(options = options)),
                pass_store = TRUE
            ))
        }
        S7::S7_dispatch()
    }
)

#' @rdname shift_api
#' @param downloader Optional `Downloader` instance.
#' @param run Whether to run queued downloads immediately. Downloading full
#'   NetCDF files is optional for the normal workflow because [shift_extract()]
#'   can use OPeNDAP first and only download as a fallback when requested.
#' @param background For [shift_download()], whether to run queued downloads in
#'   a background job. For [shift_epw_future()], set
#'   `shift_control(background = TRUE)`. For task-level run/resume functions,
#'   whether to launch a detached `Rscript` worker. Single plans return a queued
#'   `ShiftRun`; batches return a queued `ShiftBatch` whose single coordinator
#'   shares source reads and starts child workflows. Both modes honor the same
#'   source-worker limit from `options(epwshiftr.execution.workers = 4L)` (or
#'   `options(epwshiftr.cmip6.workers)`). Use
#'   [shift_status()] or [shift_watch()] to follow source reading and newly
#'   registered child runs.
#' @param resume Whether to reuse complete existing downloads, extraction
#'   outputs, morphing results, or EPW outputs.
#' @param overwrite Whether to overwrite existing downloads, extraction outputs,
#'   morphing results, or EPW outputs.
#' @param session_label Optional download session label.
#' @export
shift_download <- S7::new_generic(
    "shift_download",
    "x",
    function(
        x,
        downloader = NULL,
        run = TRUE,
        background = FALSE,
        resume = TRUE,
        overwrite = FALSE,
        session_label = NULL,
        ui = shift_ui(),
        ...
    ) {
        if (S7::S7_inherits(x, ShiftRun)) {
            return(S7::S7_dispatch())
        }
        if (is.null(shift_run__current_reporter())) {
            options <- list(...)
            args <- list(
                run = run,
                background = background,
                resume = resume,
                overwrite = overwrite,
                session_label = session_label
            )
            reconstructible <- is.null(downloader)
            return(shift_stage__run_if_top(
                "download",
                x,
                shift_download,
                args = c(list(downloader = downloader), args, options),
                ui = ui,
                spec = c(args, list(options = options)),
                resumable = reconstructible,
                nonresumable_reason = if (!reconstructible) {
                    "A session-local Downloader instance cannot be reconstructed."
                }
            ))
        }
        S7::S7_dispatch()
    }
)

#' @rdname shift_api
#' @param periods A period table or named list of target years.
#'   [shift_epw_future()] also accepts a numeric vector of
#'   target years; each year becomes an independently named output period.
#' @param acquisition Acquisition transport for independent CMIP6 subset
#'   extraction: `"opendap"` (OPeNDAP multi-replica subsetting only), `"auto"`
#'   (OPeNDAP first with per-file HTTP download fallback into the same 2x2
#'   neighborhood store; when `epwshiftr.cmip6.replica_cooldown > 0`,
#'   transiently cooling OPeNDAP replicas stay deferred for OPeNDAP retry until
#'   the retry budget is exhausted, while endpoints whose error explicitly
#'   indicates a missing resource such as HTTP `404`/`410` or `"file not found"`,
#'   or whose retry budget is exhausted, fall back immediately), or `"http"`
#'   (HTTP download sliced into 2x2 neighborhoods).
#' @param fallback Extraction fallback policy.
#' @export
shift_extract <- S7::new_generic(
    "shift_extract",
    "x",
    function(
        x,
        sites = NULL,
        periods = NULL,
        variables = NULL,
        time = NULL,
        filters = list(),
        extraction_method = "nearest",
        fallback = c("auto", "error"),
        overwrite = FALSE,
        resume = TRUE,
        store = NULL,
        ui = shift_ui(),
        years = NULL,
        transform = NULL,
        acquisition = c("opendap", "auto", "http")
    ) {
        if (S7::S7_inherits(x, ShiftRun)) {
            return(S7::S7_dispatch())
        }
        if (is.null(shift_run__current_reporter())) {
            args <- list(
                sites = sites,
                periods = periods,
                variables = variables,
                time = time,
                filters = filters,
                extraction_method = extraction_method,
                fallback = fallback,
                overwrite = overwrite,
                resume = resume,
                years = years,
                transform = transform,
                acquisition = acquisition
            )
            is_incremental_spec <- S7::S7_inherits(x, ShiftReanalysisSpec) ||
                S7::S7_inherits(x, ShiftCmip6Spec)
            return(shift_stage__run_if_top(
                "extract",
                x,
                shift_extract,
                args = args,
                store = store,
                ui = ui,
                spec = shift_persist__extract_spec(args),
                resumable = !is_incremental_spec,
                nonresumable_reason = if (is_incremental_spec) {
                    "Incremental climate extraction resumes automatically when shift_extract() is called again on the same store."
                },
                pass_store = TRUE
            ))
        }
        S7::S7_dispatch()
    }
)

#' @rdname shift_api
#' @param baseline Optional baseline EPW path or
#'   `shift_site()` object containing `epw`.
#' @param reference Optional `ShiftReferenceSpec` or `ShiftClimate` stage
#'   containing historical model climate when required by `transform`.
#' @param calibration Optional observational reference (`ShiftReanalysisSpec`,
#'   plan-backed `ShiftReferenceSpec`, or `ShiftClimate` stage) containing
#'   observed weather when required by `transform`. In [shift_epw_future()], it
#'   is routed only to methods that accept observational input.
#' @param complete_only Whether [shift_morph()] should morph only complete
#'   extraction plans when a climate stage also contains failed or incomplete
#'   plans.
#' @param by Grouping columns used to create morphing cases.
#' @export
shift_morph <- S7::new_generic(
    "shift_morph",
    "x",
    function(
        x,
        baseline = NULL,
        transform,
        reference = NULL,
        calibration = NULL,
        strict = TRUE,
        complete_only = TRUE,
        by = c("source_id", "experiment_id", "variant_label", "period"),
        overwrite = FALSE,
        resume = TRUE,
        ui = shift_ui()
    ) {
        if (S7::S7_inherits(x, ShiftRun)) {
            return(S7::S7_dispatch())
        }
        if (is.null(shift_run__current_reporter())) {
            transform__validate_execution_inputs(
                transform,
                reference,
                calibration
            )
            args <- list(
                baseline = baseline,
                transform = transform,
                reference = reference,
                calibration = calibration,
                strict = strict,
                complete_only = complete_only,
                by = by,
                overwrite = overwrite,
                resume = resume
            )
            spec <- shift_persist__morph_spec(args)
            reconstructible <- is.null(baseline) || !is.null(spec$baseline)
            return(shift_stage__run_if_top(
                "morph",
                x,
                shift_morph,
                args = args,
                ui = ui,
                spec = spec,
                resumable = reconstructible,
                nonresumable_reason = if (!reconstructible) {
                    "The baseline exists only in this R session."
                }
            ))
        }
        S7::S7_dispatch()
    }
)

#' @rdname shift_api
#' @param dir In [shift_epw_future()], the user-facing delivery directory. In
#'   [shift_write()], an output directory inside the store root when writing
#'   from a `ShiftMorphed` stage (relative paths are resolved under the store
#'   root), or the user-facing export directory when exporting an existing
#'   `ShiftOutputs` stage.
#' @param separate Whether to create separate output directories per morphing case.
#' @param export_dir Optional directory outside or inside the store where EPW
#'   files should also be copied for user-facing delivery.
#' @export
shift_write <- S7::new_generic(
    "shift_write",
    "x",
    function(
        x,
        dir = NULL,
        separate = TRUE,
        export_dir = NULL,
        overwrite = FALSE,
        resume = TRUE,
        ui = shift_ui()
    ) {
        if (S7::S7_inherits(x, ShiftRun)) {
            return(S7::S7_dispatch())
        }
        if (is.null(shift_run__current_reporter())) {
            is_export <- S7::S7_inherits(x, ShiftOutputs)
            args <- list(
                dir = dir,
                separate = separate,
                export_dir = export_dir,
                overwrite = overwrite,
                resume = resume
            )
            spec <- args
            if (isTRUE(is_export)) {
                target_dir <- shift_export__resolve_target_dir(dir, export_dir)
                spec$dir <- shift_path__canonical_workflow_path(target_dir)
            }
            return(shift_stage__run_if_top(
                if (isTRUE(is_export)) "export_epw" else "write_epw",
                x,
                shift_write,
                args = args,
                ui = ui,
                spec = spec,
                auto_complete = isTRUE(is_export) || !is.null(export_dir)
            ))
        }
        S7::S7_dispatch()
    }
)

#' @rdname shift_api
#' @param strict If `TRUE`, abort when diagnostics contain errors. For
#'   `ShiftOutputs`, `ShiftRun`, and `ShiftBatch`, [shift_check()] verifies EPW
#'   file existence (store, export, and aggregated paths), recorded write-time
#'   readback status (`readback_verified`), and write-time QA status
#'   (`qa_status`); missing files, failed readback, or failed QA are errors,
#'   loose-audit QA warnings emit warnings (without aborting `strict = TRUE`),
#'   and legacy rows without recorded QA emit informational diagnostics.
#' @param network For a reanalysis source, whether to verify the configured
#'   token against the provider. The default performs local configuration
#'   checks only and never submits a data request.
#' @export
shift_check <- S7::new_generic(
    "shift_check",
    "x",
    function(
        x,
        strict = FALSE,
        network = FALSE,
        ...
    ) {
        checkmate::assert_flag(strict)
        checkmate::assert_flag(network)
        out <- S7::S7_dispatch()
        shift_table__new(out, view = "diagnostics")
    }
)

# shift_stage__finish_check {{{
shift_stage__finish_check <- function(diagnostics, strict, base = NULL) {
    out <- if (is.null(base)) {
        shift_stage__diagnostics_normalize(diagnostics)
    } else {
        shift_stage__bind_diagnostics(base, diagnostics)
    }
    if (isTRUE(strict)) {
        shift_stage__abort_diagnostics(out)
    }
    out
}
# }}}

# check methods
# S7::method(shift_check, ShiftStage) {{{
S7::method(shift_check, ShiftStage) <- function(
    x,
    strict = FALSE,
    network = FALSE,
    ...
) {
    shift_stage__finish_check(x@diagnostics, strict)
}
# }}}

# S7::method(shift_check, ShiftRequest) {{{
S7::method(shift_check, ShiftRequest) <- function(
    x,
    strict = FALSE,
    network = FALSE,
    ...
) {
    diagnostics <- if (!identical(x@meta$provider, "esgf")) {
        shift_stage__diagnostic(
            stage = "request",
            severity = "error",
            code = "unsupported_provider",
            message = sprintf(
                "Unsupported shift provider: %s",
                x@meta$provider
            ),
            action = "Use provider = 'esgf' or add a provider adapter."
        )
    } else {
        shift_stage__diagnostics_empty()
    }
    shift_stage__finish_check(diagnostics, strict)
}
# }}}

# Validate local CDS configuration for reanalysis sources and optionally
# authenticate it remotely without submitting a dataset retrieval request.
# S7::method(shift_check, ShiftReanalysisSpec) {{{
S7::method(shift_check, ShiftReanalysisSpec) <- function(
    x,
    strict = FALSE,
    network = FALSE,
    ...
) {
    diagnostics <- shift_stage__diagnostics_empty()
    config <- tryCatch(
        cds__config(),
        epwshiftr_cds_auth_error = function(error) error
    )
    if (inherits(config, "epwshiftr_cds_auth_error")) {
        diagnostics <- shift_stage__diagnostic(
            stage = "source",
            severity = "error",
            code = "cds_auth_missing",
            message = conditionMessage(config),
            action = paste(
                "Register for CDS access, create a personal access token,",
                "and configure `ECMWF_DATASTORES_KEY` or `~/.cdsapirc`."
            )
        )
    } else if (isTRUE(network)) {
        remote_error <- tryCatch(
            {
                cds__check_authentication(config = config)
                NULL
            },
            epwshiftr_cds_auth_error = function(error) error,
            epwshiftr_cds_request_error = function(error) error
        )
        if (!is.null(remote_error)) {
            auth_err <- inherits(remote_error, "epwshiftr_cds_auth_error")
            diagnostics <- shift_stage__diagnostic(
                stage = "source",
                severity = "error",
                code = if (auth_err) {
                    "cds_auth_invalid"
                } else {
                    "cds_auth_unavailable"
                },
                message = conditionMessage(remote_error),
                action = if (auth_err) {
                    "Replace the configured CDS personal access token."
                } else {
                    "Check network access and the CDS service status, then retry."
                }
            )
        }
    }
    shift_stage__finish_check(diagnostics, strict)
}
# }}}

# S7::method(shift_check, ShiftFiles) {{{
S7::method(shift_check, ShiftFiles) <- function(
    x,
    strict = FALSE,
    network = FALSE,
    ...
) {
    diagnostics <- shift_inspect__with_store(
        x,
        function(store) {
            files <- shift_inspect__file_catalog(store, x@ids$query_id)
            if (!nrow(files)) {
                return(shift_stage__diagnostic(
                    "files",
                    "error",
                    "missing_file_catalog",
                    "No file catalog rows were found for this collected file stage.",
                    query_id = x@ids$query_id,
                    action = "Run `shift_collect()` again."
                ))
            }
            shift_stage__diagnostics_empty()
        },
        allow_error = TRUE,
        default = shift_stage__diagnostic(
            "files",
            "error",
            "missing_store",
            "The store for this collected file stage cannot be opened.",
            query_id = x@ids$query_id,
            action = "Check that the store directory exists and is accessible."
        )
    )
    shift_stage__finish_check(diagnostics, strict, base = x@diagnostics)
}
# }}}

# S7::method(shift_check, ShiftDownload) {{{
S7::method(shift_check, ShiftDownload) <- function(
    x,
    strict = FALSE,
    network = FALSE,
    ...
) {
    diagnostics <- shift_inspect__with_store(
        x,
        function(store) {
            tasks <- shift_inspect__download_tasks(store, x@ids$session_id)
            failed <- if (nrow(tasks)) {
                tasks[tasks$status %in% STATE_DOWNLOAD_RETRYABLE_STATUSES]
            } else {
                data.table::data.table()
            }
            if (nrow(failed)) {
                return(shift_stage__diagnostic(
                    "download",
                    "error",
                    "download_failed",
                    sprintf(
                        "%d download task(s) failed or were cancelled.",
                        nrow(failed)
                    ),
                    query_id = x@ids$query_id,
                    session_id = x@ids$session_id,
                    action = "Retry `shift_download()` with resume = TRUE."
                ))
            }
            shift_stage__diagnostics_empty()
        },
        allow_error = TRUE,
        default = shift_stage__diagnostics_empty()
    )
    shift_stage__finish_check(diagnostics, strict, base = x@diagnostics)
}
# }}}

# S7::method(shift_check, ShiftClimate) {{{
S7::method(shift_check, ShiftClimate) <- function(
    x,
    strict = FALSE,
    network = FALSE,
    ...
) {
    plan_ids <- as.character(x@ids$plan_id)
    plan_ids <- plan_ids[!is.na(plan_ids) & nzchar(plan_ids)]
    coverage <- if (length(plan_ids)) {
        shift_inspect__with_store(
            x,
            function(store) store$coverage(plan_id = plan_ids)
        )
    } else {
        data.table::data.table()
    }
    shift_stage__finish_check(
        shift_stage__diagnostics_from_coverage(coverage),
        strict,
        base = x@diagnostics
    )
}
# }}}

# S7::method(shift_check, ShiftMorphed) {{{
S7::method(shift_check, ShiftMorphed) <- function(
    x,
    strict = FALSE,
    network = FALSE,
    ...
) {
    morph_id <- state__chr1(x@ids$morph_id)
    morph_diags <- shift_stage__diagnostics_empty()
    if (!is.na(morph_id) && nzchar(morph_id)) {
        rows <- shift_inspect__with_store(
            x,
            function(store) {
                morph_store__read_morph_rows(
                    store,
                    "epw_morph_result",
                    morph_id,
                    normalize = TRUE
                )
            },
            allow_error = TRUE,
            default = data.table::data.table()
        )
        if (nrow(rows)) {
            rows <- store_catalog__normalize_storage_state(
                rows,
                default_state = "internal",
                include_export = FALSE
            )
            store_path <- x@store_path
            diags <- vector("list", nrow(rows))
            k <- 0L
            for (i in seq_len(nrow(rows))) {
                rel_p <- state__chr1(rows[["output_path"]][[i]])
                abs_p <- if (
                    !is.na(rel_p) &&
                        nzchar(rel_p) &&
                        !is.null(store_path) &&
                        !is.na(store_path) &&
                        nzchar(store_path)
                ) {
                    store_abs_path(rel_p, root = store_path)
                } else {
                    rel_p
                }
                if (!is.na(abs_p) && nzchar(abs_p) && file.exists(abs_p)) {
                    next
                }
                st <- state__chr1(rows[["storage_state"]][[i]])
                k <- k + 1L
                diags[[k]] <- if (identical(st, "pruned")) {
                    shift_stage__diagnostic(
                        "morphed",
                        "warning",
                        "pruned_morph_result",
                        sprintf(
                            "Intermediate morphed Parquet was pruned after EPW verification for result %s.",
                            rows[["result_id"]][[i]]
                        ),
                        morph_id = morph_id,
                        case_id = state__chr1(rows[["case_id"]][[i]]),
                        action = "Inspect final EPWs via `shift_outputs()`, or run `shift_morph(..., overwrite = TRUE)` to regenerate Parquet."
                    )
                } else {
                    shift_stage__diagnostic(
                        "morphed",
                        "error",
                        "missing_morph_result",
                        sprintf(
                            "Morphed Parquet output file is missing on disk for result %s: %s",
                            rows[["result_id"]][[i]],
                            if (is.na(abs_p) || !nzchar(abs_p)) {
                                "<unset>"
                            } else {
                                abs_p
                            }
                        ),
                        morph_id = morph_id,
                        case_id = state__chr1(rows[["case_id"]][[i]]),
                        action = "Run `shift_morph(..., overwrite = TRUE)` to rebuild missing morphed Parquet files."
                    )
                }
            }
            if (k > 0L) {
                morph_diags <- data.table::rbindlist(
                    diags[seq_len(k)],
                    use.names = TRUE,
                    fill = TRUE
                )
            }
        }
    }
    combined <- shift_stage__bind_diagnostics(x@diagnostics, morph_diags)
    if (nrow(combined)) {
        combined <- unique(combined)
    }
    shift_stage__finish_check(combined, strict)
}
# }}}

# Evaluate recorded write-time readback and loose-audit QA diagnostics for one
# EPW output row (shared between future EPW outputs and aggregated EPW outputs).
# shift_stage__check_qa_row {{{
shift_stage__check_qa_row <- function(
    outputs,
    i,
    label,
    row_morph_id = NA_character_,
    row_case_id = NA_character_,
    row_period = NA_character_,
    rerun_action = "Re-run `shift_write(..., overwrite = TRUE)`",
    inspect_action = "Inspect `shift_outputs()` QA summary columns (`qa_status`, `qa_warning_count`, `qa_abnormal_replaced`, `qa_physical_issues`, `qa_json`)."
) {
    cols <- names(outputs)
    out <- vector("list", 2L)
    n_out <- 0L
    push <- function(diag) {
        n_out <<- n_out + 1L
        out[[n_out]] <<- diag
    }

    rb <- if ("readback_verified" %in% cols) {
        outputs[["readback_verified"]][[i]]
    } else {
        NA
    }
    if (identical(rb, FALSE)) {
        push(shift_stage__diagnostic(
            "outputs",
            "error",
            "epw_readback_failed",
            sprintf(
                "EPW write-time readback verification failed for %s.",
                label
            ),
            morph_id = row_morph_id,
            case_id = row_case_id,
            period = row_period,
            action = paste0(
                rerun_action,
                " and inspect the source weather data."
            )
        ))
    } else if (is.na(rb)) {
        push(shift_stage__diagnostic(
            "outputs",
            "info",
            "epw_qa_unrecorded",
            sprintf(
                "Write-time QA and readback verification were not recorded for %s.",
                label
            ),
            morph_id = row_morph_id,
            case_id = row_case_id,
            period = row_period,
            action = paste0(
                rerun_action,
                " to record write-time QA and readback verification."
            )
        ))
    }

    qs <- if ("qa_status" %in% cols) {
        tolower(state__chr1(outputs[["qa_status"]][[i]]))
    } else {
        NA_character_
    }
    warn_n <- if ("qa_warning_count" %in% cols) {
        suppressWarnings(as.integer(outputs[["qa_warning_count"]][[i]]))
    } else {
        NA_integer_
    }
    repl_n <- if ("qa_abnormal_replaced" %in% cols) {
        suppressWarnings(as.integer(outputs[["qa_abnormal_replaced"]][[i]]))
    } else {
        NA_integer_
    }
    phys_n <- if ("qa_physical_issues" %in% cols) {
        suppressWarnings(as.integer(outputs[["qa_physical_issues"]][[i]]))
    } else {
        NA_integer_
    }

    if (qs %in% c("error", "failed")) {
        push(shift_stage__diagnostic(
            "outputs",
            "error",
            "epw_qa_failed",
            sprintf("EPW write-time QA failed for %s.", label),
            morph_id = row_morph_id,
            case_id = row_case_id,
            period = row_period,
            action = paste0(
                rerun_action,
                " and inspect upstream diagnostics."
            )
        ))
    } else {
        has_qa_warn <- identical(qs, "warning") ||
            (!is.na(warn_n) && warn_n > 0L) ||
            (!is.na(repl_n) && repl_n > 0L) ||
            (!is.na(phys_n) && phys_n > 0L)
        if (isTRUE(has_qa_warn)) {
            detail_parts <- character()
            if (!is.na(repl_n) && repl_n > 0L) {
                detail_parts <- c(
                    detail_parts,
                    sprintf("%d abnormal value(s) replaced", repl_n)
                )
            }
            if (!is.na(phys_n) && phys_n > 0L) {
                detail_parts <- c(
                    detail_parts,
                    sprintf("%d physical range anomaly/anomalies", phys_n)
                )
            }
            if (!length(detail_parts) && "qa_json" %in% cols) {
                qa_txt <- state__chr1(outputs[["qa_json"]][[i]])
                if (!is.na(qa_txt) && nzchar(qa_txt)) {
                    parsed <- tryCatch(
                        jsonlite::fromJSON(qa_txt, simplifyVector = TRUE),
                        error = function(e) NULL
                    )
                    if (is.list(parsed) && length(parsed$warnings)) {
                        detail_parts <- paste(
                            as.character(parsed$warnings),
                            collapse = "; "
                        )
                    }
                }
            }
            msg <- if (length(detail_parts)) {
                sprintf(
                    "EPW write-time QA recorded warning(s) for %s: %s.",
                    label,
                    paste(detail_parts, collapse = "; ")
                )
            } else {
                sprintf(
                    "EPW write-time QA recorded warning(s) for %s.",
                    label
                )
            }
            push(shift_stage__diagnostic(
                "outputs",
                "warning",
                "epw_qa_warning",
                msg,
                morph_id = row_morph_id,
                case_id = row_case_id,
                period = row_period,
                action = inspect_action
            ))
        }
    }

    out[seq_len(n_out)]
}
# }}}

# Run the shared per-row label fallback, path check hook, write-time QA audit,
# and diagnostic accumulation loop across future and aggregated EPW manifests.
# shift_stage__check_output_rows {{{
shift_stage__check_output_rows <- function(
    outputs,
    path_col = NULL,
    default_morph_id = NA_character_,
    label_prefix = "output row",
    check_paths = NULL,
    rerun_action = "Re-run `shift_write(..., overwrite = TRUE)`",
    inspect_action = "Inspect `shift_outputs()` QA summary columns (`qa_status`, `qa_warning_count`, `qa_abnormal_replaced`, `qa_physical_issues`, `qa_json`)."
) {
    n <- nrow(outputs)
    if (!n) {
        return(shift_stage__diagnostics_empty())
    }
    cols <- names(outputs)
    has_product_id <- "product_id" %in% cols
    has_morph_id <- "morph_id" %in% cols
    has_case_id <- "case_id" %in% cols
    has_period <- "period" %in% cols

    row_diags <- vector("list", n)
    for (i in seq_len(n)) {
        raw_path <- if (!is.null(path_col)) {
            state__chr1(outputs[[path_col]][[i]])
        } else {
            NA_character_
        }
        row_morph_id <- if (has_morph_id) {
            state__chr1(outputs[["morph_id"]][[i]])
        } else {
            state__chr1(default_morph_id)
        }
        row_case_id <- if (has_case_id) {
            state__chr1(outputs[["case_id"]][[i]])
        } else {
            NA_character_
        }
        row_period <- if (has_period) {
            state__chr1(outputs[["period"]][[i]])
        } else {
            NA_character_
        }
        label <- if (has_product_id) {
            state__nonempty_chr1(outputs[["product_id"]][[i]], default = NULL)
        } else {
            NULL
        }
        if (is.null(label)) {
            label <- if (!is.na(raw_path) && nzchar(raw_path)) {
                basename(raw_path)
            } else {
                sprintf("%s %d", label_prefix, i)
            }
        }

        path_diags <- if (is.function(check_paths)) {
            check_paths(
                outputs = outputs,
                i = i,
                raw_path = raw_path,
                label = label,
                row_morph_id = row_morph_id,
                row_case_id = row_case_id,
                row_period = row_period
            )
        } else {
            list()
        }
        qa_rows <- shift_stage__check_qa_row(
            outputs = outputs,
            i = i,
            label = label,
            row_morph_id = row_morph_id,
            row_case_id = row_case_id,
            row_period = row_period,
            rerun_action = rerun_action,
            inspect_action = inspect_action
        )
        if (length(path_diags) || length(qa_rows)) {
            row_diags[[i]] <- c(path_diags, qa_rows)
        }
    }

    flat <- unlist(row_diags, recursive = FALSE, use.names = FALSE)
    if (!length(flat)) {
        return(shift_stage__diagnostics_empty())
    }
    do.call(shift_stage__bind_diagnostics, flat)
}
# }}}

# Check EPW output records for disk existence (both store and export paths),
# write-time readback verification, and loose-audit QA summary warnings.
# Missing files, failed readback, or failed QA emit errors; QA warnings emit
# warnings; unrecorded legacy rows emit info; clean rows emit zero rows.
# shift_stage__check_outputs {{{
shift_stage__check_outputs <- function(
    outputs,
    store_path = NULL,
    morph_id = NA_character_,
    expected_outputs = TRUE
) {
    outputs <- data.table::as.data.table(outputs)
    if (!nrow(outputs)) {
        if (!isTRUE(expected_outputs)) {
            return(shift_stage__diagnostics_empty())
        }
        return(shift_stage__diagnostic(
            "outputs",
            "error",
            "missing_epw_output",
            "Expected EPW output files were not found.",
            morph_id = state__chr1(morph_id),
            action = "Run `shift_write()` again or check the output directory."
        ))
    }

    outputs <- store_catalog__normalize_storage_state(
        outputs,
        default_state = "internal",
        include_export = TRUE
    )
    store_obj <- NULL
    if (
        !is.null(store_path) &&
            !is.na(store_path) &&
            nzchar(store_path) &&
            file.exists(file.path(store_path, "manifest.duckdb"))
    ) {
        store_obj <- tryCatch(
            EsgStore$new(store_path),
            error = function(e) NULL
        )
        if (!is.null(store_obj)) {
            on.exit(try(store_obj$close(), silent = TRUE), add = TRUE)
        }
    }
    store_ref <- if (!is.null(store_obj)) store_obj else store_path
    path_cols <- intersect(
        c("path", "output_path", "relative_path"),
        names(outputs)
    )
    path_col <- if (length(path_cols)) path_cols[[1L]] else NULL
    has_export <- "export_path" %in% names(outputs)

    corrupted_export_diag <- function(
        label,
        exp_path,
        row_morph_id,
        row_case_id,
        row_period
    ) {
        shift_stage__diagnostic(
            "outputs",
            "error",
            "corrupted_exported_epw_output",
            sprintf(
                "Exported EPW output file failed integrity verification for %s: %s",
                label,
                exp_path
            ),
            morph_id = row_morph_id,
            case_id = row_case_id,
            period = row_period,
            action = "Run `shift_resume()` or `shift_write(..., overwrite = TRUE)` to rebuild corrupted EPW files."
        )
    }

    check_paths <- function(
        outputs,
        i,
        raw_path,
        label,
        row_morph_id,
        row_case_id,
        row_period
    ) {
        out <- list()
        row_i <- outputs[i, , drop = FALSE]
        st <- state__chr1(row_i[["storage_state"]][[1L]])
        exp_path <- if (has_export) {
            state__chr1(row_i[["export_path"]][[1L]])
        } else {
            NA_character_
        }
        exp_full <- if (!is.na(exp_path) && nzchar(exp_path)) {
            path.expand(exp_path)
        } else {
            NA_character_
        }

        if (identical(st, "external")) {
            if (is.na(exp_full) || !file.exists(exp_full)) {
                out[[length(out) + 1L]] <- shift_stage__diagnostic(
                    "outputs",
                    "error",
                    "missing_exported_epw_output",
                    sprintf(
                        "Exported EPW output file is missing on disk for %s: %s",
                        label,
                        if (is.na(exp_path) || !nzchar(exp_path)) {
                            "<unset>"
                        } else {
                            exp_path
                        }
                    ),
                    morph_id = row_morph_id,
                    case_id = row_case_id,
                    period = row_period,
                    action = "Run `shift_resume()` or `shift_write()` again to rebuild missing EPW files."
                )
            } else if (
                !morph_store__export_file_valid(
                    row_i,
                    store_ref,
                    verify_hash = TRUE,
                    require_integrity = TRUE
                )
            ) {
                out[[length(out) + 1L]] <- corrupted_export_diag(
                    label,
                    exp_path,
                    row_morph_id,
                    row_case_id,
                    row_period
                )
            }
            return(out)
        }

        if (identical(st, "pruned")) {
            if (is.na(exp_full) || !file.exists(exp_full)) {
                out[[length(out) + 1L]] <- shift_stage__diagnostic(
                    "outputs",
                    "warning",
                    "pruned_epw_output",
                    sprintf(
                        "Store-internal EPW output file was pruned for %s and has no active export copy on disk.",
                        label
                    ),
                    morph_id = row_morph_id,
                    case_id = row_case_id,
                    period = row_period,
                    action = "Run `shift_resume()` to rebuild this EPW output offline from saved extracts if needed."
                )
            } else if (
                !morph_store__export_file_valid(
                    row_i,
                    store_ref,
                    verify_hash = TRUE,
                    require_integrity = TRUE
                )
            ) {
                out[[length(out) + 1L]] <- corrupted_export_diag(
                    label,
                    exp_path,
                    row_morph_id,
                    row_case_id,
                    row_period
                )
            }
            return(out)
        }

        # 1. Verify store-backed EPW file exists and matches manifest integrity.
        if (is.na(raw_path) || !nzchar(raw_path)) {
            out[[length(out) + 1L]] <- shift_stage__diagnostic(
                "outputs",
                "error",
                "missing_epw_output",
                sprintf("EPW output file path is missing for %s.", label),
                morph_id = row_morph_id,
                case_id = row_case_id,
                period = row_period,
                action = "Run `shift_write()` again or check the output directory."
            )
        } else {
            abs_path <- if (
                !is.null(store_path) &&
                    !is.na(store_path) &&
                    nzchar(store_path)
            ) {
                store_abs_path(raw_path, root = store_path)
            } else {
                raw_path
            }
            if (!file.exists(abs_path)) {
                out[[length(out) + 1L]] <- shift_stage__diagnostic(
                    "outputs",
                    "error",
                    "missing_epw_output",
                    sprintf(
                        "EPW output file is missing on disk for %s: %s",
                        label,
                        abs_path
                    ),
                    morph_id = row_morph_id,
                    case_id = row_case_id,
                    period = row_period,
                    action = "Run `shift_write()` again or check the output directory."
                )
            } else if (
                !morph_store__epw_output_file_valid(
                    row_i,
                    store_ref,
                    verify_hash = TRUE,
                    check_export = FALSE
                )
            ) {
                out[[length(out) + 1L]] <- shift_stage__diagnostic(
                    "outputs",
                    "error",
                    "corrupted_epw_output",
                    sprintf(
                        "EPW output file failed integrity verification for %s: %s",
                        label,
                        abs_path
                    ),
                    morph_id = row_morph_id,
                    case_id = row_case_id,
                    period = row_period,
                    action = "Run `shift_resume()` or `shift_write(..., overwrite = TRUE)` to rebuild corrupted EPW files."
                )
            }
        }

        # 2. Verify exported EPW file exists and matches checksum when recorded.
        if (has_export && !is.na(exp_full)) {
            if (!file.exists(exp_full)) {
                out[[length(out) + 1L]] <- shift_stage__diagnostic(
                    "outputs",
                    "error",
                    "missing_exported_epw_output",
                    sprintf(
                        "Exported EPW output file is missing on disk for %s: %s",
                        label,
                        exp_path
                    ),
                    morph_id = row_morph_id,
                    case_id = row_case_id,
                    period = row_period,
                    action = "Run `shift_write()` again to re-export missing EPW files."
                )
            } else if (
                !morph_store__export_file_valid(
                    row_i,
                    store_ref,
                    verify_hash = TRUE,
                    require_integrity = TRUE
                )
            ) {
                out[[length(out) + 1L]] <- corrupted_export_diag(
                    label,
                    exp_path,
                    row_morph_id,
                    row_case_id,
                    row_period
                )
            }
        }
        out
    }

    shift_stage__check_output_rows(
        outputs = outputs,
        path_col = path_col,
        default_morph_id = morph_id,
        label_prefix = "output row",
        check_paths = check_paths
    )
}
# }}}

# Check aggregated EPW output records (e.g., ShiftBatch@meta$aggregated) for
# disk existence, write-time readback verification, and loose-audit QA summary
# warnings using the same diagnostic severities and codes as future outputs.
# shift_stage__check_aggregated_outputs {{{
shift_stage__check_aggregated_outputs <- function(aggregated) {
    if (
        is.null(aggregated) ||
            !is.data.frame(aggregated) ||
            !nrow(aggregated) ||
            !"epw" %in% names(aggregated)
    ) {
        return(shift_stage__diagnostics_empty())
    }
    agg <- data.table::as.data.table(aggregated)

    check_paths <- function(
        outputs,
        i,
        raw_path,
        label,
        row_morph_id,
        row_case_id,
        row_period
    ) {
        if (is.na(raw_path) || !nzchar(raw_path) || !file.exists(raw_path)) {
            return(list(shift_stage__diagnostic(
                "outputs",
                "error",
                "missing_aggregated_epw_output",
                sprintf(
                    "Aggregated EPW output file is missing on disk for %s: %s",
                    label,
                    raw_path
                ),
                period = row_period,
                action = "Re-run `shift_epw_aggregate()` to regenerate missing aggregated EPW files."
            )))
        }
        list()
    }

    shift_stage__check_output_rows(
        outputs = agg,
        path_col = "epw",
        label_prefix = "aggregated output row",
        check_paths = check_paths,
        rerun_action = "Re-run `shift_epw_aggregate(..., overwrite = TRUE)`",
        inspect_action = "Inspect `shift_outputs(..., aggregated = TRUE)` QA summary columns (`qa_status`, `qa_warning_count`, `qa_abnormal_replaced`, `qa_physical_issues`, `qa_json`)."
    )
}
# }}}

# S7::method(shift_check, ShiftOutputs) {{{
S7::method(shift_check, ShiftOutputs) <- function(
    x,
    strict = FALSE,
    network = FALSE,
    ...
) {
    outputs <- shift_outputs(x, refresh = FALSE)
    diagnostics <- shift_stage__check_outputs(
        outputs = outputs,
        store_path = x@store_path,
        morph_id = x@ids$morph_id,
        expected_outputs = TRUE
    )
    combined <- shift_stage__bind_diagnostics(x@diagnostics, diagnostics)
    if (nrow(combined)) {
        combined <- unique(combined)
    }
    shift_stage__finish_check(combined, strict)
}
# }}}

# Validate a persisted ShiftRun including its output availability, recorded
# readback verification status, and loose-audit QA summary warnings.
# S7::method(shift_check, ShiftRun) {{{
S7::method(shift_check, ShiftRun) <- function(
    x,
    strict = FALSE,
    network = FALSE,
    ...
) {
    status <- shift_status(x, refresh = FALSE)
    task <- state__chr1(x@meta$run$task[[1L]])
    morph_id <- state__chr1(x@ids$morph_id)
    steps <- data.table::as.data.table(shift_stage__coalesce(
        x@meta$steps,
        data.table::data.table()
    ))
    latest_step_task <- if (nrow(steps) && "task" %in% names(steps)) {
        done_steps <- if ("status" %in% names(steps)) {
            steps[steps[["status"]] %in% c("completed", "partial")]
        } else {
            steps
        }
        if (nrow(done_steps)) {
            state__chr1(done_steps[["task"]][[nrow(done_steps)]])
        } else {
            NA_character_
        }
    } else {
        NA_character_
    }
    has_output_stage <- (identical(task, "future_epw") &&
        status %in% c("completed", "partial") &&
        !is.na(morph_id) &&
        nzchar(morph_id)) ||
        (status %in%
            c("completed", "partial", "waiting") &&
            (task %in%
                c("write_epw", "export_epw") ||
                latest_step_task %in% c("write_epw", "export_epw")))
    output_diags <- if (isTRUE(has_output_stage)) {
        outputs <- shift_outputs(x, refresh = FALSE)
        shift_stage__check_outputs(
            outputs = outputs,
            store_path = x@store_path,
            morph_id = morph_id,
            expected_outputs = TRUE
        )
    } else {
        shift_stage__diagnostics_empty()
    }
    combined <- shift_stage__bind_diagnostics(x@diagnostics, output_diags)
    if (nrow(combined)) {
        combined <- unique(combined)
    }
    shift_stage__finish_check(combined, strict)
}
# }}}

# shift_stage__diagnostics_from_coverage {{{
shift_stage__diagnostics_from_coverage <- function(coverage) {
    coverage <- data.table::as.data.table(coverage)
    if (!nrow(coverage)) {
        return(shift_stage__diagnostics_empty())
    }
    diagnostics <- vector("list", nrow(coverage))
    for (i in seq_len(nrow(coverage))) {
        row <- coverage[i]
        if (isTRUE(row$complete[[1L]])) {
            diagnostics[[i]] <- shift_stage__diagnostics_empty()
            next
        }
        severity <- if (identical(row$status[[1L]], "failed")) {
            "error"
        } else {
            "warning"
        }
        message <- if (
            !is.na(row$last_error[[1L]]) && nzchar(row$last_error[[1L]])
        ) {
            row$last_error[[1L]]
        } else {
            "Extraction coverage is incomplete."
        }
        diagnostics[[i]] <- shift_stage__diagnostic(
            "extract",
            severity,
            "incomplete_extraction",
            message,
            query_id = row$query_id[[1L]],
            plan_id = row$plan_id[[1L]],
            variable_id = row$variable_id[[1L]],
            action = "Run `shift_extract()` again or inspect `shift_inspect(..., \"coverage\")`."
        )
    }
    do.call(shift_stage__bind_diagnostics, diagnostics)
}
# }}}

# Resolve and validate the target export directory for ShiftOutputs export.
# shift_export__resolve_target_dir {{{
shift_export__resolve_target_dir <- function(dir = NULL, export_dir = NULL) {
    checkmate::assert_string(dir, min.chars = 1L, null.ok = TRUE)
    checkmate::assert_string(export_dir, min.chars = 1L, null.ok = TRUE)
    if (is.null(dir) && is.null(export_dir)) {
        cli::cli_abort(c(
            "Exporting a {.cls ShiftOutputs} stage with {.fn shift_write} requires a target directory.",
            "i" = "Supply `dir` or `export_dir`."
        ))
    }
    if (!is.null(dir) && !is.null(export_dir)) {
        norm_dir <- normalizePath(
            path.expand(dir),
            winslash = "/",
            mustWork = FALSE
        )
        norm_export <- normalizePath(
            path.expand(export_dir),
            winslash = "/",
            mustWork = FALSE
        )
        if (!identical(norm_dir, norm_export)) {
            cli::cli_abort(c(
                "Supply only one of `dir` or `export_dir` when exporting a {.cls ShiftOutputs} stage.",
                "x" = "`dir` ({.path {dir}}) and `export_dir` ({.path {export_dir}}) differ."
            ))
        }
        return(export_dir)
    }
    shift_stage__coalesce(export_dir, dir)
}
# }}}

# Compute the user-facing export path for one generated EPW row.
# shift_export__export_target_path {{{
shift_export__export_target_path <- function(row, dir, separate = TRUE) {
    path <- shift_stage__effective_output_paths(row)[[1L]]
    filename <- basename(path)
    if (isTRUE(separate)) {
        parts <- unlist(
            row[,
                intersect(
                    c(
                        "source_id",
                        "experiment_id",
                        "variant_label",
                        "period",
                        "sequence_id",
                        "weather_year"
                    ),
                    names(row)
                ),
                with = FALSE
            ],
            use.names = FALSE
        )
        parts <- morpher__safe_path(parts[!is.na(parts) & nzchar(parts)])
        return(do.call(file.path, as.list(c(dir, parts, filename))))
    }
    file.path(dir, filename)
}
# }}}

# Copy registered EPW outputs to a user-facing directory and annotate the stage
# and DuckDB epw_output rows with export_path, export_sha256, and export_size.
# shift_export__export_outputs {{{
shift_export__export_outputs <- function(
    x,
    dir,
    separate = TRUE,
    overwrite = FALSE,
    resume = TRUE,
    repair_corrupted = FALSE,
    owned_export_paths = character(),
    owned_output_ids = character(),
    exclude_run_ids = character(),
    reporter = NULL
) {
    dir <- shift_path__canonical_workflow_path(dir)
    outputs <- data.table::copy(shift_outputs(x))
    n_out <- nrow(outputs)
    if (!n_out) {
        return(x)
    }
    checkmate::assert_flag(repair_corrupted)
    checkmate::assert_character(owned_export_paths, any.missing = FALSE)
    checkmate::assert_character(owned_output_ids, any.missing = FALSE)
    checkmate::assert_character(exclude_run_ids, any.missing = FALSE)
    owned_norm <- owned_export_paths[nzchar(owned_export_paths)]
    if (length(owned_norm)) {
        owned_norm <- normalizePath(
            path.expand(owned_norm),
            winslash = "/",
            mustWork = FALSE
        )
    }
    outputs <- store_catalog__normalize_storage_state(
        outputs,
        default_state = "internal",
        include_export = TRUE
    )
    meta_res <- shift_inspect__with_store(x, function(store) {
        export_path <- character(n_out)
        export_sha256 <- character(n_out)
        export_size <- numeric(n_out)
        source_paths <- shift_stage__resolve_output_paths(
            outputs,
            store_path = store$path,
            prefer_existing_export = FALSE
        )
        for (i in seq_len(n_out)) {
            row_i <- outputs[i, , drop = FALSE]
            st_i <- state__chr1(row_i[["storage_state"]][[1L]])
            if (
                !morph_store__epw_output_file_valid(
                    row_i,
                    store,
                    verify_hash = TRUE,
                    check_export = !identical(st_i, "internal")
                )
            ) {
                cli::cli_abort(
                    "Cannot export missing or corrupted EPW output: {.path {source_paths[[i]]}}."
                )
            }
        }
        for (i in seq_len(n_out)) {
            if (!is.null(reporter)) {
                reporter$check_cancel("write_epw")
                label <- sprintf(
                    "Exporting %s/%s/%s",
                    outputs$experiment_id[[i]],
                    outputs$variant_label[[i]],
                    outputs$period[[i]]
                )
                reporter$unit_started(
                    label,
                    current = i,
                    total = n_out,
                    details = list(
                        unit_type = "epw_export",
                        scenario = outputs$experiment_id[[i]],
                        period = outputs$period[[i]]
                    )
                )
            }
            source <- state__nonempty_chr1(source_paths[[i]], "")
            target <- shift_export__export_target_path(
                outputs[i],
                dir = dir,
                separate = separate
            )
            if (dir.exists(target)) {
                cli::cli_abort(
                    "Cannot export EPW output because target path is an existing directory: {.path {target}}."
                )
            }
            if (!nzchar(source) || !file.exists(source)) {
                cli::cli_abort(
                    "Cannot export missing EPW output: {.path {source}}."
                )
            }
            same_file <- file.exists(target) &&
                identical(
                    normalizePath(source, winslash = "/", mustWork = TRUE),
                    normalizePath(target, winslash = "/", mustWork = TRUE)
                )
            src_sz <- as.numeric(file.info(source, extra_cols = FALSE)$size)
            src_sha <- NULL
            do_overwrite <- isTRUE(overwrite)
            reused <- same_file
            if (file.exists(target) && !same_file && !isTRUE(do_overwrite)) {
                if (!isTRUE(resume)) {
                    cli::cli_abort(
                        "Export target already exists: {.path {target}}."
                    )
                }
                tgt_sz <- as.numeric(file.info(target, extra_cols = FALSE)$size)
                src_sha <- checksum_file(source)
                same_content <- !is.na(src_sz) &&
                    !is.na(tgt_sz) &&
                    src_sz == tgt_sz &&
                    identical(
                        tolower(src_sha),
                        tolower(checksum_file(target))
                    )
                if (isTRUE(same_content)) {
                    reused <- TRUE
                } else {
                    target_norm <- normalizePath(
                        target,
                        winslash = "/",
                        mustWork = FALSE
                    )
                    row_exp <- state__chr1(outputs[["export_path"]][[i]])
                    row_exp_norm <- if (!is.na(row_exp) && nzchar(row_exp)) {
                        normalizePath(
                            path.expand(row_exp),
                            winslash = "/",
                            mustWork = FALSE
                        )
                    } else {
                        NA_character_
                    }
                    target_owned <- identical(target_norm, row_exp_norm) ||
                        target_norm %in% owned_norm
                    if (isTRUE(repair_corrupted) && isTRUE(target_owned)) {
                        if (
                            isTRUE(
                                morph_store__path_owned_by_other_valid_output(
                                    store,
                                    target_norm,
                                    exclude_output_ids = c(
                                        state__chr_nonempty(
                                            outputs[["output_id"]][[i]]
                                        ),
                                        state__chr_nonempty(owned_output_ids)
                                    ),
                                    exclude_morph_ids = state__chr_nonempty(
                                        outputs[["morph_id"]][[i]]
                                    ),
                                    exclude_run_ids = state__chr_nonempty(
                                        exclude_run_ids
                                    )
                                )
                            )
                        ) {
                            cli::cli_abort(
                                "Export target already exists and belongs to another valid EPW output: {.path {target}}. Rerun with {.code overwrite = TRUE} to replace it."
                            )
                        }
                        do_overwrite <- TRUE
                    } else {
                        cli::cli_abort(
                            "Export target already exists with different content: {.path {target}}."
                        )
                    }
                }
            }
            if (!same_file && (!file.exists(target) || isTRUE(do_overwrite))) {
                dir.create(
                    dirname(target),
                    recursive = TRUE,
                    showWarnings = FALSE
                )
                tmp_target <- file.path(
                    dirname(target),
                    sprintf(".tmp-export-%s-%s", Sys.getpid(), basename(target))
                )
                tryCatch(
                    {
                        copied <- file.copy(
                            source,
                            tmp_target,
                            overwrite = TRUE
                        )
                        if (!isTRUE(copied)) {
                            cli::cli_abort(
                                "Failed to export EPW output to {.path {target}}."
                            )
                        }
                        if (!isTRUE(epw_file__rename(tmp_target, target))) {
                            ok <- file.copy(
                                source,
                                target,
                                overwrite = do_overwrite
                            )
                            if (!isTRUE(ok)) {
                                cli::cli_abort(
                                    "Failed to export EPW output to {.path {target}}."
                                )
                            }
                        }
                    },
                    finally = unlink(tmp_target, force = TRUE)
                )
            }
            export_path[[i]] <- normalizePath(
                target,
                winslash = "/",
                mustWork = TRUE
            )
            if (is.null(src_sha)) {
                src_sha <- checksum_file(source)
            }
            export_sha256[[i]] <- src_sha
            export_size[[i]] <- src_sz
            if (!is.null(reporter)) {
                if (isTRUE(reused)) {
                    reporter$unit_skipped(
                        sprintf("Reused export %s", basename(target)),
                        current = i,
                        total = n_out,
                        details = list(export_path = export_path[[i]])
                    )
                } else {
                    reporter$unit_completed(
                        sprintf("Exported %s", basename(target)),
                        current = i,
                        total = n_out,
                        outcome = "completed",
                        details = list(export_path = export_path[[i]])
                    )
                }
            }
        }
        # Only internal store-backed outputs record secondary export metadata;
        # never overwrite an authoritative external row when copying elsewhere.
        if ("output_id" %in% names(outputs) && length(outputs$output_id)) {
            internal_idx <- collapse::whichv(
                outputs[["storage_state"]] == "internal" &
                    !is.na(outputs[["output_id"]]) &
                    nzchar(outputs[["output_id"]]),
                TRUE
            )
            if (length(internal_idx)) {
                morph_store__update_epw_exports(
                    store = store,
                    output_ids = outputs$output_id[internal_idx],
                    export_paths = export_path[internal_idx],
                    export_sha256 = export_sha256[internal_idx],
                    export_size = export_size[internal_idx]
                )
            }
        }
        list(
            export_path = export_path,
            export_sha256 = export_sha256,
            export_size = export_size
        )
    })
    data.table::set(outputs, j = "export_path", value = meta_res$export_path)
    data.table::set(
        outputs,
        j = "export_sha256",
        value = meta_res$export_sha256
    )
    data.table::set(outputs, j = "export_size", value = meta_res$export_size)
    x@meta$outputs <- outputs
    x@meta$export_dir <- dir
    x@meta$paths <- shift_stage__effective_output_paths(outputs)
    x
}
# }}}

# Resolve one disk path per output row, preserving exact row alignment and NA
# slots when neither an external nor an internal path is available.
# shift_stage__resolve_output_paths {{{
shift_stage__resolve_output_paths <- function(
    outputs,
    store_path = NULL,
    prefer_existing_export = TRUE
) {
    if (is.null(outputs) || !is.data.frame(outputs) || !nrow(outputs)) {
        return(character())
    }
    outputs <- store_catalog__normalize_storage_state(
        outputs,
        default_state = "internal",
        include_export = TRUE
    )
    n <- nrow(outputs)
    out <- rep.int(NA_character_, n)
    has_store <- !is.null(store_path) &&
        !is.na(store_path) &&
        nzchar(store_path)
    has_exp <- "export_path" %in% names(outputs)
    int_col <- intersect(
        c("path", "output_path", "relative_path"),
        names(outputs)
    )
    has_int <- length(int_col) > 0L

    for (i in seq_len(n)) {
        st <- state__chr1(outputs[["storage_state"]][[i]])
        exp_raw <- if (has_exp) {
            state__chr1(outputs[["export_path"]][[i]])
        } else {
            NA_character_
        }
        exp_abs <- if (!is.na(exp_raw) && nzchar(exp_raw)) {
            path.expand(exp_raw)
        } else {
            NA_character_
        }
        int_raw <- if (has_int) {
            state__chr1(outputs[[int_col[[1L]]]][[i]])
        } else {
            NA_character_
        }
        int_abs <- if (!is.na(int_raw) && nzchar(int_raw)) {
            if (has_store) {
                store_abs_path(int_raw, root = store_path)
            } else {
                int_raw
            }
        } else {
            NA_character_
        }

        if (identical(st, "external")) {
            out[[i]] <- exp_abs
        } else if (identical(st, "pruned")) {
            if (!is.na(exp_abs) && nzchar(exp_abs) && file.exists(exp_abs)) {
                out[[i]] <- exp_abs
            }
        } else if (
            isTRUE(prefer_existing_export) &&
                !is.na(exp_abs) &&
                file.exists(exp_abs)
        ) {
            out[[i]] <- exp_abs
        } else if (!is.na(int_abs)) {
            out[[i]] <- int_abs
        } else if (!is.na(exp_abs)) {
            out[[i]] <- exp_abs
        }
    }
    out
}
# }}}

# Resolve one non-empty path per output row, preferring export_path over path
# and output_path so unexported NA export_path columns fall back cleanly.
# shift_stage__effective_output_paths {{{
shift_stage__effective_output_paths <- function(rows) {
    if (is.null(rows) || !is.data.frame(rows) || !nrow(rows)) {
        return(character())
    }
    cols <- intersect(c("export_path", "path", "output_path"), names(rows))
    if (!length(cols)) {
        return(character())
    }
    resolved <- rep.int(NA_character_, nrow(rows))
    for (col in cols) {
        candidate <- as.character(rows[[col]])
        take <- (is.na(resolved) | !nzchar(resolved)) &
            !is.na(candidate) &
            nzchar(candidate)
        if (any(take)) {
            resolved[take] <- candidate[take]
        }
    }
    resolved[!is.na(resolved) & nzchar(resolved)]
}
# }}}

# vim: fdm=marker :
