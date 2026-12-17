#' @include backend-registry.R weather-recipe.R
NULL

# EPW morphing recipe contracts
EPW_MORPH_VARIABLE_LEVELS <- list(
    minimal = c("tas", "hurs"),
    recommended = c(
        "tas",
        "hurs",
        "psl",
        "rlds",
        "rsds",
        "sfcWind",
        "clt",
        "pr"
    ),
    extended = c(
        "tas",
        "tasmax",
        "tasmin",
        "hurs",
        "hursmax",
        "hursmin",
        "psl",
        "rlds",
        "rsds",
        "sfcWind",
        "clt",
        "pr",
        "snd"
    )
)

# Resolve canonical and optional source variables for internal recipe and
# backend execution contracts.
#' @noRd
# epw_morph_variables {{{
epw_morph_variables <- function(
    level = c("recommended", "minimal", "extended"),
    include_optional = FALSE
) {
    checkmate::assert_flag(include_optional)
    if (inherits(level, "epw_morph_recipe")) {
        rules <- morpher__recipe_rules(level)
        required <- morpher__rules_required_variables(rules[
            required == TRUE & !derived
        ])
        if (!isTRUE(include_optional)) {
            return(required)
        }
        optional <- weather_method__backend_hooks(
            level$backend
        )$filter_optional_variables(
            morpher__rules_optional_variables(rules),
            level$options
        )
        return(unique(c(required, optional)))
    }
    if (inherits(level, "EpwMorphBackend")) {
        required <- level$required_variables()
        if (!isTRUE(include_optional)) {
            return(required)
        }
        optional <- morpher__rules_optional_variables(level$rules())
        return(unique(c(required, optional)))
    }
    if (
        is.character(level) &&
            length(level) == 1L &&
            !level %in% names(EPW_MORPH_VARIABLE_LEVELS)
    ) {
        if (tolower(level) %in% names(weather_method__catalog())) {
            return(epw_morph_variables(
                epw_morph_recipe(level),
                include_optional = include_optional
            ))
        }
        return(epw_morph_variables(
            epw_morph_backend(level),
            include_optional = include_optional
        ))
    }
    level <- match.arg(level)
    variables <- EPW_MORPH_VARIABLE_LEVELS[[level]]
    if (isTRUE(include_optional) && !identical(level, "extended")) {
        variables <- unique(c(
            variables,
            setdiff(EPW_MORPH_VARIABLE_LEVELS$extended, variables)
        ))
    }
    variables
}
# }}}

# Describe canonical morph variables separately from the source-variable
# alternatives that can produce them. Keeping this at the recipe boundary lets
# the resolver and extraction workflow share one capability contract without
# teaching the morphing engine about ESGF catalog details.
# morpher__variable_requirements {{{
morpher__variable_requirements <- function(recipe) {
    canonical <- epw_morph_variables(recipe)
    if (!inherits(recipe, "epw_morph_recipe")) {
        return(stats::setNames(
            lapply(canonical, function(variable) list(variable)),
            canonical
        ))
    }
    weather_method__backend_hooks(
        recipe$backend
    )$resolve_variable_requirements(
        canonical = canonical,
        profile = recipe$profile,
        methods = recipe$methods,
        options = recipe$options
    )
}
# }}}

# Expand recipe capabilities to the exact ESGF variables worth querying and
# extracting. This is deliberately internal: users still reason about the
# canonical variables returned by epw_morph_variables().
# morpher__input_variables {{{
morpher__input_variables <- function(recipe) {
    requirements <- morpher__variable_requirements(recipe)
    required_inputs <- unique(unlist(
        requirements,
        recursive = TRUE,
        use.names = FALSE
    ))
    optional <- epw_morph_variables(recipe, include_optional = TRUE)
    if (!inherits(recipe, "epw_morph_recipe")) {
        return(unique(c(required_inputs, optional)))
    }
    weather_method__backend_hooks(recipe$backend)$resolve_input_variables(
        required_inputs = required_inputs,
        optional = optional,
        methods = recipe$methods,
        options = recipe$options
    )
}
# }}}

# Test whether one set of available variables satisfies a canonical morphing
# requirement, preserving the declared alternative order for direct-data
# preference and deterministic diagnostics.
# morpher__requirement_match {{{
morpher__requirement_match <- function(available, alternatives) {
    available <- unique(as.character(available))
    for (alternative in alternatives) {
        alternative <- as.character(alternative)
        if (all(alternative %in% available)) {
            return(alternative)
        }
    }
    character()
}
# }}}

# Build one internal executable recipe in a single pass from an already-resolved
# recipe specification or ad hoc backend identifier, delegating profile, option,
# method, and rule resolution to the unified method-descriptor module.
# morpher__build_recipe {{{
morpher__build_recipe <- function(
    name,
    backend = NULL,
    methods = NULL,
    profile = NULL,
    options = NULL,
    resolved = NULL,
    options_validated = FALSE
) {
    recipe_spec <- NULL
    recipe_version <- NULL
    policy <- NULL
    if (is.null(resolved)) {
        if (is.null(backend)) {
            backend <- name
        }
    } else {
        recipe_spec <- resolved$spec@name
        recipe_version <- resolved$spec@version
        policy <- resolved$policy
        if (is.null(backend)) {
            backend <- resolved$spec@backend
        } else if (!identical(tolower(backend), resolved$spec@backend)) {
            cli::cli_abort(
                "Registered recipe {.val {name}} uses backend {.val {resolved$spec@backend}}, not {.val {tolower(backend)}}."
            )
        }
        if (
            !is.null(profile) &&
                !identical(tolower(profile), resolved$profile)
        ) {
            cli::cli_abort(
                "Recipe policy {.val {policy}} requires backend profile {.val {resolved$profile}}."
            )
        }
        profile <- resolved$profile
    }

    backend <- tolower(backend)
    backend_spec <- epw_morph_backend(backend)
    hooks <- weather_method__backend_hooks(backend)
    profile <- weather_method__resolve_profile(backend, profile, hooks = hooks)
    methods <- hooks$resolve_profile_methods(backend_spec, profile, methods)
    if (!isTRUE(options_validated)) {
        options <- hooks$resolve_options(profile, options)
    }

    methods <- backend_spec$validate_methods(methods)
    rules <- morpher__apply_rule_methods(backend_spec$rules(), methods)
    rules <- hooks$resolve_rules(rules, methods, options)

    components <- if (!is.null(resolved)) {
        resolved$spec@components
    } else {
        pipeline <- backend_spec$component_pipeline()
        if (is.null(pipeline)) {
            NULL
        } else {
            pipeline__records(pipeline)
        }
    }

    structure(
        list(
            name = name,
            backend = backend,
            profile = profile,
            options = options,
            methods = methods,
            rules = rules,
            recipe_spec = recipe_spec,
            recipe_version = recipe_version,
            policy = policy,
            components = components
        ),
        class = "epw_morph_recipe"
    )
}
# }}}

# Construct the internal executable recipe selected by a public transform.
#' @noRd
# epw_morph_recipe {{{
epw_morph_recipe <- function(
    name = "original_morphing",
    backend = NULL,
    methods = NULL,
    profile = NULL,
    options = NULL,
    policy = NULL,
    version = NULL,
    spec = NULL
) {
    checkmate::assert_string(name, min.chars = 1L)
    checkmate::assert_string(backend, min.chars = 1L, null.ok = TRUE)
    checkmate::assert_string(policy, min.chars = 1L, null.ok = TRUE)
    checkmate::assert_count(version, positive = TRUE, null.ok = TRUE)
    checkmate::assert_string(spec, min.chars = 1L, null.ok = TRUE)
    name <- tolower(name)
    if (!is.null(policy)) {
        policy <- tolower(policy)
    }

    # Registered complete recipes resolve stable backend/profile identifiers
    # from the selected scientific policy. Ad hoc backend recipes retain the
    # historical name-to-backend default.
    spec_name <- if (is.null(spec)) name else tolower(spec)
    resolved <- recipe__resolve(
        spec_name,
        policy = policy,
        version = version
    )
    if (!is.null(spec) && is.null(resolved)) {
        cli::cli_abort(
            "Unknown registered future-weather recipe specification: {.val {spec_name}}."
        )
    }
    if (is.null(resolved)) {
        if (!is.null(policy)) {
            cli::cli_abort(
                "Execution {.arg policy} is available only for a registered future-weather recipe."
            )
        }
        if (!is.null(version)) {
            cli::cli_abort(
                "Recipe definition {.arg version} is available only for a registered future-weather recipe."
            )
        }
    }

    morpher__build_recipe(
        name = name,
        backend = backend,
        methods = methods,
        profile = profile,
        options = options,
        resolved = resolved
    )
}
# }}}

#' EPW morphing periods
#'
#' @param ... Named integer year vectors.
#'
#' @return A data.table with columns `period` and `year`.
#' @keywords internal
# epw_morph_periods {{{
epw_morph_periods <- function(...) {
    periods <- list(...)
    if (!length(periods)) {
        cli::cli_abort("At least one named period must be supplied.")
    }
    nms <- names(periods)
    if (is.null(nms) || any(!nzchar(nms))) {
        cli::cli_abort("All EPW morphing periods must be named.")
    }

    rows <- lapply(seq_along(periods), function(i) {
        years <- periods[[i]]
        checkmate::assert_integerish(
            years,
            lower = 1900,
            any.missing = FALSE,
            min.len = 1L,
            unique = TRUE
        )
        data.table::data.table(
            period = nms[[i]],
            year = as.integer(sort(years))
        )
    })
    data.table::rbindlist(rows)
}
# }}}

# morpher__recipe_rules {{{
morpher__recipe_rules <- function(recipe) {
    if (!inherits(recipe, "epw_morph_recipe")) {
        cli::cli_abort("`recipe` must be created by {.fn epw_morph_recipe}.")
    }
    data.table::as.data.table(recipe$rules)
}
# }}}

# Return the source-timestep padding required around extraction windows when a
# method or preprocessing component reconstructs bounded sub-daily values to
# hourly data.
# morpher__recipe_time_padding_seconds {{{
morpher__recipe_time_padding_seconds <- function(recipe) {
    if (!inherits(recipe, "epw_morph_recipe")) {
        cli::cli_abort("`recipe` must be created by {.fn epw_morph_recipe}.")
    }
    preprocess <- recipe$components$preprocess
    needs_padding <- isTRUE(weather_method__capability(
        recipe,
        "subdaily_time_padding"
    )) ||
        (is.character(preprocess) &&
            length(preprocess) == 1L &&
            preprocess %in%
                c(
                    "hourly_weather_interpolation",
                    "hourly_kernel_qdm_input_preparation"
                ))
    frequency <- morpher__recipe_required_frequency(recipe)
    source_frequencies <- intersect(
        unique(unname(frequency)),
        names(TEMPORAL_SOURCE_STEPS)
    )
    if (!needs_padding || !length(source_frequencies)) {
        return(0)
    }
    max(as.numeric(TEMPORAL_SOURCE_STEPS[source_frequencies])) +
        abs(shift_stage__coalesce(recipe$options$model_utc_offset_hours, 0)) *
            3600
}
# }}}

# Resolve the stable complete-recipe definition recorded with a configured
# recipe. Ad hoc backend recipes deliberately return NULL.
# morpher__recipe_spec {{{
morpher__recipe_spec <- function(recipe) {
    if (!inherits(recipe, "epw_morph_recipe")) {
        cli::cli_abort("`recipe` must be created by {.fn epw_morph_recipe}.")
    }
    if (is.null(recipe$recipe_spec)) {
        return(NULL)
    }
    spec <- recipe__get(
        recipe$recipe_spec,
        version = recipe$recipe_version
    )
    weather_method__backend_hooks(spec@backend)$resolve_recipe_spec(
        spec,
        recipe$options
    )
}
# }}}

# Report whether one semantic input role is required (or optionally accepted)
# by a configured recipe, delegating registered-recipe checks to the shared
# transform role contract.
# morpher__recipe_has_role {{{
morpher__recipe_has_role <- function(recipe, role, include_optional = FALSE) {
    if (!inherits(recipe, "epw_morph_recipe")) {
        cli::cli_abort("`recipe` must be created by {.fn epw_morph_recipe}.")
    }
    checkmate::assert_choice(role, WEATHER_INPUT_ROLES)
    spec <- morpher__recipe_spec(recipe)
    if (!is.null(spec)) {
        if (isTRUE(include_optional)) {
            return(transform__accepts_input(spec, role))
        }
        return(transform__requires_input(spec, role))
    }
    flag <- if (isTRUE(include_optional)) {
        "accepts_reference"
    } else {
        "requires_reference"
    }
    identical(role, "model_historical") &&
        isTRUE(epw_morph_backend(recipe$backend)[[flag]])
}
# }}}

# morpher__recipe_requires_reference {{{
morpher__recipe_requires_reference <- function(recipe) {
    morpher__recipe_has_role(recipe, "model_historical", FALSE)
}
# }}}

# morpher__recipe_accepts_reference {{{
morpher__recipe_accepts_reference <- function(recipe) {
    morpher__recipe_has_role(recipe, "model_historical", TRUE)
}
# }}}

# morpher__recipe_requires_observed_reference {{{
morpher__recipe_requires_observed_reference <- function(recipe) {
    morpher__recipe_has_role(recipe, "observed_reference", FALSE)
}
# }}}

# morpher__recipe_accepts_observed_reference {{{
morpher__recipe_accepts_observed_reference <- function(recipe) {
    morpher__recipe_has_role(recipe, "observed_reference", TRUE)
}
# }}}

# Enforce the single-frequency contract when no variable-specific mapping exists.
# morpher__select_frequency {{{
morpher__select_frequency <- function(variable_frequencies, choices) {
    if (length(variable_frequencies)) {
        return(variable_frequencies)
    }
    if (length(choices) > 1L) {
        cli::cli_abort(
            "The current shift workflow requires one CMIP frequency; recipe choices are {.val {choices}}."
        )
    }
    choices
}
# }}}

# Return the scalar or variable-specific CMIP frequency contract directly from
# one WeatherRecipeSpec without constructing an executable recipe.
# morpher__recipe_spec_frequency {{{
morpher__recipe_spec_frequency <- function(recipe_spec) {
    requirements <- c(recipe_spec@required_inputs, recipe_spec@optional_inputs)
    roles <- intersect(
        c("model_historical", "model_future"),
        names(requirements)
    )
    variable_frequencies <- weather__combine_variable_frequencies(
        lapply(roles, function(role) requirements[[role]]@variable_frequencies),
        sprintf("Recipe %s", recipe_spec@name)
    )
    if (length(variable_frequencies)) {
        return(variable_frequencies)
    }
    freq_lists <- Filter(
        length,
        lapply(roles, function(role) requirements[[role]]@frequencies)
    )
    choices <- if (length(freq_lists)) Reduce(intersect, freq_lists) else NULL
    if (length(freq_lists) && !length(choices)) {
        cli::cli_abort(
            "Recipe {.val {recipe_spec@name}} declares incompatible climate frequencies."
        )
    }
    morpher__select_frequency(list(), choices)
}
# }}}

# Return the component-declared scalar or variable-specific CMIP frequency
# contract without duplicating it on the backend or staged workflow.
# morpher__recipe_required_frequency {{{
morpher__recipe_required_frequency <- function(recipe) {
    if (!inherits(recipe, "epw_morph_recipe")) {
        cli::cli_abort("`recipe` must be created by {.fn epw_morph_recipe}.")
    }
    recipe_spec <- morpher__recipe_spec(recipe)
    if (!is.null(recipe_spec)) {
        return(morpher__recipe_spec_frequency(recipe_spec))
    }
    spec <- pipeline__from_records(recipe$components)
    if (is.null(spec)) {
        return(NULL)
    }
    morpher__select_frequency(
        pipeline__variable_frequencies(spec),
        pipeline__frequency_choices(spec)
    )
}
# }}}

# Select requested native years and, for hourly reconstruction, retain at most
# two adjacent days already present in the extraction. UTC/local conversion and
# three-hour point interpolation need these edge samples. They remain support
# rows and are removed by the component's complete-year selection, never added
# to monthly summaries or manufactured when the extraction lacks them.
# morpher__period_climate {{{
morpher__period_climate <- function(
    climate,
    period_years,
    retain_padding = FALSE
) {
    if (!isTRUE(retain_padding)) {
        period_cols <- collapse::ss(
            data.table::as.data.table(period_years),
            j = c("period", "year"),
            check = FALSE
        )
        return(collapse::join(
            period_cols,
            climate,
            on = "year",
            how = "inner",
            multiple = TRUE,
            verbose = 0L
        ))
    }
    pieces <- lapply(unique(period_years$period), function(period_name) {
        years <- period_years$year[period_years$period == period_name]
        selected <- climate$year %in% years
        padding <- (climate$year %in%
            (years - 1L) &
            climate$cf_day_of_year >= climate$cf_year_days - 1L) |
            (climate$year %in% (years + 1L) & climate$cf_day_of_year <= 2L)
        rows <- data.table::copy(climate[selected | padding])
        data.table::set(rows, j = "period", value = period_name)
        rows
    })
    data.table::rbindlist(pieces, use.names = TRUE)
}
# }}}

# Resolve the raw source contract separately from canonical output variables.
# Workflows that derive model humidity and wind during input preparation check
# raw model variables while keeping canonical variables for observed references.
# morpher__preflight_variables {{{
morpher__preflight_variables <- function(recipe, input_role) {
    if (
        isTRUE(weather_method__capability(
            recipe,
            "preflight_raw_model_variables"
        )) &&
            input_role != "observed_reference"
    ) {
        return(unique(unlist(
            morpher__variable_requirements(recipe),
            recursive = TRUE,
            use.names = FALSE
        )))
    }
    epw_morph_variables(recipe)
}
# }}}

# Resolve effective required preflight variables against the actual variables
# present in an extraction or climate summary so backends that declare
# OR-alternatives without pre-morph HURS derivation (such as daily full-variable
# morphing and Sobie-Curry accepting huss/hurs and ps/psl) validate the
# satisfied alternative rather than rejecting valid datasets on an unselected
# canonical alias, while still flagging incomplete coupled alternatives (such as
# huss paired with psl without ps).
# morpher__resolve_preflight_variables {{{
morpher__resolve_preflight_variables <- function(
    recipe,
    present_variables,
    input_role = "model_future"
) {
    base_vars <- morpher__preflight_variables(recipe, input_role)
    if (
        !inherits(recipe, "epw_morph_recipe") ||
            identical(input_role, "observed_reference") ||
            isTRUE(weather_method__capability(
                recipe,
                "preflight_raw_model_variables"
            )) ||
            isTRUE(weather_method__capability(recipe, "pre_morph_hurs"))
    ) {
        return(base_vars)
    }
    requirements <- morpher__variable_requirements(recipe)
    if (!length(requirements) || !any(lengths(requirements) > 1L)) {
        return(base_vars)
    }
    present <- collapse::funique(as.character(present_variables))
    resolved <- character()
    for (canonical in names(requirements)) {
        alternatives <- requirements[[canonical]]
        matched <- morpher__requirement_match(present, alternatives)
        if (length(matched)) {
            resolved <- c(resolved, matched)
        } else {
            preferred <- if (length(alternatives)) {
                as.character(alternatives[[1L]])
            } else {
                canonical
            }
            resolved <- c(resolved, preferred)
        }
    }
    collapse::funique(resolved)
}
# }}}

# Build a structural diagnostic when extracted or summarized climate data do
# not match a backend's scalar or variable-specific CMIP frequency contract.
# morpher__frequency_diagnostic {{{
morpher__frequency_diagnostic <- function(
    recipe,
    frequency,
    variable_id = NULL,
    stage,
    plan_id = NA_character_,
    summary_id = NA_character_,
    input_role = "model_future"
) {
    required <- morpher__recipe_required_frequency(recipe)
    if (identical(input_role, "observed_reference")) {
        spec <- morpher__recipe_spec(recipe)
        if (!is.null(spec)) {
            contracts <- transform__input_contracts(spec, recipe)
            required <- transform__source_frequencies(
                contracts$required_inputs
            )[[input_role]]
        }
    }
    if (is.null(required)) {
        return(morpher__empty_diagnostics())
    }
    frequency <- as.character(frequency)
    if (!is.null(names(required))) {
        variable_id <- as.character(variable_id)
        if (length(variable_id) != length(frequency)) {
            actual <- list()
        } else {
            keep <- !is.na(variable_id) &
                nzchar(variable_id) &
                !is.na(frequency) &
                nzchar(frequency)
            actual <- split(frequency[keep], variable_id[keep])
            actual <- lapply(actual, unique)
        }
        checked <- intersect(names(required), names(actual))
        # Additional materialized variables are validated by their owning
        # components; this diagnostic checks only the recipe-declared mapping.
        matches <- length(checked) > 0L &&
            all(vapply(
                checked,
                function(variable) {
                    identical(actual[[variable]], unname(required[[variable]]))
                },
                logical(1L)
            ))
    } else {
        actual <- unique(tolower(frequency))
        actual <- actual[!is.na(actual) & nzchar(actual)]
        matches <- identical(actual, required)
    }
    if (isTRUE(matches)) {
        return(morpher__empty_diagnostics())
    }
    shown <- if (length(frequency)) {
        paste(unique(frequency), collapse = ", ")
    } else {
        "<missing>"
    }
    required_label <- if (is.null(names(required))) {
        paste(required, collapse = ", ")
    } else {
        paste(paste(names(required), required, sep = "="), collapse = ", ")
    }
    morpher__diagnostic(
        stage = stage,
        severity = "error",
        code = "unsupported_climate_frequency",
        message = sprintf(
            "Backend %s requires %s frequencies %s; found %s.",
            recipe$backend,
            input_role,
            required_label,
            shown
        ),
        plan_id = plan_id,
        summary_id = summary_id,
        action = paste(
            "Extract climate data with the recipe's variable-specific",
            "frequency contract before morphing."
        )
    )
}
# }}}

# vim: fdm=marker :
