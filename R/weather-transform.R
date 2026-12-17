#' @include weather-recipe.R epw-morph-recipe.R source-reanalysis.R
NULL

# Public transform scales describe where the climate signal is calculated,
# independently of source and delivered weather frequencies.
WEATHER_TRANSFORM_SCALES <- c("monthly", "daily", "hourly")

# Evidence labels form part of the public transformation catalog and persisted
# provenance, so additions must use one documented scientific-status category.
WEATHER_TRANSFORM_EVIDENCE <- c(
    "published",
    "package_method",
    "adapted_publication",
    "reconstructed_publication",
    "experimental"
)

# WeatherTransformSpec is the reusable public method boundary. It deliberately
# contains no site, climate, reference period, model identity, or output path.
# WeatherTransformSpec {{{
WeatherTransformSpec <- S7::new_class(
    "WeatherTransformSpec",
    properties = list(
        scale = S7::new_property(S7::class_character),
        method = S7::new_property(S7::class_character),
        label = S7::new_property(S7::class_character),
        recipe = S7::new_property(S7::class_character),
        recipe_version = S7::new_property(S7::class_integer),
        reconstruction = S7::new_property(S7::class_character),
        reconstruction_label = S7::new_property(S7::class_character),
        options = S7::new_property(S7::class_list, default = list()),
        required_inputs = S7::new_property(S7::class_list),
        optional_inputs = S7::new_property(
            S7::class_list,
            default = list()
        ),
        source_frequencies = S7::new_property(S7::class_list),
        optional_source_frequencies = S7::new_property(
            S7::class_list,
            default = list()
        ),
        optional_variables = S7::new_property(
            S7::class_list,
            default = list()
        ),
        optional_variable_frequencies = S7::new_property(
            S7::class_list,
            default = list()
        ),
        statistical_grouping = S7::new_property(S7::class_character),
        output_frequency = S7::new_property(S7::class_character),
        output_type = S7::new_property(S7::class_character),
        min_period_years = S7::new_property(S7::class_integer, default = 1L),
        stochastic = S7::new_property(S7::class_logical),
        stochastic_variables = S7::new_property(
            S7::class_character,
            default = character()
        ),
        evidence = S7::new_property(S7::class_character),
        references = S7::new_property(
            S7::class_character,
            default = character()
        ),
        status = S7::new_property(S7::class_character)
    ),
    # validator {{{
    validator = function(self) {
        if (
            length(self@scale) != 1L ||
                is.na(self@scale) ||
                !self@scale %in% WEATHER_TRANSFORM_SCALES
        ) {
            return("`scale` must be `monthly`, `daily`, or `hourly`.")
        }
        for (property in c(
            "method",
            "label",
            "recipe",
            "reconstruction",
            "reconstruction_label",
            "statistical_grouping",
            "output_frequency",
            "output_type",
            "evidence",
            "status"
        )) {
            value <- S7::prop(self, property)
            if (!checkmate::test_string(value, min.chars = 1L)) {
                return(sprintf("`%s` must be one non-empty string.", property))
            }
        }
        if (
            length(self@recipe_version) != 1L ||
                is.na(self@recipe_version) ||
                self@recipe_version < 1L
        ) {
            return("`recipe_version` must be one positive integer.")
        }
        if (!self@evidence %in% WEATHER_TRANSFORM_EVIDENCE) {
            return("`evidence` must use one supported evidence category.")
        }
        if (!self@status %in% WEATHER_RECIPE_STATUSES) {
            return("`status` must use one supported recipe status.")
        }
        err <- weather__check_unique_strings(
            self@references,
            "references",
            non_empty = TRUE,
            item = "scientific references"
        )
        if (!is.null(err)) {
            return(err)
        }
        err <- weather__check_named_list(
            self@options,
            "options",
            message = "`options` must be uniquely named scientific settings."
        )
        if (!is.null(err)) {
            return(err)
        }
        err <- weather__check_role_requirements(
            self@required_inputs,
            self@optional_inputs,
            require_required = TRUE
        )
        if (!is.null(err)) {
            return(err)
        }
        for (property in c(
            "source_frequencies",
            "optional_source_frequencies",
            "optional_variables",
            "optional_variable_frequencies"
        )) {
            err <- weather__check_named_list(
                S7::prop(self, property),
                property,
                message = sprintf(
                    "`%s` must be uniquely named by input role.",
                    property
                )
            )
            if (!is.null(err)) {
                return(err)
            }
        }
        required_frequency_roles <- setdiff(
            names(self@required_inputs),
            "weather_template"
        )
        optional_frequency_roles <- setdiff(
            names(self@optional_inputs),
            "weather_template"
        )
        if (
            !setequal(
                names(self@source_frequencies),
                required_frequency_roles
            )
        ) {
            return(
                "`source_frequencies` must match required climate input roles."
            )
        }
        if (
            !setequal(
                names(self@optional_source_frequencies),
                optional_frequency_roles
            )
        ) {
            return(
                "`optional_source_frequencies` must match optional climate input roles."
            )
        }
        known_roles <- union(
            required_frequency_roles,
            optional_frequency_roles
        )
        if (
            length(setdiff(names(self@optional_variables), known_roles)) ||
                !setequal(
                    names(self@optional_variable_frequencies),
                    names(self@optional_variables)
                )
        ) {
            return(
                "Optional variable metadata must use declared climate input roles."
            )
        }
        for (role in names(self@optional_variables)) {
            variables <- self@optional_variables[[role]]
            if (
                !is.null(weather__check_unique_strings(
                    variables,
                    "optional_variables",
                    non_empty = TRUE
                ))
            ) {
                return(
                    "Optional source variables must be unique, non-empty variable IDs."
                )
            }
            frequencies <- self@optional_variable_frequencies[[role]]
            if (
                is.null(names(frequencies)) ||
                    !setequal(names(frequencies), variables)
            ) {
                return(
                    "Every optional source variable must declare its frequency."
                )
            }
        }
        for (property in c(
            "source_frequencies",
            "optional_source_frequencies",
            "optional_variable_frequencies"
        )) {
            contract <- S7::prop(self, property)
            for (role in names(contract)) {
                frequencies <- unlist(contract[[role]], use.names = FALSE)
                if (
                    !is.character(frequencies) ||
                        !length(frequencies) ||
                        anyNA(frequencies) ||
                        any(!nzchar(frequencies))
                ) {
                    return(sprintf(
                        "`%s` must contain non-empty source frequencies.",
                        property
                    ))
                }
            }
        }
        if (!checkmate::test_flag(self@stochastic)) {
            return("`stochastic` must be one non-missing logical value.")
        }
        err <- weather__check_unique_strings(
            self@stochastic_variables,
            "stochastic_variables",
            item = "variable IDs"
        )
        if (!is.null(err)) {
            return(err)
        }
        if (
            !identical(
                self@stochastic,
                length(self@stochastic_variables) > 0L
            )
        ) {
            return(paste(
                "`stochastic` must agree with whether",
                "`stochastic_variables` is non-empty."
            ))
        }
        NULL
    }
    # }}}
)
# }}}

# Resolve one public scale/method/reconstruction tuple and reject fixed-method
# reconstruction arguments before constructing any internal recipe.
# transform__record {{{
transform__record <- function(scale, method, reconstruction = NULL) {
    checkmate::assert_choice(scale, WEATHER_TRANSFORM_SCALES)
    checkmate::assert_string(method, min.chars = 1L)
    checkmate::assert_string(
        reconstruction,
        min.chars = 1L,
        null.ok = TRUE
    )
    method <- tolower(method)
    registry <- weather_method__transform_records()
    records <- Filter(
        function(record) {
            identical(record$scale, scale) &&
                identical(record$method, method)
        },
        registry
    )
    if (!length(records)) {
        available <- unique(vapply(
            Filter(
                function(record) identical(record$scale, scale),
                registry
            ),
            `[[`,
            character(1L),
            "method"
        ))
        cli::cli_abort(c(
            "Unknown {scale} weather transformation {.val {method}}.",
            "i" = "Available methods: {.val {available}}."
        ))
    }
    record <- records[[1L]]
    choices <- record$reconstructions
    if (length(choices) == 1L && !is.null(reconstruction)) {
        cli::cli_abort(c(
            "Weather transformation {.val {method}} has a fixed hourly reconstruction.",
            "i" = "Omit {.arg reconstruction}; it uses {record$reconstruction_labels[[choices]]}."
        ))
    }
    if (is.null(reconstruction)) {
        reconstruction <- record$default_reconstruction
    } else {
        reconstruction <- tolower(reconstruction)
        checkmate::assert_choice(reconstruction, choices)
    }
    recipe <- record$recipe
    if (length(recipe) > 1L) {
        recipe <- unname(recipe[[reconstruction]])
    }
    record$recipe <- recipe
    record$reconstruction <- reconstruction
    record$reconstruction_label <- unname(
        record$reconstruction_labels[[reconstruction]]
    )
    record
}
# }}}

# Expand canonical variable alternatives into complete source-variable sets.
# Each returned vector is one valid AND-set and the list retains OR semantics.
# transform__variable_sets {{{
transform__variable_sets <- function(requirements) {
    variable_sets <- list(character())
    for (alternatives in unname(requirements)) {
        variable_sets <- unlist(
            lapply(variable_sets, function(current) {
                lapply(alternatives, function(alternative) {
                    unique(c(current, as.character(alternative)))
                })
            }),
            recursive = FALSE
        )
    }
    unname(variable_sets)
}
# }}}

# Apply option-dependent model variable sets when the backend descriptor
# declares dynamic input contracts; fixed-contract methods pass through intact.
# transform__input_contracts_from_requirements {{{
transform__input_contracts_from_requirements <- function(
    recipe_spec,
    backend,
    requirements,
    hooks = weather_method__backend_hooks(backend)
) {
    contracts <- list(
        required_inputs = recipe_spec@required_inputs,
        optional_inputs = recipe_spec@optional_inputs
    )
    if (!isTRUE(hooks$capabilities$dynamic_input_contracts)) {
        return(contracts)
    }
    variable_sets <- component__variable_sets(
        transform__variable_sets(requirements)
    )
    model_roles <- c("model_historical", "model_future")
    for (slot in names(contracts)) {
        for (role in intersect(model_roles, names(contracts[[slot]]))) {
            contracts[[slot]][[role]]@variable_sets <- variable_sets
        }
    }
    contracts
}
# }}}

# Resolve option-dependent input contracts from a configured executable recipe.
# transform__input_contracts {{{
transform__input_contracts <- function(recipe_spec, recipe) {
    if (
        !isTRUE(weather_method__capability(recipe, "dynamic_input_contracts"))
    ) {
        return(list(
            required_inputs = recipe_spec@required_inputs,
            optional_inputs = recipe_spec@optional_inputs
        ))
    }
    transform__input_contracts_from_requirements(
        recipe_spec = recipe_spec,
        backend = recipe$backend,
        requirements = morpher__variable_requirements(recipe)
    )
}
# }}}

# Return the source-frequency contract by semantic role without collapsing
# mixed-frequency variables into an ambiguous scalar.
# transform__source_frequencies {{{
transform__source_frequencies <- function(requirements) {
    requirements <- requirements[
        setdiff(names(requirements), "weather_template")
    ]
    lapply(requirements, function(requirement) {
        if (length(requirement@variable_frequencies)) {
            required_variables <- unique(unlist(
                requirement@variable_sets,
                use.names = FALSE
            ))
            selected <- intersect(
                names(requirement@variable_frequencies),
                required_variables
            )
            if (length(selected)) {
                return(requirement@variable_frequencies[selected])
            }
        }
        requirement@frequencies
    })
}
# }}}

# Surface model variables queried opportunistically by a method even though
# no method contract requires them for a successful transformation.
# transform__optional_variables_from_all {{{
transform__optional_variables_from_all <- function(all_variables, inputs) {
    model_roles <- intersect(
        c("model_historical", "model_future"),
        c(names(inputs$required_inputs), names(inputs$optional_inputs))
    )
    values <- lapply(model_roles, function(role) {
        requirement <- shift_stage__coalesce(
            inputs$required_inputs[[role]],
            inputs$optional_inputs[[role]]
        )
        required <- unique(unlist(
            requirement@variable_sets,
            use.names = FALSE
        ))
        setdiff(all_variables, required)
    })
    values <- stats::setNames(values, model_roles)
    Filter(length, values)
}
# }}}

# Resolve the source frequency of every optional model variable from the
# role-specific mapping first and the recipe-wide frequency contract second.
# transform__optional_variable_frequencies_from_freq {{{
transform__optional_variable_frequencies_from_freq <- function(
    recipe_frequencies,
    inputs,
    optional_variables
) {
    if (!length(optional_variables)) {
        return(list())
    }
    values <- lapply(names(optional_variables), function(role) {
        requirement <- shift_stage__coalesce(
            inputs$required_inputs[[role]],
            inputs$optional_inputs[[role]]
        )
        variables <- optional_variables[[role]]
        values <- lapply(variables, function(variable) {
            mapped <- requirement@variable_frequencies[[variable]]
            if (!is.null(mapped)) {
                return(mapped)
            }
            if (
                !is.null(names(recipe_frequencies)) &&
                    variable %in% names(recipe_frequencies)
            ) {
                return(unname(recipe_frequencies[[variable]]))
            }
            as.character(recipe_frequencies)
        })
        stats::setNames(values, variables)
    })
    stats::setNames(values, names(optional_variables))
}
# }}}

# Construct one immutable WeatherTransformSpec directly from a resolved method
# record, recipe specification, profile, and validated option envelope without
# round-tripping through epw_morph_recipe().
# transform__build_spec {{{
transform__build_spec <- function(
    record,
    recipe_spec,
    profile,
    options,
    methods = NULL,
    rules = NULL,
    spec_resolved = FALSE
) {
    hooks <- weather_method__backend_hooks(recipe_spec@backend)
    effective_spec <- if (isTRUE(spec_resolved)) {
        recipe_spec
    } else {
        hooks$resolve_recipe_spec(recipe_spec, options)
    }
    backend <- effective_spec@backend
    backend_spec <- epw_morph_backend(backend)
    if (is.null(methods)) {
        methods <- hooks$resolve_profile_methods(
            backend_spec,
            profile,
            NULL
        )
        if (is.null(methods)) {
            methods <- backend_spec$methods()
        }
    }
    if (is.null(rules)) {
        rules <- hooks$resolve_rules(
            backend_spec$rules(),
            methods,
            options
        )
    }
    canonical <- morpher__rules_required_variables(rules[
        which(
            !is.na(rules[["required"]]) &
                rules[["required"]] &
                !rules[["derived"]]
        )
    ])
    requirements <- hooks$resolve_variable_requirements(
        canonical = canonical,
        profile = profile,
        methods = methods,
        options = options
    )
    inputs <- transform__input_contracts_from_requirements(
        recipe_spec = effective_spec,
        backend = backend,
        requirements = requirements,
        hooks = hooks
    )
    required_inputs_flat <- unique(unlist(
        requirements,
        recursive = TRUE,
        use.names = FALSE
    ))
    filtered_optional <- hooks$filter_optional_variables(
        morpher__rules_optional_variables(rules),
        options
    )
    all_variables <- hooks$resolve_input_variables(
        required_inputs = required_inputs_flat,
        optional = unique(c(canonical, filtered_optional)),
        methods = methods,
        options = options
    )
    optional_variables <- transform__optional_variables_from_all(
        all_variables,
        inputs
    )
    recipe_frequencies <- morpher__recipe_spec_frequency(effective_spec)
    signal <- if (!is.null(effective_spec@signal_component)) {
        component__get("signal", effective_spec@signal_component)
    } else {
        NULL
    }
    stochastic_variables <- if (isTRUE(effective_spec@stochastic)) {
        candidates <- if (!is.null(signal)) {
            names(signal@metadata$signal_profiles)
        } else {
            canonical
        }
        intersect(candidates, canonical)
    } else {
        character()
    }
    source_references <- effective_spec@source$references
    if (!length(source_references) && !is.null(signal)) {
        source_references <- unique(c(
            signal@metadata$references,
            unlist(
                lapply(signal@metadata$signal_profiles, `[[`, "references"),
                use.names = FALSE
            )
        ))
    }
    WeatherTransformSpec(
        scale = record$scale,
        method = record$method,
        label = effective_spec@label,
        recipe = effective_spec@name,
        recipe_version = effective_spec@version,
        reconstruction = record$reconstruction,
        reconstruction_label = record$reconstruction_label,
        options = options,
        required_inputs = inputs$required_inputs,
        optional_inputs = inputs$optional_inputs,
        source_frequencies = transform__source_frequencies(
            inputs$required_inputs
        ),
        optional_source_frequencies = transform__source_frequencies(
            inputs$optional_inputs
        ),
        optional_variables = optional_variables,
        optional_variable_frequencies = transform__optional_variable_frequencies_from_freq(
            recipe_frequencies,
            inputs,
            optional_variables
        ),
        statistical_grouping = record$statistical_grouping,
        output_frequency = "hour",
        output_type = effective_spec@output_type,
        min_period_years = as.integer(effective_spec@min_period_years),
        stochastic = effective_spec@stochastic,
        stochastic_variables = stochastic_variables,
        evidence = effective_spec@source$type,
        references = source_references,
        status = effective_spec@status
    )
}
# }}}

# Build the public immutable object from one already validated canonical recipe
# so persisted-recipe restoration shares the exact same transform boundary.
# transform__from_recipe {{{
transform__from_recipe <- function(record, recipe) {
    recipe_spec <- morpher__recipe_spec(recipe)
    transform__build_spec(
        record = record,
        recipe_spec = recipe_spec,
        profile = recipe$profile,
        options = recipe$options,
        methods = recipe$methods,
        rules = morpher__recipe_rules(recipe),
        spec_resolved = TRUE
    )
}
# }}}

# Resolve an existing stored recipe to its unique public tuple. This supports
# store-backed output and retry operations without exposing recipe identifiers
# in current user-facing commands.
# transform__from_recipe_object {{{
transform__from_recipe_object <- function(recipe) {
    if (!inherits(recipe, "epw_morph_recipe")) {
        cli::cli_abort(
            "Cannot resolve a weather transform from an invalid recipe."
        )
    }
    recipe_spec <- morpher__recipe_spec(recipe)
    recipe_name <- if (is.null(recipe_spec)) {
        recipe$name
    } else {
        recipe_spec@name
    }
    for (record in weather_method__transform_records()) {
        recipe_names <- unname(record$recipe)
        index <- match(recipe_name, recipe_names)
        if (is.na(index)) {
            next
        }
        selected_reconstruction <- record$reconstructions[[index]]
        record$recipe <- recipe_name
        record$reconstruction <- selected_reconstruction
        record$reconstruction_label <- unname(
            record$reconstruction_labels[[selected_reconstruction]]
        )
        return(transform__from_recipe(record, recipe))
    }
    cli::cli_abort(c(
        "Stored recipe {.val {recipe_name}} does not resolve to one current weather transformation.",
        "i" = "Create a new run with a transform returned by a scale-specific constructor."
    ))
}
# }}}

# Construct one validated reusable transform directly from the unified method
# descriptor without building an intermediate executable recipe.
# transform__new {{{
transform__new <- function(
    scale,
    method,
    reconstruction = NULL,
    options = list()
) {
    record <- transform__record(scale, method, reconstruction)
    resolved <- recipe__resolve(record$recipe)
    recipe_options <- weather_method__backend_hooks(
        resolved$spec@backend
    )$resolve_public_options(
        resolved$spec,
        resolved$profile,
        options
    )
    transform__build_spec(
        record = record,
        recipe_spec = resolved$spec,
        profile = resolved$profile,
        options = recipe_options
    )
}
# }}}

# Build the internal executable recipe in one pass without exposing its
# backend, profile, policy, or component identifiers on the public surface.
# transform__recipe {{{
transform__recipe <- function(transform) {
    if (!S7::S7_inherits(transform, WeatherTransformSpec)) {
        cli::cli_abort(
            "{.arg transform} must be a {.cls WeatherTransformSpec}."
        )
    }
    resolved <- recipe__resolve(
        transform@recipe,
        version = transform@recipe_version
    )
    morpher__build_recipe(
        name = transform@recipe,
        options = transform@options,
        resolved = resolved
    )
}
# }}}

# Convert role contracts into data-only records that remain readable in a
# persisted plan and comparable after a JSON round trip.
# transform__input_contract_value {{{
transform__input_contract_value <- function(contract) {
    lapply(contract, component__input_requirement_record)
}
# }}}

# Record the scientific catalog identity needed to detect registry drift when
# a stored workflow is resumed in a later package session.
# transform__persistence_snapshot {{{
transform__persistence_snapshot <- function(transform) {
    recipe <- recipe__get(
        transform@recipe,
        version = transform@recipe_version
    )
    list(
        method_version = recipe@method_version,
        required_inputs = transform__input_contract_value(
            transform@required_inputs
        ),
        optional_inputs = transform__input_contract_value(
            transform@optional_inputs
        ),
        provenance = list(
            evidence = transform@evidence,
            references = transform@references,
            status = transform@status
        )
    )
}
# }}}

# Normalize alternative variable sets after jsonlite has simplified one-row
# arrays to vectors or equal-width alternatives to matrices.
# transform__variable_sets_from_value {{{
transform__variable_sets_from_value <- function(variable_sets) {
    if (!length(variable_sets)) {
        return(list())
    }
    if (is.matrix(variable_sets)) {
        return(lapply(seq_len(nrow(variable_sets)), function(index) {
            as.character(variable_sets[index, , drop = TRUE])
        }))
    }
    if (is.character(variable_sets)) {
        return(list(as.character(variable_sets)))
    }
    lapply(variable_sets, function(variable_set) {
        as.character(unlist(variable_set, use.names = FALSE))
    })
}
# }}}

# Normalize a persisted role contract without weakening any scientific field
# before comparing it with the current registry definition.
# transform__input_contract_from_value {{{
transform__input_contract_from_value <- function(contract) {
    if (!length(contract)) {
        return(list())
    }
    lapply(contract, function(requirement) {
        frequencies <- requirement$variable_frequencies
        if (is.atomic(frequencies) && length(frequencies)) {
            frequencies <- as.list(frequencies)
        }
        frequencies <- lapply(frequencies, function(value) {
            as.character(unlist(value, use.names = FALSE))
        })
        list(
            role = as.character(requirement$role),
            representations = as.character(unlist(
                requirement$representations,
                use.names = FALSE
            )),
            frequencies = as.character(unlist(
                requirement$frequencies,
                use.names = FALSE
            )),
            variable_frequencies = frequencies,
            calendars = as.character(unlist(
                requirement$calendars,
                use.names = FALSE
            )),
            variable_sets = transform__variable_sets_from_value(
                requirement$variable_sets
            )
        )
    })
}
# }}}

# Canonicalize the persisted scientific snapshot after JSON simplification so
# semantic equality does not depend on scalar-versus-one-element-list shapes.
# transform__snapshot_from_value {{{
transform__snapshot_from_value <- function(snapshot) {
    provenance <- snapshot$provenance
    list(
        method_version = as.integer(snapshot$method_version),
        required_inputs = transform__input_contract_from_value(
            snapshot$required_inputs
        ),
        optional_inputs = transform__input_contract_from_value(
            snapshot$optional_inputs
        ),
        provenance = list(
            evidence = as.character(provenance$evidence),
            references = as.character(unlist(
                provenance$references,
                use.names = FALSE
            )),
            status = as.character(provenance$status)
        )
    )
}
# }}}

# Encode a transform snapshot canonically so list simplification during JSON
# restoration cannot disguise a changed input or provenance contract.
# transform__snapshot_json {{{
transform__snapshot_json <- function(snapshot) {
    as.character(jsonlite::toJSON(
        transform__snapshot_from_value(snapshot),
        auto_unbox = TRUE,
        null = "null",
        na = "null",
        digits = NA
    ))
}
# }}}

# Encode non-finite numeric settings explicitly because workflow JSON maps
# infinities to null and would otherwise corrupt method bounds during resume.
# transform__options_to_spec {{{
transform__options_to_spec <- function(value) {
    if (S7::S7_inherits(value, ClimateAggregateSpec)) {
        return(climate_agg__to_spec(value))
    }
    if (is.list(value)) {
        return(lapply(value, transform__options_to_spec))
    }
    if (!is.numeric(value) || !any(!is.finite(value))) {
        return(value)
    }
    encoded <- as.list(value)
    encoded <- lapply(encoded, function(element) {
        if (is.infinite(element) && element > 0) {
            return("__epwshiftr_positive_infinity__")
        }
        if (is.infinite(element) && element < 0) {
            return("__epwshiftr_negative_infinity__")
        }
        element
    })
    unlist(encoded, use.names = FALSE)
}
# }}}

# Decode transform-specific non-finite sentinels before the canonical recipe
# validates and normalizes restored scientific settings.
# transform__options_from_spec {{{
transform__options_from_spec <- function(value) {
    if (is.list(value) && isTRUE(value[[".__epwshiftr_climate_aggregate__"]])) {
        return(climate_agg__from_spec(value))
    }
    if (is.list(value)) {
        return(lapply(value, transform__options_from_spec))
    }
    if (!is.character(value)) {
        return(value)
    }
    positive <- value == "__epwshiftr_positive_infinity__"
    negative <- value == "__epwshiftr_negative_infinity__"
    if (!any(positive | negative)) {
        return(value)
    }
    decoded <- suppressWarnings(as.numeric(value))
    decoded[positive] <- Inf
    decoded[negative] <- -Inf
    decoded
}
# }}}

# Convert internal resolved recipe options (where per-variable signal settings
# live under `signal_overrides`) back into the public constructor option shape
# accepted by `transform__new()` (e.g., during `shift_replay(..., mode = "upgrade")`).
# transform__options_to_public {{{
transform__options_to_public <- function(options) {
    if (is.null(options) || !is.list(options) || !length(options)) {
        return(list())
    }
    out <- options
    if ("signal_overrides" %in% names(out)) {
        sig_ov <- out$signal_overrides
        out$signal_overrides <- NULL
        if (is.list(sig_ov) && !is.null(names(sig_ov)) && length(sig_ov)) {
            for (sig_nm in names(sig_ov)) {
                if (is.null(out[[sig_nm]])) {
                    out[[sig_nm]] <- sig_ov[[sig_nm]]
                }
            }
        }
    }
    out
}
# }}}

# Serialize only reusable transform intent; execution data and internal recipe
# implementation details remain separate plan records.
# transform__spec_value {{{
transform__spec_value <- function(transform) {
    if (!S7::S7_inherits(transform, WeatherTransformSpec)) {
        cli::cli_abort(
            "{.arg transform} must be a {.cls WeatherTransformSpec}."
        )
    }
    c(
        list(
            scale = transform@scale,
            method = transform@method,
            recipe = transform@recipe,
            recipe_version = transform@recipe_version,
            reconstruction = transform@reconstruction,
            options = transform__options_to_spec(unclass(transform@options))
        ),
        transform__persistence_snapshot(transform)
    )
}
# }}}

# Restore a persisted transform only when its public tuple still resolves to
# the recorded canonical recipe and version.
# transform__from_spec {{{
transform__from_spec <- function(spec) {
    if (!is.list(spec)) {
        cli::cli_abort("Persisted weather transform specification is invalid.")
    }
    required <- c(
        "scale",
        "method",
        "recipe",
        "recipe_version",
        "reconstruction",
        "options",
        "method_version",
        "required_inputs",
        "optional_inputs",
        "provenance"
    )
    missing <- setdiff(required, names(spec))
    if (length(missing)) {
        cli::cli_abort(
            "Persisted weather transform is missing field(s): {.val {missing}}."
        )
    }
    base_record <- transform__record(
        as.character(spec$scale),
        as.character(spec$method)
    )
    recorded_reconstruction <- as.character(spec$reconstruction)
    if (
        length(base_record$reconstructions) == 1L &&
            !identical(
                base_record$reconstruction,
                recorded_reconstruction
            )
    ) {
        cli::cli_abort(
            "Persisted weather transform no longer matches its fixed hourly reconstruction."
        )
    }
    record <- if (length(base_record$reconstructions) > 1L) {
        transform__record(
            as.character(spec$scale),
            as.character(spec$method),
            recorded_reconstruction
        )
    } else {
        base_record
    }
    if (!identical(record$recipe, as.character(spec$recipe))) {
        cli::cli_abort(
            "Persisted weather transform no longer resolves to its recorded canonical recipe."
        )
    }
    resolved <- recipe__resolve(
        record$recipe,
        version = as.integer(spec$recipe_version)
    )
    restored_options <- weather_method__backend_hooks(
        resolved$spec@backend
    )$resolve_options(
        resolved$profile,
        transform__options_from_spec(
            shift_stage__coalesce(spec$options, list())
        )
    )
    transform <- transform__build_spec(
        record = record,
        recipe_spec = resolved$spec,
        profile = resolved$profile,
        options = restored_options
    )
    expected <- transform__persistence_snapshot(transform)
    actual <- spec[names(expected)]
    if (
        !identical(
            transform__snapshot_json(actual),
            transform__snapshot_json(expected)
        )
    ) {
        cli::cli_abort(c(
            "Persisted weather transform no longer matches its recorded scientific contract.",
            "i" = "Create a new plan with the current weather transform registry."
        ))
    }
    transform
}
# }}}

# Test whether a transform, recipe spec, or configured recipe declares one
# semantic role, including optional inputs where relevant.
# transform__accepts_input {{{
transform__accepts_input <- function(transform, role) {
    if (inherits(transform, "epw_morph_recipe")) {
        return(morpher__recipe_has_role(
            transform,
            role,
            include_optional = TRUE
        ))
    }
    role %in%
        c(
            names(transform@required_inputs),
            names(transform@optional_inputs)
        )
}
# }}}

# Test whether execution must supply one semantic role before any catalog or
# source-data access starts.
# transform__requires_input {{{
transform__requires_input <- function(transform, role) {
    if (inherits(transform, "epw_morph_recipe")) {
        return(morpher__recipe_has_role(
            transform,
            role,
            include_optional = FALSE
        ))
    }
    role %in% names(transform@required_inputs)
}
# }}}

# Validate execution-owned reference roles without allowing model output to be
# substituted silently for observed weather.
# transform__validate_execution_inputs {{{
transform__validate_execution_inputs <- function(
    transform,
    reference = NULL,
    observed_reference = NULL
) {
    if (!S7::S7_inherits(transform, WeatherTransformSpec)) {
        cli::cli_abort(
            "{.arg transform} must be a {.cls WeatherTransformSpec}."
        )
    }
    values <- list(
        reference = reference,
        observed_reference = observed_reference
    )
    roles <- c(
        reference = "model_historical",
        observed_reference = "observed_reference"
    )
    labels <- c(
        reference = "reference",
        observed_reference = "calibration"
    )
    for (name in names(values)) {
        value <- values[[name]]
        role <- roles[[name]]
        label <- labels[[name]]
        if (is.null(value)) {
            if (transform__requires_input(transform, role)) {
                cli::cli_abort(
                    "Weather transformation {.val {transform@method}} requires {.arg {label}}."
                )
            }
            next
        }
        if (!transform__accepts_input(transform, role)) {
            cli::cli_abort(
                "Weather transformation {.val {transform@method}} does not use {.arg {label}}."
            )
        }
        is_reanalysis <- S7::S7_inherits(value, ShiftReanalysisSpec)
        if (
            !S7::S7_inherits(value, ShiftReferenceSpec) &&
                !S7::S7_inherits(value, ShiftClimate) &&
                !is_reanalysis
        ) {
            cli::cli_abort(
                paste(
                    "{.arg {label}} must be a {.cls ShiftReferenceSpec},",
                    "a {.cls ShiftReanalysisSpec}, or a {.cls ShiftClimate} stage."
                )
            )
        }
        if (is_reanalysis && !identical(role, "observed_reference")) {
            cli::cli_abort(
                "A reanalysis source can only satisfy {.arg calibration}."
            )
        }
        if (
            S7::S7_inherits(value, ShiftReferenceSpec) &&
                !identical(value@role, role)
        ) {
            cli::cli_abort(
                "{.arg {label}} declares role {.val {value@role}} but {.val {role}} is required."
            )
        }
        # A ShiftClimate stage has no intrinsic observational/model tag. Its
        # semantic role is declared by the argument receiving it and is written
        # explicitly when the execution plan is persisted.
    }
    if (
        S7::S7_inherits(observed_reference, ShiftReferenceSpec) &&
            !identical(observed_reference@mode, "plan")
    ) {
        cli::cli_abort(
            paste(
                "{.arg calibration} must use a plan-backed reference;",
                "automatic historical CMIP resolution produces model output,",
                "not observations."
            )
        )
    }
    invisible(TRUE)
}
# }}}

#' Configure a built-in future-weather transformation
#'
#' `monthly_transform()`, `daily_transform()`, and `hourly_transform()` select
#' a scientific method on its transformation scale. The resulting
#' `WeatherTransformSpec` contains no climate data, EPW template, period, site,
#' or output path and can therefore be reused across runs.
#'
#' @param method A method key returned by [weather_transforms()].
#' @param reconstruction An hourly reconstruction choice. Supply this only for
#'   methods that list more than one permitted reconstruction.
#' @param ... Method-specific scientific settings. Unknown settings are errors.
#'   Climatology-based monthly and daily methods accept `climate_aggregate`
#'   (from [climate_aggregate()]) to customize multi-year period summarization
#'   (`"mean"`, `"median"`, `"quantile"`, `"trimmed_mean"`, `"weighted_mean"`,
#'   or `"custom"`). For `daily_transform("epwshiftr")`, `variables = c("all",
#'   "temperature")` defaults to `"all"`, morphing temperature, humidity
#'   (`humidity_source = c("auto", "huss", "hurs")`), atmospheric pressure
#'   (`psl` or `ps`), sky longwave (`rlds`), solar radiation (`rsds` with
#'   `diffuse_model = c("rbl_2010", "preserve_fraction")` and
#'   `illuminance_model = c("perez_1990", "preserve")`), wind speed (`sfcWind`),
#'   sky cover (`clt`), and liquid precipitation (`precipitation = c("required",
#'   "off")`) with full ASHRAE thermodynamic and radiative closure; set
#'   `variables = "temperature"` to morph only dry-bulb temperature while
#'   preserving all other baseline EPW fields. For `daily_transform("sobie_curry")`,
#'   published daily `(huss, ps)` inputs are preferred when available, and
#'   native daily `hurs` paired with `ps` or `psl` is also accepted (without
#'   pairing `huss` with sea-level pressure `psl`). Daily bias-adjustment methods
#'   (`"linear_scaling"`,
#'   `"delta_change"`, `"qm"`, `"qdm"`, `"sdm"`, `"cdf_t"`, `"edcdfm"`,
#'   `"isimip3basd"`) accept `output = c("representative_year", "multi_year")`
#'   to emit either a single representative year or one annual EPW per future
#'   year. For hourly `kernel_qdm`, `include_longwave = TRUE` requires and
#'   corrects `rlds` in all three climate roles using an experimental package
#'   extension. Its interval-mean reconstruction conserves source energy without
#'   solar weighting. `model_utc_offset_hours` (default `0`) shifts
#'   reconstructed UTC model series to the site's fixed standard clock before
#'   year selection; observed-reference data must already use that clock.
#'   `support_policy` (`"lower_reflection"`, `"bounded_reflection"`, or
#'   `"unbounded"`) controls kernel-density boundary handling across all
#'   variables (or per variable, e.g., `rsds = list(support_policy =
#'   "unbounded")`). By default, non-negative variables (`rsds`, `rsdsdiff`,
#'   `sfcWind`, `ps`, `psl`, `rlds`, `hurs`) apply Silverman boundary
#'   reflection at `bounds[1]` when `min(x) - 3 * bw < bounds[1]` so diurnal
#'   radiation series with nighttime zeros remain on `[0, Inf)`, while `tas`
#'   uses `"unbounded"`. Setting `support_policy = "unbounded"` retains the
#'   unbounded Gaussian kernel (`cut = 3`) and its strict zero-denominator
#'   rejection for multiplicative variables. All
#'   options are persisted in transform specifications and cache identities.
#'
#' @return A reusable `WeatherTransformSpec`.
#'
#' @seealso [weather_transforms()], [shift_epw_future()]
#' @export
# monthly_transform {{{
monthly_transform <- function(method, reconstruction = NULL, ...) {
    transform__new(
        "monthly",
        method,
        reconstruction,
        options = list(...)
    )
}
# }}}

#' @rdname monthly_transform
#' @export
# daily_transform {{{
daily_transform <- function(method, reconstruction = NULL, ...) {
    transform__new(
        "daily",
        method,
        reconstruction,
        options = list(...)
    )
}
# }}}

#' @rdname monthly_transform
#' @export
# hourly_transform {{{
hourly_transform <- function(method, reconstruction = NULL, ...) {
    transform__new(
        "hourly",
        method,
        reconstruction,
        options = list(...)
    )
}
# }}}

#' List built-in future-weather transformations
#'
#' @description
#' `weather_transforms()` lists the same public scale, method, reconstruction,
#' source-frequency, input-role, evidence, and output contracts used by the
#' three transform constructors.
#'
#' @return A [shift_table] object with one row per selectable configuration.
#'   Call [data.table::as.data.table()] to strip the display wrapper.
#'
#' @seealso [monthly_transform()]
#' @export
# weather_transforms {{{
weather_transforms <- function() {
    rows <- lapply(weather_method__transform_records(), function(record) {
        lapply(record$reconstructions, function(reconstruction) {
            transform <- transform__new(
                record$scale,
                record$method,
                if (length(record$reconstructions) > 1L) {
                    reconstruction
                } else {
                    NULL
                }
            )
            data.table::data.table(
                scale = transform@scale,
                method = transform@method,
                label = transform@label,
                reconstruction = if (length(record$reconstructions) > 1L) {
                    transform@reconstruction
                } else {
                    NA_character_
                },
                reconstruction_label = transform@reconstruction_label,
                default_reconstruction = if (
                    length(record$reconstructions) > 1L
                ) {
                    identical(
                        transform@reconstruction,
                        record$default_reconstruction
                    )
                } else {
                    NA
                },
                required_inputs = list(transform@required_inputs),
                optional_inputs = list(transform@optional_inputs),
                source_frequencies = list(transform@source_frequencies),
                optional_source_frequencies = list(
                    transform@optional_source_frequencies
                ),
                optional_variables = list(transform@optional_variables),
                optional_variable_frequencies = list(
                    transform@optional_variable_frequencies
                ),
                statistical_grouping = transform@statistical_grouping,
                output_frequency = transform@output_frequency,
                output_type = transform@output_type,
                min_period_years = transform@min_period_years,
                stochastic = transform@stochastic,
                stochastic_variables = list(
                    transform@stochastic_variables
                ),
                evidence = transform@evidence,
                references = list(transform@references),
                status = transform@status
            )
        })
    })
    out <- data.table::rbindlist(
        unlist(rows, recursive = FALSE),
        use.names = TRUE,
        fill = TRUE
    )[]
    shift_table__new(out, view = "transforms")
}
# }}}

# Format one role's alternative variable sets without leaking internal recipe
# or component identifiers into the public transform print method.
# transform__format_variable_sets {{{
transform__format_variable_sets <- function(requirements) {
    requirements <- Filter(
        function(requirement) length(requirement@variable_sets),
        requirements
    )
    if (!length(requirements)) {
        return("none")
    }
    values <- vapply(
        names(requirements),
        function(role) {
            sets <- vapply(
                requirements[[role]]@variable_sets,
                function(variables) {
                    paste(variables, collapse = " + ")
                },
                character(1L)
            )
            sprintf("%s: %s", role, paste(sets, collapse = " or "))
        },
        character(1L)
    )
    paste(values, collapse = "; ")
}
# }}}

# Format scalar and variable-specific frequencies by semantic input role so a
# mixed-frequency transform remains fully inspectable at the console.
# transform__format_source_frequencies {{{
transform__format_source_frequencies <- function(source_frequencies) {
    if (!length(source_frequencies)) {
        return("none")
    }
    values <- vapply(
        names(source_frequencies),
        function(role) {
            frequency <- source_frequencies[[role]]
            if (
                length(frequency) &&
                    !is.null(names(frequency)) &&
                    all(nzchar(names(frequency)))
            ) {
                frequency <- paste(
                    sprintf(
                        "%s=%s",
                        names(frequency),
                        vapply(
                            frequency,
                            function(value) {
                                paste(value, collapse = "/")
                            },
                            character(1L)
                        )
                    ),
                    collapse = ", "
                )
            } else {
                frequency <- paste(
                    unlist(frequency, use.names = FALSE),
                    collapse = "/"
                )
            }
            sprintf("%s: %s", role, frequency)
        },
        character(1L)
    )
    paste(values, collapse = "; ")
}
# }}}

# Present the five distinct temporal concepts and the required input roles
# without exposing internal backend, policy, profile, or component identifiers.
# S7::method(print, WeatherTransformSpec) {{{
S7::method(print, WeatherTransformSpec) <- function(x, ...) {
    esg__print_header("Weather Transform")
    esg__print_facts(list(
        "Method" = x@label,
        "Transformation scale" = x@scale,
        "Required source frequency" = transform__format_source_frequencies(
            x@source_frequencies
        ),
        "Optional source frequency" = transform__format_source_frequencies(
            x@optional_source_frequencies
        ),
        "Statistical grouping" = x@statistical_grouping,
        "Hourly reconstruction" = x@reconstruction_label,
        "Output frequency" = x@output_frequency,
        "Output type" = x@output_type,
        "Required inputs" = paste(names(x@required_inputs), collapse = ", "),
        "Required variables" = transform__format_variable_sets(
            x@required_inputs
        ),
        "Optional inputs" = paste(names(x@optional_inputs), collapse = ", "),
        "Optional variables" = transform__format_variable_sets(
            x@optional_inputs
        ),
        "Optional source variables" = if (length(x@optional_variables)) {
            paste(
                vapply(
                    names(x@optional_variables),
                    function(role) {
                        sprintf(
                            "%s: %s",
                            role,
                            paste(
                                x@optional_variables[[role]],
                                collapse = " + "
                            )
                        )
                    },
                    character(1L)
                ),
                collapse = "; "
            )
        } else {
            "none"
        },
        "Optional variable frequency" = transform__format_source_frequencies(
            x@optional_variable_frequencies
        ),
        "Stochastic variables" = if (length(x@stochastic_variables)) {
            paste(x@stochastic_variables, collapse = ", ")
        } else {
            "none"
        },
        "Evidence" = x@evidence,
        "References" = paste(x@references, collapse = ", "),
        "Status" = x@status
    ))
    invisible(x)
}
# }}}

# vim: fdm=marker :
