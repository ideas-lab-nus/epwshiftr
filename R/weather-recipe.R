#' @include weather-pipeline.R
NULL

# Complete-recipe policies distinguish a published method's field treatment
# from epwshiftr's harmonized physical closure and output controls.
WEATHER_RECIPE_POLICIES <- c("paper_faithful", "harmonized")

# Output types keep representative weather years distinct from continuous
# future realizations and multi-year ensembles.
WEATHER_RECIPE_OUTPUT_TYPES <- c(
    "representative_year",
    "future_year",
    "multi_year"
)

# Direct monolithic backends remain explicit adapters while componentized
# methods can be checked against the executable seven-stage registry.
WEATHER_RECIPE_IMPLEMENTATIONS <- c("backend", "pipeline")

# Recipe status records implementation maturity independently of method type.
WEATHER_RECIPE_STATUSES <- c("production", "experimental")

# Built-in keys allow idempotent registration to return without rebuilding
# component and input specifications on every recipe construction.
WEATHER_RECIPE_DEFAULTS <- c(
    "original_morphing_monthly",
    "epwshiftr_monthly",
    "epwshiftr_daily_power",
    "epwshiftr_daily_btws",
    "bws_btws_monthly",
    "ek_daily_factors",
    "quantile_mapping_morphing_daily",
    "sobie_curry_daily",
    "hourly_kernel_qdm",
    paste0(unname(DAILY_ADJUSTMENT_METHOD_COMPONENTS), "_temperature")
)

# Built-in backend identifiers are declared alongside the unified descriptor
# catalog so backend registration never drifts from recipe/method definitions.
WEATHER_METHOD_BACKEND_DEFAULTS <- c(
    "original_morphing",
    "original_morphing_absolute",
    "daily_temperature",
    "daily_temperature_btws",
    "bws_btws_monthly",
    "ek_daily_temperature",
    "quantile_mapping_morphing",
    "sobie_curry_daily",
    "hourly_kernel_qdm",
    unname(DAILY_ADJUSTMENT_BACKENDS)
)

# Human-readable labels for selectable hourly reconstruction strategies.
WEATHER_METHOD_RECONSTRUCTION_LABELS <- c(
    original_morphing_field_equations = "Original morphing field equations",
    enhanced_field_equations = "Enhanced monthly field equations",
    btws = "BTWS",
    bws_btws_weather = "BWS and BTWS",
    power = "POWER",
    ek_hourly_transform = "Ek hourly temperature transform",
    daily_additive_application = "Daily additive temperature application",
    sobie_curry_field_transforms = "Sobie-Curry field transforms",
    daily_temperature_projection = "Daily temperature projection",
    direct_model_hourly_mapping = "Direct-model hourly mapping"
)

# Public metadata for the eight daily bias-adjustment methods sharing the
# temperature-to-EPW adapter. Keyed by DAILY_ADJUSTMENT_METHOD_COMPONENTS names.
WEATHER_METHOD_DAILY_ADJUSTMENT_CATALOG <- list(
    linear_scaling = list(
        public_method = "linear_scaling",
        statistical_grouping = "calendar_month"
    ),
    delta_change = list(
        public_method = "delta_change",
        statistical_grouping = "calendar_month"
    ),
    quantile_mapping = list(
        public_method = "qm",
        statistical_grouping = "circular_daily_window"
    ),
    quantile_delta_mapping = list(
        public_method = "qdm",
        statistical_grouping = "circular_daily_window"
    ),
    scaled_distribution_mapping = list(
        public_method = "sdm",
        statistical_grouping = "calendar_month"
    ),
    cdf_transform = list(
        public_method = "cdf_t",
        statistical_grouping = "calendar_month"
    ),
    equidistant_cdf_matching = list(
        public_method = "edcdfm",
        statistical_grouping = "calendar_month"
    ),
    isimip3basd = list(
        public_method = "isimip3basd",
        statistical_grouping = "circular_daily_window"
    )
)

# Process-local cache for unified backend descriptors, catalog metadata,
# transform records, and lazily built WeatherRecipeSpec definitions.
WEATHER_METHOD_CACHE <- new.env(parent = emptyenv())

# WeatherRecipeSpec describes one complete future-weather method independently
# of a configured run. Its identifiers are safe to persist and resolve later.
# WeatherRecipeSpec {{{
WeatherRecipeSpec <- S7::new_class(
    "WeatherRecipeSpec",
    properties = list(
        name = S7::new_property(S7::class_character),
        version = S7::new_property(S7::class_integer),
        label = S7::new_property(S7::class_character),
        method = S7::new_property(S7::class_character),
        method_version = S7::new_property(S7::class_integer, default = 1L),
        signal_component = S7::new_property(S7::class_any, default = NULL),
        backend = S7::new_property(S7::class_character),
        implementation = S7::new_property(S7::class_character),
        source = S7::new_property(S7::class_list),
        required_inputs = S7::new_property(
            S7::class_list,
            default = list()
        ),
        optional_inputs = S7::new_property(
            S7::class_list,
            default = list()
        ),
        calendar_policy = S7::new_property(S7::class_character),
        target_calendar = S7::new_property(
            S7::class_character,
            default = character()
        ),
        components = S7::new_property(S7::class_list, default = list()),
        policy_profiles = S7::new_property(S7::class_character),
        physical_policies = S7::new_property(S7::class_character),
        default_policy = S7::new_property(S7::class_character),
        output_type = S7::new_property(S7::class_character),
        min_period_years = S7::new_property(S7::class_integer, default = 1L),
        stochastic = S7::new_property(S7::class_logical),
        diagnostics = S7::new_property(
            S7::class_character,
            default = character()
        ),
        provenance = S7::new_property(
            S7::class_character,
            default = character()
        ),
        status = S7::new_property(S7::class_character)
    ),
    # validator {{{
    validator = function(self) {
        for (property in c("name", "method", "backend", "calendar_policy")) {
            value <- S7::prop(self, property)
            if (!checkmate::test_string(value, pattern = "^[a-z][a-z0-9_]*$")) {
                return(sprintf(
                    "`%s` must be one lower snake_case identifier.",
                    property
                ))
            }
        }
        for (property in c("version", "method_version")) {
            value <- S7::prop(self, property)
            if (length(value) != 1L || is.na(value) || value < 1L) {
                return(sprintf("`%s` must be one positive integer.", property))
            }
        }
        if (
            !is.null(self@signal_component) &&
                !checkmate::test_string(
                    self@signal_component,
                    pattern = "^[a-z][a-z0-9_]*$"
                )
        ) {
            return(
                "`signal_component` must be NULL or one lower snake_case component name."
            )
        }
        for (property in c(
            "label",
            "default_policy",
            "output_type",
            "status"
        )) {
            if (
                !checkmate::test_string(
                    S7::prop(self, property),
                    min.chars = 1L
                )
            ) {
                return(sprintf("`%s` must be one non-empty string.", property))
            }
        }
        if (
            length(self@implementation) != 1L ||
                is.na(self@implementation) ||
                !self@implementation %in% WEATHER_RECIPE_IMPLEMENTATIONS
        ) {
            return("`implementation` must be `backend` or `pipeline`.")
        }
        if (
            length(self@target_calendar) > 1L ||
                anyNA(self@target_calendar) ||
                any(!grepl("^[a-z][a-z0-9_]*$", self@target_calendar))
        ) {
            return(
                "`target_calendar` must be empty or one lower snake_case identifier."
            )
        }
        if (identical(self@implementation, "backend")) {
            if (length(self@components)) {
                return(
                    "`components` must be empty for `backend` implementations."
                )
            }
        } else {
            if (!identical(names(self@components), WEATHER_COMPONENT_STAGES)) {
                return(
                    "`components` must name every ordered future-weather stage."
                )
            }
            valid_components <- vapply(
                self@components,
                function(component) {
                    is.character(component) &&
                        length(component) == 1L &&
                        !is.na(component) &&
                        grepl("^[a-z][a-z0-9_]*$", component)
                },
                logical(1L)
            )
            if (!all(valid_components)) {
                return(
                    "Every recipe component must be one lower snake_case name."
                )
            }
        }
        if (
            !is.null(weather__check_named_list(
                self@policy_profiles,
                "policy_profiles",
                allow_empty = FALSE
            )) ||
                anyNA(self@policy_profiles) ||
                any(!nzchar(self@policy_profiles))
        ) {
            return(
                "`policy_profiles` must be a uniquely named, non-empty character vector."
            )
        }
        if (!all(names(self@policy_profiles) %in% WEATHER_RECIPE_POLICIES)) {
            return("`policy_profiles` contains an unknown execution policy.")
        }
        if (!self@default_policy %in% names(self@policy_profiles)) {
            return(
                "`default_policy` must identify one supported execution policy."
            )
        }
        if (
            !identical(
                names(self@physical_policies),
                names(self@policy_profiles)
            ) ||
                anyNA(self@physical_policies) ||
                any(!nzchar(self@physical_policies)) ||
                any(!self@physical_policies %in% names(EPW_PHYS_POLICY_SPECS))
        ) {
            return(
                "`physical_policies` must map every execution policy to one built-in EPW physical policy."
            )
        }
        if (!self@output_type %in% WEATHER_RECIPE_OUTPUT_TYPES) {
            return("`output_type` contains an unknown weather output type.")
        }
        if (
            length(self@min_period_years) != 1L ||
                is.na(self@min_period_years) ||
                self@min_period_years < 1L
        ) {
            return("`min_period_years` must be a positive integer.")
        }
        if (!checkmate::test_flag(self@stochastic)) {
            return("`stochastic` must be one non-missing logical value.")
        }
        if (!self@status %in% WEATHER_RECIPE_STATUSES) {
            return("`status` contains an unknown recipe status.")
        }
        if (
            !is.null(weather__check_named_list(
                self@source,
                "source",
                allow_empty = FALSE
            )) ||
                !all(c("type", "citation") %in% names(self@source))
        ) {
            return(
                "`source` must be a named list containing `type` and `citation`."
            )
        }
        for (property in c("type", "citation")) {
            value <- self@source[[property]]
            if (
                !is.character(value) ||
                    !length(value) ||
                    anyNA(value) ||
                    any(!nzchar(value))
            ) {
                return(sprintf(
                    "`source$%s` must contain non-empty text.",
                    property
                ))
            }
        }
        err <- weather__check_role_requirements(
            self@required_inputs,
            self@optional_inputs
        )
        if (!is.null(err)) {
            return(err)
        }
        for (property in c("diagnostics", "provenance")) {
            err <- weather__check_unique_strings(
                S7::prop(self, property),
                property
            )
            if (!is.null(err)) {
                return(err)
            }
        }
        NULL
    }
    # }}}
)
# }}}

# Construct and normalize one serializable recipe specification.
# recipe__spec {{{
recipe__spec <- function(
    name,
    label,
    method,
    backend,
    implementation,
    source,
    required_inputs,
    optional_inputs = list(),
    calendar_policy,
    target_calendar = character(),
    components = list(),
    policy_profiles,
    physical_policies,
    default_policy,
    output_type = "representative_year",
    min_period_years = if (identical(output_type, "multi_year")) 2L else 1L,
    stochastic = FALSE,
    diagnostics = character(),
    provenance = character(),
    status = "experimental",
    version = 1L,
    method_version = 1L,
    signal_component = NULL
) {
    checkmate::assert_count(version, positive = TRUE)
    checkmate::assert_count(method_version, positive = TRUE)
    checkmate::assert_count(min_period_years, positive = TRUE)
    checkmate::assert_list(source, names = "unique")
    source <- lapply(source, function(value) {
        checkmate::assert_character(value, any.missing = FALSE)
        as.character(value)
    })
    required_inputs <- component__requirements(
        required_inputs,
        "required_inputs"
    )
    optional_inputs <- component__requirements(
        optional_inputs,
        "optional_inputs"
    )
    if (identical(implementation, "pipeline")) {
        if (is.character(components) && !is.null(names(components))) {
            components <- as.list(components)
        }
        checkmate::assert_list(components, names = "unique")
        missing_stages <- setdiff(WEATHER_COMPONENT_STAGES, names(components))
        unknown_stages <- setdiff(names(components), WEATHER_COMPONENT_STAGES)
        if (length(missing_stages) || length(unknown_stages)) {
            cli::cli_abort(c(
                "A pipeline recipe must identify all seven future-weather stages.",
                "x" = if (length(missing_stages)) {
                    "Missing stage(s): {.val {missing_stages}}."
                },
                "x" = if (length(unknown_stages)) {
                    "Unknown stage(s): {.val {unknown_stages}}."
                }
            ))
        }
        components <- components[WEATHER_COMPONENT_STAGES]
    } else {
        checkmate::assert_list(components)
    }

    WeatherRecipeSpec(
        name = name,
        version = as.integer(version),
        label = label,
        method = method,
        method_version = as.integer(method_version),
        signal_component = signal_component,
        backend = backend,
        implementation = implementation,
        source = source,
        required_inputs = required_inputs,
        optional_inputs = optional_inputs,
        calendar_policy = calendar_policy,
        target_calendar = target_calendar,
        components = components,
        policy_profiles = policy_profiles,
        physical_policies = physical_policies,
        default_policy = default_policy,
        output_type = output_type,
        min_period_years = as.integer(min_period_years),
        stochastic = stochastic,
        diagnostics = weather__descriptor_values(diagnostics, "diagnostics"),
        provenance = weather__descriptor_values(provenance, "provenance"),
        status = status
    )
}
# }}}

# Ensure all active signal and pipeline components referenced by built-in
# recipes are registered in the process-local component registry.
# recipe__register_components {{{
recipe__register_components <- function() {
    bias__register_linear_scaling_component()
    bias__register_delta_change_component()
    qm__register_component()
    qdm__register_component()
    kqdm__register_component()
    sdm__register_component()
    cdft__register_component()
    edcdf__register_component()
    isimip__register_component()
    daily__register_temperature_components()
    btws__register_hourly_component()
    daily_adjustment__register_components()
    hourly_kqdm__register_components()
    invisible(NULL)
}
# }}}

# Build a standard weather_template + climate-role requirement list concisely.
# recipe__role_inputs {{{
recipe__role_inputs <- function(
    frequencies,
    variable_sets,
    roles = c("model_historical", "model_future"),
    calendars = character(),
    variable_frequencies = list()
) {
    role_reqs <- stats::setNames(
        lapply(roles, function(role) {
            component__input_requirement(
                role,
                representations = "series",
                frequencies = frequencies,
                variable_frequencies = variable_frequencies,
                calendars = calendars,
                variable_sets = variable_sets
            )
        }),
        roles
    )
    c(list(weather_template = weather__epw_template_requirement()), role_reqs)
}
# }}}

# Declare the monthly Belcher climate inputs once. The publication-defined
# recipe requires temperature mean and average-daily-extrema changes, while
# the enhanced package method may fall back when extrema are unavailable.
# recipe__monthly_inputs {{{
recipe__monthly_inputs <- function(enhanced = FALSE) {
    checkmate::assert_flag(enhanced)
    common <- c("tas", "psl", "rlds", "rsds", "sfcWind", "clt", "pr")
    if (!enhanced) {
        common <- c("tas", "tasmax", "tasmin", setdiff(common, "tas"))
    }
    variables <- if (enhanced) {
        list(c(common, "hurs"), c(common, "huss", "ps"))
    } else {
        c(common, "hurs")
    }
    recipe__role_inputs("mon", variables)
}
# }}}

# Declare the full-variable daily morphing climate inputs once. Mirrors the
# enhanced monthly variable set at CMIP6 daily frequency while accepting either
# `psl` or `ps` for atmospheric pressure and either `huss` or `hurs` for
# humidity.
# recipe__daily_full_inputs {{{
recipe__daily_full_inputs <- function(btws = FALSE) {
    checkmate::assert_flag(btws)
    temp_vars <- if (isTRUE(btws)) c("tas", "tasmin", "tasmax") else "tas"
    core <- c(temp_vars, "rlds", "rsds", "sfcWind", "clt", "pr")
    variables <- list(
        c(core, "huss", "psl"),
        c(core, "huss", "ps"),
        c(core, "hurs", "psl"),
        c(core, "hurs", "ps")
    )
    recipe__role_inputs("day", variables)
}
# }}}

# Single source of truth for Sobie-Curry daily thermodynamic input alternatives.
# Preserves the published (huss, ps) path as the preferred first alternative
# while also accepting native daily relative humidity (`hurs`) with either
# surface pressure (`ps`) or sea-level pressure (`psl`). Pairing `huss` with
# `psl` is intentionally excluded because sea-level pressure is physically
# invalid when deriving surface relative humidity from specific humidity.
SOBIE_CURRY_CORE_VARIABLES <- c("tas", "tasmin", "tasmax")
SOBIE_CURRY_THERMO_PAIRS <- list(
    list(humidity = "huss", pressure = "ps"),
    list(humidity = "hurs", pressure = "ps"),
    list(humidity = "hurs", pressure = "psl")
)

# Declare the daily Sobie-Curry thermodynamic inputs from the shared pair list.
# recipe__sobie_curry_inputs {{{
recipe__sobie_curry_inputs <- function() {
    variables <- lapply(SOBIE_CURRY_THERMO_PAIRS, function(pair) {
        c(SOBIE_CURRY_CORE_VARIABLES, pair$humidity, pair$pressure)
    })
    recipe__role_inputs("day", variables)
}
# }}}

# Return the default capability flags applied to standard and custom backends.
# Built-in method families override only the flags where their execution,
# padding, pre-morph derivation, or physical-policy boundary differs.
# weather_method__default_capabilities {{{
weather_method__default_capabilities <- function() {
    list(
        supports_monthly_factors = TRUE,
        time_padding_years = 0L,
        pre_morph_hurs = TRUE,
        apply_engine_physical_policy = FALSE,
        physical_policy_hook = NULL,
        preflight_raw_model_variables = FALSE,
        dynamic_input_contracts = FALSE,
        subdaily_time_padding = FALSE
    )
}
# }}}

# Merge method-family capability overrides onto the canonical default flags.
# weather_method__capabilities_spec {{{
weather_method__capabilities_spec <- function(...) {
    overrides <- list(...)
    defaults <- weather_method__default_capabilities()
    unknown <- setdiff(names(overrides), names(defaults))
    if (length(unknown)) {
        cli::cli_abort(
            "Unknown method capability flag(s): {.val {unknown}}."
        )
    }
    utils::modifyList(defaults, overrides, keep.null = TRUE)
}
# }}}

# Resolve complete signal settings through the selected component's own
# validator so construction and execution cannot apply different contracts.
# weather_method__validated_signal_settings {{{
weather_method__validated_signal_settings <- function(
    recipe_spec,
    variables,
    overrides = list()
) {
    variables <- weather__descriptor_values(variables, "variables")
    checkmate::assert_list(overrides, names = "unique")
    unknown <- setdiff(names(overrides), variables)
    if (length(unknown)) {
        cli::cli_abort(
            "Unknown transformation variable option(s): {.val {unknown}}."
        )
    }
    component <- component__get("signal", recipe_spec@signal_component)
    validator <- component@operations$validate_options
    if (!is.function(validator)) {
        cli::cli_abort(
            "Signal method {.val {recipe_spec@method}} does not expose its settings validator."
        )
    }
    profiles <- component@metadata$signal_profiles

    resolved <- lapply(variables, function(variable) {
        defaults <- profiles[[variable]]$settings
        if (is.null(defaults)) {
            cli::cli_abort(
                "Signal method {.val {recipe_spec@method}} has no settings profile for {.val {variable}}."
            )
        }
        override <- shift_stage__coalesce(overrides[[variable]], list())
        checkmate::assert_list(override, names = "unique")
        invalid <- setdiff(names(override), names(defaults))
        if (length(invalid)) {
            cli::cli_abort(
                "Unknown {.val {variable}} transformation option(s): {.val {invalid}}."
            )
        }
        complete <- utils::modifyList(defaults, override, keep.null = TRUE)
        validator(stats::setNames(list(complete), variable))
    })
    stats::setNames(resolved, variables)
}
# }}}

# Resolve public options for non-signal backends by validating unknown keys
# against descriptor defaults and invoking the backend validator once.
# weather_method__resolve_standard_public_options {{{
weather_method__resolve_standard_public_options <- function(
    options,
    defaults,
    validator
) {
    checkmate::assert_list(options, names = "unique")
    allowed <- unique(c(names(defaults), "climate_aggregate"))
    unknown <- setdiff(names(options), allowed)
    if (length(unknown)) {
        cli::cli_abort(
            "Unknown transformation option(s): {.val {unknown}}."
        )
    }
    if (!length(options)) {
        return(defaults)
    }
    core_options <- options[setdiff(names(options), "climate_aggregate")]
    merged <- if (length(core_options)) {
        utils::modifyList(defaults, core_options)
    } else {
        defaults
    }
    if ("climate_aggregate" %in% names(options)) {
        merged$climate_aggregate <- options[["climate_aggregate"]]
    }
    validator(merged)
}
# }}}

# Build shared contract hooks and capability flags for standard non-signal
# backends that expose a single option resolver and fixed variable contracts.
# weather_method__standard_family {{{
weather_method__standard_family <- function(options_resolver) {
    list(
        allowed_profiles = function() "default",
        default_profile = "default",
        capabilities = weather_method__default_capabilities(),
        deprecation_warning = NULL,
        resolve_profile_methods = function(backend_spec, profile, methods) {
            methods
        },
        resolve_options = function(profile, options) {
            options_resolver(options)
        },
        resolve_public_options = function(recipe_spec, profile, options) {
            weather_method__resolve_standard_public_options(
                options = options,
                defaults = options_resolver(NULL),
                validator = options_resolver
            )
        },
        resolve_rules = function(rules, methods, options) rules,
        resolve_recipe_spec = function(spec, options) spec,
        filter_optional_variables = function(optional, options) optional,
        resolve_variable_requirements = function(
            canonical,
            profile,
            methods,
            options
        ) {
            stats::setNames(
                lapply(canonical, function(variable) list(variable)),
                canonical
            )
        },
        resolve_input_variables = function(
            required_inputs,
            optional,
            methods,
            options
        ) {
            unique(c(required_inputs, optional))
        }
    )
}
# }}}

# Build shared contract hooks and capability flags for the monthly Belcher
# original-morphing family (both change-factor and legacy absolute backends).
# weather_method__belcher_family {{{
weather_method__belcher_family <- function(absolute = FALSE) {
    deprecation_warning <- if (isTRUE(absolute)) {
        function() {
            cli::cli_warn(c(
                "!" = "Backend {.val original_morphing_absolute} uses the legacy absolute-target form of original morphing.",
                "i" = paste(
                    "Use {.code monthly_transform(\"original_morphing\")} with a matching",
                    "historical reference for the current public workflow."
                )
            ))
        }
    } else {
        NULL
    }
    utils::modifyList(
        weather_method__standard_family(function(options) options),
        list(
            allowed_profiles = function() EPW_MORPH_ORIGINAL_PROFILES,
            default_profile = "enhanced",
            capabilities = weather_method__capabilities_spec(
                apply_engine_physical_policy = TRUE,
                physical_policy_hook = function(recipe) {
                    if (identical(recipe$profile, "enhanced")) {
                        "monthly_harmonized"
                    } else {
                        "legacy_independent_fields"
                    }
                },
                dynamic_input_contracts = TRUE
            ),
            deprecation_warning = deprecation_warning,
            resolve_profile_methods = function(backend_spec, profile, methods) {
                base_methods <- original_morphing__profile_methods(
                    backend_spec,
                    profile
                )
                if (is.null(methods)) {
                    return(base_methods)
                }
                checkmate::assert_character(
                    methods,
                    any.missing = FALSE,
                    names = "named"
                )
                unlist(
                    utils::modifyList(as.list(base_methods), as.list(methods)),
                    use.names = TRUE
                )
            },
            resolve_options = function(profile, options) {
                original_morphing__resolve_options(profile, options)
            },
            resolve_public_options = function(recipe_spec, profile, options) {
                weather_method__resolve_standard_public_options(
                    options = options,
                    defaults = original_morphing__resolve_options(
                        profile,
                        NULL
                    ),
                    validator = function(merged) {
                        original_morphing__resolve_options(profile, merged)
                    }
                )
            },
            resolve_rules = function(rules, methods, options) {
                if (identical(methods[["tdb"]], "combined")) {
                    # Promote temperature extrema to required inputs when combined
                    # morphing is active so discovery cannot silently fall back.
                    tdb_rows <- which(rules[["step"]] == "tdb")
                    if (length(tdb_rows)) {
                        data.table::set(
                            rules,
                            i = tdb_rows,
                            j = "required_variables",
                            value = rep(
                                list(c("tas", "tasmax", "tasmin")),
                                length(tdb_rows)
                            )
                        )
                        data.table::set(
                            rules,
                            i = tdb_rows,
                            j = "optional_variables",
                            value = rep(list(character()), length(tdb_rows))
                        )
                    }
                }
                if (identical(options$snow_depth, "required")) {
                    snow_rows <- which(rules[["step"]] == "snow_depth")
                    if (length(snow_rows)) {
                        data.table::set(
                            rules,
                            i = snow_rows,
                            j = "required",
                            value = TRUE
                        )
                    }
                }
                if (identical(options$precipitation, "off")) {
                    # Disabled precipitation remains an inherited EPW field and
                    # must not enter discovery, coverage, or factor requirements.
                    precip_rows <- which(rules[["step"]] == "precip")
                    if (length(precip_rows)) {
                        data.table::set(
                            rules,
                            i = precip_rows,
                            j = "required",
                            value = FALSE
                        )
                    }
                }
                rules
            },
            filter_optional_variables = function(optional, options) {
                if (identical(options$snow_depth, "off")) {
                    optional <- setdiff(optional, "snd")
                }
                if (identical(options$precipitation, "off")) {
                    optional <- setdiff(optional, "pr")
                }
                optional
            },
            resolve_variable_requirements = function(
                canonical,
                profile,
                methods,
                options
            ) {
                requirements <- stats::setNames(
                    lapply(canonical, function(variable) list(variable)),
                    canonical
                )
                if ("hurs" %in% canonical) {
                    source <- options$humidity_source
                    rh_method <- methods[["rh"]]
                    # A non-shift RH override requires direct HURS; otherwise
                    # enhanced auto prefers complete HUSS + TAS + PS without mixing.
                    if (
                        identical(source, "auto") &&
                            !identical(rh_method, "shift")
                    ) {
                        source <- "hurs"
                    }
                    requirements[["hurs"]] <- if (
                        identical(profile, "legacy")
                    ) {
                        list("hurs", c("huss", "tas", "ps"))
                    } else if (identical(source, "huss")) {
                        list(c("huss", "tas", "ps"))
                    } else if (identical(source, "hurs")) {
                        list("hurs")
                    } else {
                        list(c("huss", "tas", "ps"), "hurs")
                    }
                }
                if (identical(options$snow_depth, "required")) {
                    requirements[["snd"]] <- list("snd")
                }
                requirements
            },
            resolve_input_variables = function(
                required_inputs,
                optional,
                methods,
                options
            ) {
                if (!methods[["tdb"]] %in% c("auto", "combined")) {
                    optional <- setdiff(optional, c("tasmax", "tasmin"))
                }
                if (!methods[["rh"]] %in% "combined") {
                    optional <- setdiff(optional, c("hursmax", "hursmin"))
                }
                if (identical(options$snow_depth, "off")) {
                    optional <- setdiff(optional, "snd")
                }
                if (identical(options$precipitation, "off")) {
                    optional <- setdiff(optional, "pr")
                }
                unique(c(required_inputs, optional))
            }
        ),
        keep.null = TRUE
    )
}
# }}}

# Build shared contract hooks and capability flags for the eight daily
# bias-adjustment temperature backends.
# weather_method__daily_adjustment_family {{{
weather_method__daily_adjustment_family <- function() {
    family <- weather_method__standard_family(daily_adjustment__options)
    family$resolve_public_options <- function(recipe_spec, profile, options) {
        checkmate::assert_list(options, names = "unique")
        adapter_defaults <- daily_adjustment__options(NULL)
        adapter_names <- unique(c(
            setdiff(names(adapter_defaults), "signal_overrides"),
            "output",
            "climate_aggregate"
        ))
        signal <- component__get("signal", recipe_spec@signal_component)
        setting_names <- names(signal@metadata$signal_profiles$tas$settings)
        nested <- "tas" %in% names(options)
        if (nested && any(setting_names %in% names(options))) {
            cli::cli_abort(
                "Supply daily signal settings either directly or inside {.arg tas}, not both."
            )
        }
        allowed <- c(adapter_names, setting_names, "tas")
        unknown <- setdiff(names(options), allowed)
        if (length(unknown)) {
            cli::cli_abort(
                "Unknown transformation option(s): {.val {unknown}}."
            )
        }
        overrides <- if (nested) {
            list(tas = options$tas)
        } else {
            list(tas = options[intersect(names(options), setting_names)])
        }
        signal_settings <- weather_method__validated_signal_settings(
            recipe_spec,
            "tas",
            overrides
        )
        adapter <- options[intersect(names(options), adapter_names)]
        adapter$signal_overrides <- signal_settings
        daily_adjustment__options(adapter)
    }
    family$resolve_recipe_spec <- function(spec, options) {
        if (identical(options$output, "multi_year")) {
            spec@output_type <- "multi_year"
            spec@min_period_years <- max(2L, as.integer(spec@min_period_years))
        }
        spec
    }
    family
}
# }}}

# Build shared contract hooks and capability flags for the hourly kernel-QDM
# direct-model workflow, including optional longwave radiation extension.
# weather_method__hourly_kqdm_family {{{
weather_method__hourly_kqdm_family <- function() {
    utils::modifyList(
        weather_method__standard_family(hourly_kqdm__options),
        list(
            capabilities = weather_method__capabilities_spec(
                supports_monthly_factors = FALSE,
                time_padding_years = 1L,
                pre_morph_hurs = FALSE,
                preflight_raw_model_variables = TRUE,
                subdaily_time_padding = TRUE
            ),
            resolve_public_options = function(recipe_spec, profile, options) {
                checkmate::assert_list(options, names = "unique")
                if (
                    "climate_aggregate" %in%
                        names(options) &&
                        !climate_agg__is_default_mean(
                            options[["climate_aggregate"]]
                        )
                ) {
                    cli::cli_abort(c(
                        "Hourly `kernel_qdm` outputs multi-year weather sequences directly rather than collapsing climate signals.",
                        "i" = "Omit `climate_aggregate`, and aggregate the resulting annual EPW outputs with {.fn epw_aggregate} and {.fn shift_epw_aggregate}."
                    ))
                }
                options$climate_aggregate <- NULL
                include_longwave <- options$include_longwave
                options$include_longwave <- NULL
                model_utc_offset_hours <- options$model_utc_offset_hours
                options$model_utc_offset_hours <- NULL
                support_policy <- options$support_policy
                options$support_policy <- NULL
                if (!is.null(include_longwave)) {
                    checkmate::assert_flag(include_longwave)
                }
                variables <- c(
                    EPW_MORPH_HOURLY_KQDM_VARIABLES,
                    if (isTRUE(include_longwave)) "rlds"
                )
                if (!is.null(support_policy)) {
                    checkmate::assert_choice(
                        support_policy,
                        KQDM_SUPPORT_POLICIES
                    )
                    for (variable in variables) {
                        var_opt <- options[[variable]]
                        if (is.null(var_opt)) {
                            options[[variable]] <- list(
                                support_policy = support_policy
                            )
                        } else {
                            checkmate::assert_list(var_opt, names = "unique")
                            if (!"support_policy" %in% names(var_opt)) {
                                var_opt$support_policy <- support_policy
                                options[[variable]] <- var_opt
                            }
                        }
                    }
                }
                signal_settings <- weather_method__validated_signal_settings(
                    recipe_spec,
                    variables,
                    options
                )
                hourly_kqdm__options(list(
                    signal_overrides = signal_settings,
                    include_longwave = include_longwave,
                    model_utc_offset_hours = model_utc_offset_hours
                ))
            },
            resolve_rules = function(rules, methods, options) {
                if (!isTRUE(options$include_longwave)) {
                    return(rules)
                }
                # Make longwave a required extracted and corrected field when enabled.
                longwave <- data.table::copy(
                    rules[which(rules[["variable_id"]] == "rsds")]
                )
                data.table::set(longwave, j = "step", value = "sky_ir")
                data.table::set(longwave, j = "variable_id", value = "rlds")
                data.table::set(
                    longwave,
                    j = "epw_field",
                    value = "horizontal_infrared_radiation_intensity_from_sky"
                )
                data.table::set(
                    longwave,
                    j = "required_variables",
                    value = list("rlds")
                )
                data.table::rbindlist(list(rules, longwave), fill = TRUE)
            },
            resolve_recipe_spec = function(spec, options) {
                if (isTRUE(options$include_longwave)) {
                    return(hourly_kqdm__longwave_spec(spec))
                }
                spec
            },
            resolve_variable_requirements = function(
                canonical,
                profile,
                methods,
                options
            ) {
                requirements <- stats::setNames(
                    lapply(canonical, function(variable) list(variable)),
                    canonical
                )
                # Expose canonical HURS and scalar wind while reconstructing them
                # from raw model inputs during hourly input preparation.
                requirements[["hurs"]] <- list(c("huss", "tas", "ps"))
                requirements[["sfcWind"]] <- list(c("uas", "vas"))
                requirements
            },
            resolve_input_variables = function(
                required_inputs,
                optional,
                methods,
                options
            ) {
                # Daily extrema are optional interpolation anchors and stay outside
                # required-variable alternatives.
                unique(c(required_inputs, HOURLY_WEATHER_EXTREMA_VARIABLES))
            }
        ),
        keep.null = TRUE
    )
}
# }}}

# Build shared contract hooks and capability flags for `daily_transform("epwshiftr")`
# supporting both default full-variable daily morphing (`variables = "all"`)
# and lightweight temperature-only mode (`variables = "temperature"`).
# weather_method__daily_epwshiftr_family {{{
weather_method__daily_epwshiftr_family <- function() {
    utils::modifyList(
        weather_method__standard_family(daily_morph__options),
        list(
            capabilities = weather_method__capabilities_spec(
                supports_monthly_factors = FALSE,
                dynamic_input_contracts = TRUE,
                pre_morph_hurs = FALSE
            ),
            resolve_options = function(profile, options) {
                daily_morph__options(options)
            },
            resolve_public_options = function(recipe_spec, profile, options) {
                checkmate::assert_list(options, names = "unique")
                daily_morph__options(options)
            },
            resolve_rules = function(rules, methods, options) {
                out <- data.table::copy(rules)
                if (identical(options$variables, "temperature")) {
                    out <- collapse::ss(
                        out,
                        out[["step"]] %iin% c("tdb", "rh", "tdew"),
                        check = FALSE
                    ) |>
                        data.table::copy() |>
                        data.table::setDT()
                    rh_rows <- collapse::whichv(out[["step"]], "rh")
                    if (length(rh_rows)) {
                        data.table::set(
                            out,
                            i = rh_rows,
                            j = "variable_id",
                            value = NA_character_
                        )
                        data.table::set(
                            out,
                            i = rh_rows,
                            j = "required",
                            value = FALSE
                        )
                        data.table::set(
                            out,
                            i = rh_rows,
                            j = "derived",
                            value = TRUE
                        )
                        data.table::set(
                            out,
                            i = rh_rows,
                            j = "method",
                            value = "derived"
                        )
                        if ("method_choices" %in% names(out)) {
                            data.table::set(
                                out,
                                i = rh_rows,
                                j = "method_choices",
                                value = rep(list("derived"), length(rh_rows))
                            )
                        }
                        if ("required_variables" %in% names(out)) {
                            data.table::set(
                                out,
                                i = rh_rows,
                                j = "required_variables",
                                value = rep(list(character()), length(rh_rows))
                            )
                        }
                        if ("optional_variables" %in% names(out)) {
                            data.table::set(
                                out,
                                i = rh_rows,
                                j = "optional_variables",
                                value = rep(list(character()), length(rh_rows))
                            )
                        }
                    }
                    return(out)
                }
                if (identical(options$humidity_source, "huss")) {
                    rh_rows <- collapse::whichv(out[["step"]], "rh")
                    if (length(rh_rows)) {
                        data.table::set(
                            out,
                            i = rh_rows,
                            j = "variable_id",
                            value = "huss"
                        )
                        if ("required_variables" %in% names(out)) {
                            data.table::set(
                                out,
                                i = rh_rows,
                                j = "required_variables",
                                value = rep(list("huss"), length(rh_rows))
                            )
                        }
                    }
                }
                if (identical(options$precipitation, "off")) {
                    precip_rows <- collapse::whichv(out[["step"]], "precip")
                    if (length(precip_rows)) {
                        data.table::set(
                            out,
                            i = precip_rows,
                            j = "required",
                            value = FALSE
                        )
                    }
                }
                out
            },
            resolve_recipe_spec = function(spec, options) {
                if (identical(options$variables, "temperature")) {
                    spec@physical_policies <- c(
                        harmonized = "preserve_specific_humidity"
                    )
                } else {
                    spec@physical_policies <- c(
                        harmonized = "daily_harmonized"
                    )
                }
                spec
            },
            filter_optional_variables = function(optional, options) {
                if (identical(options$variables, "temperature")) {
                    return(intersect(optional, c("tasmin", "tasmax")))
                }
                if (identical(options$precipitation, "off")) {
                    optional <- setdiff(optional, "pr")
                }
                optional
            },
            resolve_variable_requirements = function(
                canonical,
                profile,
                methods,
                options
            ) {
                requirements <- stats::setNames(
                    lapply(canonical, function(variable) list(variable)),
                    canonical
                )
                if (identical(options$variables, "temperature")) {
                    return(requirements)
                }
                if ("psl" %in% canonical) {
                    requirements[["psl"]] <- list("psl", "ps")
                }
                if ("hurs" %in% canonical) {
                    source <- options$humidity_source
                    requirements[["hurs"]] <- if (identical(source, "huss")) {
                        list("huss")
                    } else if (identical(source, "hurs")) {
                        list("hurs")
                    } else {
                        list("huss", "hurs")
                    }
                }
                requirements
            },
            resolve_input_variables = function(
                required_inputs,
                optional,
                methods,
                options
            ) {
                if (identical(options$variables, "temperature")) {
                    optional <- intersect(optional, c("tasmin", "tasmax"))
                } else {
                    if (identical(options$precipitation, "off")) {
                        optional <- setdiff(optional, "pr")
                    }
                    if (identical(options$humidity_source, "huss")) {
                        optional <- setdiff(optional, "hurs")
                    } else if (identical(options$humidity_source, "hurs")) {
                        optional <- setdiff(optional, "huss")
                    }
                }
                unique(c(required_inputs, optional))
            }
        ),
        keep.null = TRUE
    )
}
# }}}

# Build shared contract hooks and capability flags for the Sobie-Curry daily
# thermodynamic backend. Enforces the physical coupling between HUSS and PS
# so sea-level pressure (`psl`) is accepted only alongside native `hurs`.
# weather_method__sobie_curry_family {{{
weather_method__sobie_curry_family <- function() {
    utils::modifyList(
        weather_method__standard_family(sobie__backend_options),
        list(
            capabilities = weather_method__capabilities_spec(
                supports_monthly_factors = FALSE,
                pre_morph_hurs = FALSE
            ),
            resolve_variable_requirements = function(
                canonical,
                profile,
                methods,
                options
            ) {
                requirements <- stats::setNames(
                    lapply(canonical, function(variable) list(variable)),
                    canonical
                )
                if ("huss" %in% canonical) {
                    requirements[["huss"]] <- list(c("huss", "ps"), "hurs")
                }
                if ("ps" %in% canonical) {
                    requirements[["ps"]] <- list("ps", "psl")
                }
                requirements
            }
        ),
        keep.null = TRUE
    )
}
# }}}

# Build the unified internal backend descriptor table pairing each built-in
# backend with its lazy EpwMorphBackend constructor, contract hooks, and
# capability flags.
# weather_method__backend_descriptors {{{
weather_method__backend_descriptors <- function() {
    if (
        exists(
            "descriptors",
            envir = WEATHER_METHOD_CACHE,
            inherits = FALSE
        )
    ) {
        return(get(
            "descriptors",
            envir = WEATHER_METHOD_CACHE,
            inherits = FALSE
        ))
    }
    belcher <- weather_method__belcher_family(absolute = FALSE)
    belcher_absolute <- weather_method__belcher_family(absolute = TRUE)
    daily_epwshiftr <- weather_method__daily_epwshiftr_family()
    bws_btws <- weather_method__standard_family(bws_btws__options)
    ek <- weather_method__standard_family(ek__daily_temperature_options)
    qm_morph <- weather_method__standard_family(
        quantile_mapping_morphing__temperature_options
    )
    sobie <- weather_method__sobie_curry_family()
    hourly_kqdm <- weather_method__hourly_kqdm_family()
    daily_adj <- weather_method__daily_adjustment_family()

    make_descriptor <- function(backend, family, build_backend) {
        c(
            list(
                backend = backend,
                build_backend = build_backend
            ),
            family
        )
    }

    builtins <- list(
        original_morphing = make_descriptor(
            "original_morphing",
            belcher,
            function() {
                EpwMorphBackend$new(
                    name = "original_morphing",
                    label = "Original morphing with optional external reference",
                    methods = unlist(
                        EPW_MORPH_ORIGINAL_PROFILE_METHODS$enhanced,
                        use.names = TRUE
                    ),
                    method_choices = EPW_MORPH_ORIGINAL_METHOD_CHOICES,
                    rules = EPW_MORPH_ORIGINAL_RULES,
                    accepts_reference = TRUE,
                    runner = original_morphing__run
                )
            }
        ),
        original_morphing_absolute = make_descriptor(
            "original_morphing_absolute",
            belcher_absolute,
            function() {
                EpwMorphBackend$new(
                    name = "original_morphing_absolute",
                    label = "Original morphing with absolute climate targets",
                    methods = unlist(
                        EPW_MORPH_ORIGINAL_ABSOLUTE_PROFILE_METHODS$enhanced,
                        use.names = TRUE
                    ),
                    method_choices = EPW_MORPH_ORIGINAL_METHOD_CHOICES,
                    rules = EPW_MORPH_ORIGINAL_RULES,
                    runner = original_morphing__absolute_run
                )
            }
        ),
        daily_temperature = make_descriptor(
            "daily_temperature",
            daily_epwshiftr,
            function() {
                EpwMorphBackend$new(
                    name = "daily_temperature",
                    label = "Calendar-neutral daily weather morphing (POWER)",
                    methods = EPW_MORPH_DAILY_TEMPERATURE_METHODS,
                    method_choices = "constrained",
                    rules = EPW_MORPH_DAILY_FULL_RULES,
                    requires_reference = TRUE,
                    pipeline = daily__temperature_pipeline()
                )
            }
        ),
        daily_temperature_btws = make_descriptor(
            "daily_temperature_btws",
            daily_epwshiftr,
            function() {
                EpwMorphBackend$new(
                    name = "daily_temperature_btws",
                    label = "Calendar-neutral daily weather morphing (BTWS)",
                    methods = EPW_MORPH_DAILY_TEMPERATURE_BTWS_METHODS,
                    method_choices = "btws",
                    rules = EPW_MORPH_DAILY_FULL_BTWS_RULES,
                    requires_reference = TRUE,
                    pipeline = daily__temperature_pipeline("btws")
                )
            }
        ),
        bws_btws_monthly = make_descriptor(
            "bws_btws_monthly",
            bws_btws,
            function() {
                EpwMorphBackend$new(
                    name = "bws_btws_monthly",
                    label = "BWS and BTWS monthly weather morphing",
                    methods = EPW_MORPH_BWS_BTWS_METHODS,
                    method_choices = c("btws", "bws"),
                    rules = EPW_MORPH_BWS_BTWS_RULES,
                    requires_reference = TRUE,
                    runner = bws_btws__run
                )
            }
        ),
        ek_daily_temperature = make_descriptor(
            "ek_daily_temperature",
            ek,
            function() {
                EpwMorphBackend$new(
                    name = "ek_daily_temperature",
                    label = "Ek daily temperature change-factor workflow",
                    methods = EPW_MORPH_EK_DAILY_TEMPERATURE_METHODS,
                    method_choices = "daily_mean_dtr",
                    rules = EPW_MORPH_EK_DAILY_TEMPERATURE_RULES,
                    requires_reference = TRUE,
                    runner = ek__run
                )
            }
        ),
        quantile_mapping_morphing = make_descriptor(
            "quantile_mapping_morphing",
            qm_morph,
            function() {
                EpwMorphBackend$new(
                    name = "quantile_mapping_morphing",
                    label = "Quantile-mapping morphing for temperature",
                    methods = EPW_MORPH_QUANTILE_MAPPING_TEMPERATURE_METHODS,
                    method_choices = "percentile_additive",
                    rules = EPW_MORPH_QUANTILE_MAPPING_TEMPERATURE_RULES,
                    requires_reference = TRUE,
                    runner = quantile_mapping_morphing__run
                )
            }
        ),
        sobie_curry_daily = make_descriptor(
            "sobie_curry_daily",
            sobie,
            function() {
                EpwMorphBackend$new(
                    name = "sobie_curry_daily",
                    label = "Sobie-Curry daily morphing with selectable closure",
                    methods = EPW_MORPH_SOBIE_CURRY_METHODS,
                    method_choices = unname(EPW_MORPH_SOBIE_CURRY_METHODS),
                    rules = EPW_MORPH_SOBIE_CURRY_RULES,
                    requires_reference = TRUE,
                    runner = sobie__run
                )
            }
        ),
        hourly_kernel_qdm = make_descriptor(
            "hourly_kernel_qdm",
            hourly_kqdm,
            function() {
                EpwMorphBackend$new(
                    name = "hourly_kernel_qdm",
                    label = "Hourly kernel QDM multi-year future weather",
                    methods = EPW_MORPH_HOURLY_KQDM_METHODS,
                    method_choices = "kernel_quantile_delta_mapping",
                    rules = EPW_MORPH_HOURLY_KQDM_RULES,
                    requires_reference = TRUE,
                    pipeline = hourly_kqdm__pipeline()
                )
            }
        )
    )

    daily_adj_descriptors <- stats::setNames(
        lapply(names(DAILY_ADJUSTMENT_METHOD_COMPONENTS), function(key) {
            backend_name <- DAILY_ADJUSTMENT_BACKENDS[[key]]
            component <- DAILY_ADJUSTMENT_METHOD_COMPONENTS[[key]]
            make_descriptor(
                backend_name,
                daily_adj,
                function() {
                    EpwMorphBackend$new(
                        name = backend_name,
                        label = sprintf("Daily %s temperature EPW", key),
                        methods = c(tdb = component),
                        method_choices = component,
                        rules = data.table::copy(
                            EPW_MORPH_DAILY_ADJUSTMENT_RULES
                        ),
                        requires_reference = TRUE,
                        pipeline = daily_adjustment__pipeline(key)
                    )
                }
            )
        }),
        unname(DAILY_ADJUSTMENT_BACKENDS)
    )

    descriptors <- c(builtins, daily_adj_descriptors)
    assign("descriptors", descriptors, envir = WEATHER_METHOD_CACHE)
    descriptors
}
# }}}

# Construct all built-in EpwMorphBackend instances from the unified backend
# descriptor table.
# weather_method__build_default_backends {{{
weather_method__build_default_backends <- function() {
    descriptors <- weather_method__backend_descriptors()
    lapply(descriptors, function(desc) desc$build_backend())
}
# }}}

# Resolve one backend name from a recipe, transform, recipe spec, backend
# object, or character identifier (backend or registered recipe name).
# weather_method__backend_name {{{
weather_method__backend_name <- function(x) {
    if (inherits(x, "epw_morph_recipe")) {
        return(tolower(x$backend))
    }
    if (S7::S7_inherits(x, WeatherRecipeSpec)) {
        return(tolower(x@backend))
    }
    if (S7::S7_inherits(x, WeatherTransformSpec)) {
        entry <- weather_method__catalog()[[x@recipe]]
        if (!is.null(entry)) {
            return(tolower(entry$backend))
        }
        return(tolower(
            recipe__get(x@recipe, version = x@recipe_version)@backend
        ))
    }
    if (inherits(x, "EpwMorphBackend")) {
        return(tolower(x$name))
    }
    if (checkmate::test_string(x, min.chars = 1L)) {
        key <- tolower(x)
        if (key %in% names(weather_method__backend_descriptors())) {
            return(key)
        }
        entry <- weather_method__catalog()[[key]]
        if (!is.null(entry)) {
            return(tolower(entry$backend))
        }
        return(key)
    }
    NULL
}
# }}}

# Look up the built-in backend descriptor for a recipe, transform, spec,
# backend, or name. Returns NULL for custom user-registered backends.
# weather_method__backend_descriptor {{{
weather_method__backend_descriptor <- function(x) {
    backend <- weather_method__backend_name(x)
    if (is.null(backend)) {
        return(NULL)
    }
    weather_method__backend_descriptors()[[backend]]
}
# }}}

# Return contract hooks and capability flags for any built-in or custom
# backend, falling back to the cached custom-backend default family.
# weather_method__backend_hooks {{{
weather_method__backend_hooks <- function(x) {
    desc <- weather_method__backend_descriptor(x)
    if (!is.null(desc)) {
        return(desc)
    }
    if (
        !exists(
            "custom_family",
            envir = WEATHER_METHOD_CACHE,
            inherits = FALSE
        )
    ) {
        custom_options <- function(options) {
            if (is.null(options)) {
                return(list())
            }
            if (!is.list(options)) {
                cli::cli_abort("Custom backend `options` must be a named list.")
            }
            options
        }
        family <- weather_method__standard_family(custom_options)
        family$resolve_public_options <- function(
            recipe_spec,
            profile,
            options
        ) {
            checkmate::assert_list(options, names = "unique")
            custom_options(options)
        }
        assign("custom_family", family, envir = WEATHER_METHOD_CACHE)
    }
    get("custom_family", envir = WEATHER_METHOD_CACHE, inherits = FALSE)
}
# }}}

# Return the complete capability-flag list for any built-in or custom method.
# weather_method__capabilities {{{
weather_method__capabilities <- function(x) {
    weather_method__backend_hooks(x)$capabilities
}
# }}}

# Query one named capability flag on a recipe, transform, spec, or backend.
# weather_method__capability {{{
weather_method__capability <- function(x, flag) {
    capabilities <- weather_method__capabilities(x)
    if (!flag %in% names(capabilities)) {
        cli::cli_abort("Unknown method capability flag: {.val {flag}}.")
    }
    capabilities[[flag]]
}
# }}}

# Return the allowed backend profiles declared by a built-in backend, or
# "default" for custom user-registered backends.
# weather_method__allowed_profiles {{{
weather_method__allowed_profiles <- function(backend) {
    weather_method__backend_hooks(backend)$allowed_profiles()
}
# }}}

# Validate and normalize one backend profile using the descriptor's profile contract.
# weather_method__resolve_profile {{{
weather_method__resolve_profile <- function(
    backend,
    profile = NULL,
    hooks = weather_method__backend_hooks(backend)
) {
    allowed <- hooks$allowed_profiles()
    if (is.null(profile)) {
        return(hooks$default_profile)
    }
    if (length(allowed) == 1L && identical(allowed, "default")) {
        if (!identical(profile, "default")) {
            cli::cli_abort(
                "EPW morphing backend {.val {backend}} only supports {.val default} profile metadata."
            )
        }
        return("default")
    }
    checkmate::assert_choice(profile, allowed)
    tolower(profile)
}
# }}}

# Build one complete daily bias-adjustment temperature recipe specification.
# Only the signal component and backend identifier vary; the EPW adapter stays fixed.
# recipe__daily_adjustment_spec {{{
recipe__daily_adjustment_spec <- function(key) {
    method_name <- DAILY_ADJUSTMENT_METHOD_COMPONENTS[[key]]
    signal <- component__get("signal", method_name)
    profile <- signal@metadata$signal_profiles$tas
    pipeline <- daily_adjustment__pipeline(key)
    transform_evidence <- if (identical(profile$evidence, "experimental")) {
        "experimental"
    } else {
        "adapted_publication"
    }
    inputs <- c(
        list(weather_template = weather__epw_template_requirement()),
        signal__three_role_requirements(
            "tas",
            frequencies = "day",
            calendars = CF_TIME_CALENDARS
        )
    )
    recipe__spec(
        name = paste0(method_name, "_temperature"),
        label = paste(signal@label, "temperature EPW"),
        method = method_name,
        signal_component = method_name,
        backend = DAILY_ADJUSTMENT_BACKENDS[[key]],
        implementation = "pipeline",
        source = list(
            type = transform_evidence,
            citation = signal@label,
            signal_evidence = profile$evidence,
            references = profile$references
        ),
        required_inputs = inputs,
        calendar_policy = "cf_annual_phase_365",
        components = pipeline__records(pipeline),
        policy_profiles = c(harmonized = "default"),
        physical_policies = c(harmonized = "preserve_specific_humidity"),
        default_policy = "harmonized",
        output_type = "representative_year",
        stochastic = FALSE,
        diagnostics = c(
            "daily_target_closure",
            "humidity_closure",
            "physical_bounds"
        ),
        provenance = c(
            "weather_method",
            "input_periods",
            "calendar_mapping",
            "signal_settings",
            "physical_policy"
        ),
        status = "experimental",
        # Version 2 rejects plans created before per-plan observation isolation.
        version = 2L
    )
}
# }}}

# Return the eight built-in daily bias-adjustment temperature recipe specs.
# recipe__daily_adjustment_specs {{{
recipe__daily_adjustment_specs <- function() {
    keys <- paste0(unname(DAILY_ADJUSTMENT_METHOD_COMPONENTS), "_temperature")
    stats::setNames(lapply(keys, recipe__get), keys)
}
# }}}

# Declare the unified built-in method catalog combining each selectable public
# (scale, method, reconstruction, statistical_grouping) tuple with its canonical
# recipe identifier, backend link, and lazy WeatherRecipeSpec builder.
# weather_method__catalog {{{
weather_method__catalog <- function() {
    if (
        exists(
            "catalog",
            envir = WEATHER_METHOD_CACHE,
            inherits = FALSE
        )
    ) {
        return(get(
            "catalog",
            envir = WEATHER_METHOD_CACHE,
            inherits = FALSE
        ))
    }
    daily_adj_entries <- lapply(
        names(DAILY_ADJUSTMENT_METHOD_COMPONENTS),
        function(key) {
            force(key)
            meta <- WEATHER_METHOD_DAILY_ADJUSTMENT_CATALOG[[key]]
            method_name <- DAILY_ADJUSTMENT_METHOD_COMPONENTS[[key]]
            list(
                scale = "daily",
                method = meta$public_method,
                reconstruction = "daily_temperature_projection",
                default_reconstruction = TRUE,
                statistical_grouping = meta$statistical_grouping,
                recipe = paste0(method_name, "_temperature"),
                backend = DAILY_ADJUSTMENT_BACKENDS[[key]],
                build_spec = function() recipe__daily_adjustment_spec(key)
            )
        }
    )
    entries <- c(
        list(
            list(
                scale = "monthly",
                method = "original_morphing",
                reconstruction = "original_morphing_field_equations",
                default_reconstruction = TRUE,
                statistical_grouping = "calendar_month",
                recipe = "original_morphing_monthly",
                backend = "original_morphing",
                build_spec = function() {
                    recipe__spec(
                        name = "original_morphing_monthly",
                        label = "Original monthly morphing",
                        method = "original_morphing_monthly",
                        method_version = 2L,
                        backend = "original_morphing",
                        implementation = "backend",
                        source = list(
                            type = "published",
                            citation = paste(
                                "Belcher, Hacker, and Powell (2005),",
                                "Constructing design weather data for future climates"
                            ),
                            references = "https://doi.org/10.1191/0143624405bt112oa",
                            equation_note = paste(
                                "Dry-bulb temperature uses the published combined",
                                "transformation: monthly mean change plus the change",
                                "in average daily temperature range derived from tasmax",
                                "and tasmin. The EPW denominator is its monthly average",
                                "daily maximum minus average daily minimum."
                            )
                        ),
                        required_inputs = recipe__monthly_inputs(
                            enhanced = FALSE
                        ),
                        calendar_policy = "monthly_gregorian",
                        target_calendar = "epw_365_day",
                        policy_profiles = c(paper_faithful = "legacy"),
                        physical_policies = c(
                            paper_faithful = "legacy_independent_fields"
                        ),
                        default_policy = "paper_faithful",
                        diagnostics = c(
                            "monthly_target_closure",
                            "physical_bounds"
                        ),
                        provenance = c(
                            "source_method",
                            "backend_profile",
                            "input_periods"
                        ),
                        status = "production",
                        version = 2L
                    )
                }
            ),
            list(
                scale = "monthly",
                method = "epwshiftr",
                reconstruction = "enhanced_field_equations",
                default_reconstruction = TRUE,
                statistical_grouping = "calendar_month",
                recipe = "epwshiftr_monthly",
                backend = "original_morphing",
                build_spec = function() {
                    enhanced_inputs <- recipe__monthly_inputs(enhanced = TRUE)
                    recipe__spec(
                        name = "epwshiftr_monthly",
                        label = "Enhanced epwshiftr monthly morphing",
                        method = "epwshiftr_monthly",
                        # Version 4 invalidates pre-huss_delta-fix v3 HUSS morphing caches.
                        method_version = 4L,
                        backend = "original_morphing",
                        implementation = "backend",
                        source = list(
                            type = "package_method",
                            citation = "epwshiftr enhanced Belcher workflow",
                            references = c(
                                "https://doi.org/10.1191/0143624405bt112oa",
                                "https://github.com/ideas-lab-nus/epwshiftr/pull/126"
                            ),
                            equation_note = paste(
                                "Invalid stretch factors use the recorded additive shift.",
                                "Neutral multipliers support cyclic interpolation next to",
                                "fallback months; fallback rows retain shift arithmetic.",
                                "Cyclic factors follow the representative month/day/hour",
                                "calendar independently of historical source-year labels."
                            )
                        ),
                        required_inputs = enhanced_inputs[
                            c("weather_template", "model_future")
                        ],
                        optional_inputs = enhanced_inputs[
                            "model_historical"
                        ],
                        calendar_policy = "monthly_gregorian",
                        target_calendar = "epw_365_day",
                        policy_profiles = c(harmonized = "enhanced"),
                        physical_policies = c(
                            harmonized = "monthly_harmonized"
                        ),
                        default_policy = "harmonized",
                        diagnostics = c(
                            "monthly_target_closure",
                            "humidity_closure",
                            "radiation_closure",
                            "physical_bounds"
                        ),
                        provenance = c(
                            "source_method",
                            "backend_profile",
                            "input_periods",
                            "physical_policies"
                        ),
                        status = "production",
                        version = 4L
                    )
                }
            ),
            list(
                scale = "monthly",
                method = "bws_btws",
                reconstruction = "bws_btws_weather",
                default_reconstruction = TRUE,
                statistical_grouping = "calendar_month",
                recipe = "bws_btws_monthly",
                backend = "bws_btws_monthly",
                build_spec = function() {
                    recipe__spec(
                        name = "bws_btws_monthly",
                        label = "BWS and BTWS monthly weather morphing",
                        method = "bws_btws_monthly",
                        backend = "bws_btws_monthly",
                        implementation = "backend",
                        source = list(
                            type = "adapted_publication",
                            citation = paste(
                                "Eames et al. (2024) bounded weather stretch for cloud",
                                "cover and global solar radiation plus bounded",
                                "temperature weighted stretch using monthly UKCP18",
                                "change factors"
                            ),
                            references = c(
                                "https://doi.org/10.1177/01436244231218861",
                                "https://github.com/ideas-lab-nus/epwshiftr/issues/152"
                            ),
                            equation_note = paste(
                                "The published BWS equations (7)-(8) transform cloud",
                                "cover and global solar radiation; equations (9)-(16)",
                                "transform daily temperature mean and extrema.",
                                "Where the paper does not publish solver code, epwshiftr",
                                "uses deterministic bisection to retain the largest",
                                "admissible m or n in [0, 1]."
                            ),
                            signal_note = paste(
                                "The paper obtains monthly factors from UKCP18.",
                                "epwshiftr derives matching change factors from monthly",
                                "CMIP6 tas, tasmin, tasmax, rsds, and clt;",
                                "it does not apply daily-varying change factors."
                            ),
                            implementation_note = paste(
                                "The BWS kernel retains zero and upper-bound states.",
                                "For EPW cloud cover, the paper's normalized bounded",
                                "equation is applied on the equivalent 0-10 tenths scale.",
                                "If a CMIP6 change requests a mean outside the interval",
                                "attainable while preserving those endpoints, epwshiftr",
                                "uses the nearest attainable mean and records both targets,",
                                "the bounds, source means, and adjustment reason.",
                                "The unified physical layer closes humidity, diffuse and",
                                "direct radiation after all method candidates are formed."
                            )
                        ),
                        required_inputs = recipe__role_inputs(
                            "mon",
                            c("tas", "tasmin", "tasmax", "rsds", "clt")
                        ),
                        calendar_policy = "cf_calendar_month_to_epw_365",
                        target_calendar = "epw_365_day",
                        policy_profiles = c(harmonized = "default"),
                        physical_policies = c(harmonized = "bws_btws_weather"),
                        default_policy = "harmonized",
                        diagnostics = c(
                            "monthly_temperature_radiation_cloud_changes",
                            "daily_extrema_closure",
                            "btws_scale_and_exponents",
                            "bws_scale_and_exponents",
                            "bws_target_adjustment",
                            "mean_shift_fallback",
                            "humidity_closure",
                            "shortwave_closure",
                            "day_boundary_jump"
                        ),
                        provenance = c(
                            "source_method",
                            "input_periods",
                            "calendar_mapping",
                            "equation_interpretation",
                            "adaptation_boundary",
                            "physical_policies"
                        ),
                        status = "experimental"
                    )
                }
            ),
            list(
                scale = "daily",
                method = "epwshiftr",
                reconstruction = "power",
                default_reconstruction = TRUE,
                statistical_grouping = "circular_daily_climatology",
                recipe = "epwshiftr_daily_power",
                backend = "daily_temperature",
                build_spec = function() {
                    recipe__spec(
                        name = "epwshiftr_daily_power",
                        label = "Daily full-variable morphing (POWER)",
                        method = "daily_temperature_delta",
                        method_version = 2L,
                        signal_component = "daily_temperature_delta",
                        backend = "daily_temperature",
                        implementation = "pipeline",
                        source = list(
                            type = "package_method",
                            citation = paste(
                                "Calendar-neutral daily climatological morphing with",
                                "a monotone bounded power temperature transfer and full",
                                "EPW thermodynamic and radiative closure"
                            ),
                            references = c(
                                "https://doi.org/10.1016/j.dib.2025.111667",
                                "https://github.com/ideas-lab-nus/epwshiftr/pull/141"
                            )
                        ),
                        required_inputs = recipe__daily_full_inputs(
                            btws = FALSE
                        ),
                        calendar_policy = "cf_annual_phase_365",
                        components = pipeline__records(
                            daily__temperature_pipeline()
                        ),
                        policy_profiles = c(harmonized = "default"),
                        physical_policies = c(
                            harmonized = "daily_harmonized"
                        ),
                        default_policy = "harmonized",
                        diagnostics = c(
                            "daily_target_closure",
                            "daily_extrema_closure",
                            "humidity_closure",
                            "day_boundary_jump",
                            "fallback_status"
                        ),
                        provenance = c(
                            "source_method",
                            "backend_profile",
                            "input_periods",
                            "calendar_mapping",
                            "component_names",
                            "physical_policies"
                        ),
                        status = "experimental"
                    )
                }
            ),
            list(
                scale = "daily",
                method = "epwshiftr",
                reconstruction = "btws",
                default_reconstruction = FALSE,
                statistical_grouping = "circular_daily_climatology",
                recipe = "epwshiftr_daily_btws",
                backend = "daily_temperature_btws",
                build_spec = function() {
                    recipe__spec(
                        name = "epwshiftr_daily_btws",
                        label = "Daily full-variable morphing (BTWS)",
                        method = "daily_temperature_delta",
                        method_version = 2L,
                        signal_component = "daily_temperature_delta",
                        backend = "daily_temperature_btws",
                        implementation = "pipeline",
                        source = list(
                            type = "package_method",
                            citation = paste(
                                "Calendar-neutral daily CMIP6 full-variable morphing",
                                "combined with the hourly bounded temperature weighted",
                                "stretch from Eames et al. (2024)"
                            ),
                            references = c(
                                "https://github.com/ideas-lab-nus/epwshiftr/pull/141",
                                "https://doi.org/10.1177/01436244231218861"
                            ),
                            equation_note = paste(
                                "Equations (7)-(16) are used for the hourly projection.",
                                "Where the paper does not publish solver code, epwshiftr",
                                "uses deterministic bisection to retain the largest",
                                "admissible m or n in [0, 1]."
                            ),
                            signal_note = paste(
                                "Eames et al. use monthly UKCP18 change factors, not daily",
                                "CMIP6 series. This recipe supplies epwshiftr daily CMIP6",
                                "targets to the published hourly reconstruction component."
                            )
                        ),
                        required_inputs = recipe__daily_full_inputs(
                            btws = TRUE
                        ),
                        calendar_policy = "cf_annual_phase_365",
                        components = pipeline__records(
                            daily__temperature_pipeline("btws")
                        ),
                        policy_profiles = c(harmonized = "default"),
                        physical_policies = c(
                            harmonized = "daily_harmonized"
                        ),
                        default_policy = "harmonized",
                        diagnostics = c(
                            "daily_target_closure",
                            "daily_extrema_closure",
                            "btws_scale_and_exponents",
                            "mean_shift_fallback",
                            "humidity_closure",
                            "day_boundary_jump"
                        ),
                        provenance = c(
                            "source_methods",
                            "backend_profile",
                            "input_periods",
                            "calendar_mapping",
                            "component_names",
                            "equation_interpretation",
                            "physical_policies"
                        ),
                        status = "experimental"
                    )
                }
            ),
            list(
                scale = "daily",
                method = "ek",
                reconstruction = "ek_hourly_transform",
                default_reconstruction = TRUE,
                statistical_grouping = "calendar_neutral_day",
                recipe = "ek_daily_factors",
                backend = "ek_daily_temperature",
                build_spec = function() {
                    recipe__spec(
                        name = "ek_daily_factors",
                        label = "Ek daily temperature change factors",
                        method = "ek_daily_factors",
                        backend = "ek_daily_temperature",
                        implementation = "backend",
                        source = list(
                            type = "reconstructed_publication",
                            citation = paste(
                                "Ek et al. (2018), Future weather files to support",
                                "climate resilient building design in Vancouver"
                            ),
                            references = paste0(
                                "https://dspace.library.uvic.ca/items/",
                                "5e8e6684-c704-4d2e-8480-2c81bdbafde9"
                            ),
                            equation_note = paste(
                                "Temperature mean is reconstructed as",
                                "(tasmin + tasmax) / 2. The anomaly multiplier is the",
                                "relative DTR change so zero climate change is an",
                                "identity and equation (5) closes on the stated daily",
                                "mean and variance behavior."
                            ),
                            ambiguity_note = paste(
                                "Equation (2), equation (5), and the accompanying",
                                "variance text are not fully self-consistent, and the",
                                "original Matlab implementation is unavailable.",
                                "The selected interpretation follows the temperature",
                                "inputs in Table 2 and the Belcher combined transform."
                            ),
                            implementation_note = paste(
                                "This recipe implements dry-bulb temperature only.",
                                "The publication's wind and cloud prose conflicts with",
                                "Table 2, so unsupported variables are not invented."
                            )
                        ),
                        required_inputs = recipe__role_inputs(
                            "day",
                            c("tasmin", "tasmax")
                        ),
                        calendar_policy = "cf_yearly_linear_to_epw_365",
                        target_calendar = "epw_365_day",
                        policy_profiles = c(
                            paper_faithful = "default",
                            harmonized = "default"
                        ),
                        physical_policies = c(
                            paper_faithful = "preserve_humidity_fields",
                            harmonized = "preserve_specific_humidity"
                        ),
                        default_policy = "paper_faithful",
                        diagnostics = c(
                            "daily_mean_closure",
                            "daily_dtr_closure",
                            "zero_historical_dtr_fallback",
                            "day_boundary_jump",
                            "temperature_humidity_consistency"
                        ),
                        provenance = c(
                            "source_method",
                            "input_periods",
                            "calendar_mapping",
                            "equation_interpretation",
                            "unsupported_variables",
                            "physical_policy"
                        ),
                        status = "experimental"
                    )
                }
            ),
            list(
                scale = "daily",
                method = "qm_morphing",
                reconstruction = "daily_additive_application",
                default_reconstruction = TRUE,
                statistical_grouping = "calendar_month_distribution",
                recipe = "quantile_mapping_morphing_daily",
                backend = "quantile_mapping_morphing",
                build_spec = function() {
                    recipe__spec(
                        name = "quantile_mapping_morphing_daily",
                        label = "Quantile-mapping morphing for daily temperature",
                        method = "quantile_mapping_morphing_daily",
                        backend = "quantile_mapping_morphing",
                        implementation = "backend",
                        source = list(
                            type = "published",
                            citation = paste(
                                "Arima et al. (2024), Development of Future Weather",
                                "Data Using the Quantile Mapping Technique and its",
                                "Application in Japan"
                            ),
                            references = c(
                                "https://doi.org/10.69357/asim2024.1178",
                                paste0(
                                    "https://doi.org/10.18948/",
                                    "shasetaikai.2024.5.0_85"
                                )
                            ),
                            implementation_note = paste(
                                "This recipe implements additive dry-bulb temperature",
                                "for one model-specific case. Multi-model percentile",
                                "averaging and non-temperature variables are separate",
                                "method extensions."
                            ),
                            empirical_cdf_note = paste(
                                "The publications do not identify plotting positions,",
                                "quantile interpolation, or endpoint evaluation.",
                                "epwshiftr uses midpoint ranks, R quantile type 7,",
                                "linear factor interpolation, and endpoint clamping."
                            )
                        ),
                        required_inputs = recipe__role_inputs(
                            "day",
                            "tas",
                            roles = SIGNAL_THREE_INPUT_ROLES
                        ),
                        calendar_policy = "native_calendar_month_distributions",
                        target_calendar = "epw_365_day",
                        policy_profiles = c(
                            paper_faithful = "default",
                            harmonized = "default"
                        ),
                        physical_policies = c(
                            paper_faithful = "preserve_humidity_fields",
                            harmonized = "preserve_specific_humidity"
                        ),
                        default_policy = "paper_faithful",
                        diagnostics = c(
                            "monthly_change_function",
                            "observed_percentile",
                            "percentile_endpoint_clamping",
                            "temperature_humidity_consistency"
                        ),
                        provenance = c(
                            "source_method",
                            "input_periods",
                            "monthly_calendar_grouping",
                            "empirical_cdf_conventions",
                            "smoothing",
                            "physical_policy"
                        ),
                        status = "experimental",
                        # Version 2 rejects plans created before per-plan observation isolation.
                        version = 2L
                    )
                }
            ),
            list(
                scale = "daily",
                method = "sobie_curry",
                reconstruction = "sobie_curry_field_transforms",
                default_reconstruction = TRUE,
                statistical_grouping = "circular_daily_window",
                recipe = "sobie_curry_daily",
                backend = "sobie_curry_daily",
                build_spec = function() {
                    recipe__spec(
                        name = "sobie_curry_daily",
                        label = "Sobie-Curry daily morphing",
                        method = "sobie_curry_daily",
                        backend = "sobie_curry_daily",
                        implementation = "backend",
                        source = list(
                            type = "published",
                            citation = paste(
                                "Sobie and Curry (2025), Dataset of future-shifted",
                                "weather files for Canada using climate projections",
                                "from CMIP6"
                            ),
                            references = "https://doi.org/10.1016/j.dib.2025.111667",
                            equation_note = paste(
                                "Dew-point alpha is implemented as sigma_future /",
                                "sigma_historical - 1 so zero change is an identity,",
                                "consistent with the paper's difference wording.",
                                "Prefers published (huss, ps) inputs when available",
                                "and also accepts native daily hurs paired with ps",
                                "or psl (using sea-level pressure anomalies for",
                                "pressure deltas without converting huss with psl)."
                            )
                        ),
                        required_inputs = recipe__sobie_curry_inputs(),
                        calendar_policy = "cf_annual_phase_365",
                        target_calendar = "epw_365_day",
                        policy_profiles = c(
                            paper_faithful = "default",
                            harmonized = "default"
                        ),
                        physical_policies = c(
                            paper_faithful = "independent_thermodynamic_fields",
                            harmonized = "specific_humidity_delta"
                        ),
                        default_policy = "paper_faithful",
                        min_period_years = 2L,
                        diagnostics = c(
                            "daily_mean_dtr_closure",
                            "dew_point_mean_closure",
                            "zero_denominator_fallback",
                            "independent_thermodynamic_state",
                            "specific_humidity_closure"
                        ),
                        provenance = c(
                            "source_method",
                            "backend_profile",
                            "input_periods",
                            "calendar_mapping",
                            "equation_interpretation",
                            "physical_policy"
                        ),
                        status = "experimental",
                        version = 2L
                    )
                }
            )
        ),
        daily_adj_entries,
        list(
            list(
                scale = "hourly",
                method = "kernel_qdm",
                reconstruction = "direct_model_hourly_mapping",
                default_reconstruction = TRUE,
                statistical_grouping = "centered_three_month_window",
                recipe = "hourly_kernel_qdm",
                backend = "hourly_kernel_qdm",
                build_spec = function() {
                    hourly_kqdm_inputs <- c(
                        list(
                            weather_template = weather__epw_template_requirement(),
                            observed_reference = component__input_requirement(
                                "observed_reference",
                                representations = "series",
                                frequencies = "hour",
                                calendars = CF_TIME_CALENDARS,
                                variable_sets = EPW_MORPH_HOURLY_KQDM_VARIABLES
                            )
                        ),
                        recipe__role_inputs(
                            frequencies = unique(unname(
                                HOURLY_KQDM_MODEL_FREQUENCIES
                            )),
                            variable_sets = EPW_MORPH_HOURLY_KQDM_MODEL_VARIABLES,
                            calendars = CF_TIME_CALENDARS,
                            variable_frequencies = as.list(
                                HOURLY_KQDM_MODEL_FREQUENCIES
                            )
                        )[c("model_historical", "model_future")]
                    )
                    recipe__spec(
                        name = "hourly_kernel_qdm",
                        label = "Hourly kernel QDM multi-year future weather",
                        method = "kernel_quantile_delta_mapping_hourly",
                        signal_component = "kernel_quantile_delta_mapping_hourly",
                        backend = "hourly_kernel_qdm",
                        implementation = "pipeline",
                        source = list(
                            type = "adapted_publication",
                            citation = paste(
                                "Wang et al. (2023), Climate data for building",
                                "simulations in EnergyPlus"
                            ),
                            references = c(
                                "https://doi.org/10.1038/s41467-023-41458-5",
                                "https://doi.org/10.1175/JCLI-D-14-00754.1"
                            ),
                            implementation_note = paste(
                                "CMIP6 3hrPt states and 3hr radiation means are",
                                "reconstructed to an hourly lattice before kernel-density QDM. Numerical KDE",
                                "and tail defaults not stated by the publication remain",
                                "explicit experimental settings."
                            )
                        ),
                        required_inputs = hourly_kqdm_inputs,
                        calendar_policy = "native_cf_hourly_to_epw_365",
                        components = pipeline__records(
                            hourly_kqdm__pipeline()
                        ),
                        policy_profiles = c(harmonized = "default"),
                        physical_policies = c(
                            harmonized = "absolute_model_fields"
                        ),
                        default_policy = "harmonized",
                        output_type = "multi_year",
                        min_period_years = 2L,
                        diagnostics = c(
                            "hourly_interpolation",
                            "calendar_completeness",
                            "kernel_qdm_distribution",
                            "physical_bounds",
                            "humidity_closure",
                            "radiation_closure"
                        ),
                        provenance = c(
                            "source_method",
                            "input_periods",
                            "temporal_interpolation",
                            "calendar_mapping",
                            "signal_settings",
                            "component_names",
                            "physical_policies",
                            "source_weather_years"
                        ),
                        status = "experimental",
                        # Version 2 rejects plans created before per-plan observation isolation.
                        version = 2L
                    )
                }
            )
        )
    )
    names(entries) <- vapply(entries, `[[`, character(1L), "recipe")
    assign("catalog", entries, envir = WEATHER_METHOD_CACHE)
    entries
}
# }}}

# Project public (scale, method, reconstruction) selection records directly
# from the unified built-in method catalog.
# weather_method__transform_records {{{
weather_method__transform_records <- function() {
    if (
        exists(
            "records",
            envir = WEATHER_METHOD_CACHE,
            inherits = FALSE
        )
    ) {
        return(get(
            "records",
            envir = WEATHER_METHOD_CACHE,
            inherits = FALSE
        ))
    }
    catalog <- weather_method__catalog()
    keys <- vapply(
        catalog,
        function(entry) paste(entry$scale, entry$method, sep = "/"),
        character(1L)
    )
    unique_keys <- unique(keys)
    records <- lapply(unique_keys, function(key) {
        group <- catalog[which(keys == key)]
        first <- group[[1L]]
        reconstructions <- vapply(
            group,
            `[[`,
            character(1L),
            "reconstruction"
        )
        recipes <- vapply(group, `[[`, character(1L), "recipe")
        defaults <- vapply(
            group,
            function(entry) isTRUE(entry$default_reconstruction),
            logical(1L)
        )
        default_reconstruction <- reconstructions[which(defaults)[[1L]]]
        labels <- unname(WEATHER_METHOD_RECONSTRUCTION_LABELS[reconstructions])
        list(
            scale = first$scale,
            method = first$method,
            recipe = if (length(recipes) > 1L) {
                stats::setNames(unname(recipes), reconstructions)
            } else {
                unname(recipes)
            },
            reconstructions = unname(reconstructions),
            default_reconstruction = unname(default_reconstruction),
            statistical_grouping = first$statistical_grouping,
            reconstruction_labels = stats::setNames(labels, reconstructions)
        )
    })
    assign("records", records, envir = WEATHER_METHOD_CACHE)
    records
}
# }}}

# Resolve the output calendar declared by a recipe. Backend recipes state this
# contract directly, while componentized recipes inherit it from their output
# component unless an explicit recipe-level contract takes precedence.
# recipe__target_calendar {{{
recipe__target_calendar <- function(spec) {
    if (length(spec@target_calendar)) {
        return(spec@target_calendar)
    }
    if (!identical(spec@implementation, "pipeline")) {
        return(character())
    }
    component <- component__get("output", spec@components$output)
    target_calendar <- component@metadata$target_calendar
    if (is.null(target_calendar)) {
        return(character())
    }
    checkmate::assert_string(target_calendar, pattern = "^[a-z][a-z0-9_]*$")
    target_calendar
}
# }}}

# Verify that a catalog entry resolves to an available backend and, for a
# pipeline method, to the same executable component sequence as that backend.
# recipe__validate_registration {{{
recipe__validate_registration <- function(spec) {
    if (!S7::S7_inherits(spec, WeatherRecipeSpec)) {
        cli::cli_abort("{.arg spec} must be a WeatherRecipeSpec object.")
    }
    if (!is.null(spec@signal_component)) {
        component__get("signal", spec@signal_component)
    }
    backend <- epw_morph_backend(spec@backend)
    allowed_profiles <- weather_method__allowed_profiles(spec@backend)
    invalid <- setdiff(unname(spec@policy_profiles), allowed_profiles)
    if (length(invalid)) {
        cli::cli_abort(
            "Recipe {.val {spec@name}} uses unsupported backend profile(s): {.val {invalid}}."
        )
    }
    pipeline <- backend$component_pipeline()
    if (identical(spec@implementation, "pipeline")) {
        if (is.null(pipeline)) {
            cli::cli_abort(
                "Recipe {.val {spec@name}} declares a component pipeline but backend {.val {spec@backend}} does not provide one."
            )
        }
        if (!identical(pipeline__records(pipeline), spec@components)) {
            cli::cli_abort(
                "Recipe {.val {spec@name}} components do not match backend {.val {spec@backend}}."
            )
        }
        components <- lapply(WEATHER_COMPONENT_STAGES, function(stage) {
            component__get(stage, spec@components[[stage]])
        })
        for (index in seq_len(length(components) - 1L)) {
            component__assert_compatible(
                components[[index]],
                components[[index + 1L]]
            )
        }
    } else if (!is.null(pipeline)) {
        cli::cli_abort(
            "Recipe {.val {spec@name}} uses implementation `backend` but backend {.val {spec@backend}} provides a component pipeline."
        )
    }
    invisible(spec)
}
# }}}

# Retrieve one built-in recipe specification directly from the unified catalog
# cache and optionally enforce its persisted definition version.
# recipe__get {{{
recipe__get <- function(name, version = NULL) {
    checkmate::assert_string(name, pattern = "^[a-z][a-z0-9_]*$")
    entry <- weather_method__catalog()[[name]]
    if (is.null(entry)) {
        cli::cli_abort("Unknown future-weather recipe: {.val {name}}.")
    }
    cache_key <- paste0("spec::", name)
    if (exists(cache_key, envir = WEATHER_METHOD_CACHE, inherits = FALSE)) {
        spec <- get(cache_key, envir = WEATHER_METHOD_CACHE, inherits = FALSE)
    } else {
        if (
            !isTRUE(get0(
                "components_registered",
                envir = WEATHER_METHOD_CACHE,
                inherits = FALSE
            ))
        ) {
            recipe__register_components()
            assign(
                "components_registered",
                TRUE,
                envir = WEATHER_METHOD_CACHE
            )
        }
        spec <- recipe__validate_registration(entry$build_spec())
        assign(cache_key, spec, envir = WEATHER_METHOD_CACHE)
    }
    if (!is.null(version)) {
        checkmate::assert_count(version, positive = TRUE)
        if (!identical(spec@version, as.integer(version))) {
            cli::cli_abort(
                "Future-weather recipe {.val {name}} requires definition version {spec@version}; persisted version is {as.integer(version)}."
            )
        }
    }
    spec
}
# }}}

# Resolve a catalog recipe and its explicit execution policy without changing
# unregistered custom-backend recipe behavior.
# recipe__resolve {{{
recipe__resolve <- function(name, policy = NULL, version = NULL) {
    checkmate::assert_string(name, min.chars = 1L)
    key <- tolower(name)
    if (!key %in% names(weather_method__catalog())) {
        return(NULL)
    }
    spec <- recipe__get(key, version = version)
    if (is.null(policy)) {
        policy <- spec@default_policy
    }
    checkmate::assert_choice(policy, names(spec@policy_profiles))
    list(
        spec = spec,
        policy = policy,
        profile = unname(spec@policy_profiles[[policy]])
    )
}
# }}}

# Abort with the complete role diagnostics so queued and foreground execution
# enforce the same catalog recipe contract.
# recipe__validate_inputs {{{
recipe__validate_inputs <- function(
    spec,
    inputs,
    required_inputs = spec@required_inputs,
    optional_inputs = spec@optional_inputs
) {
    errors <- weather__input_requirement_errors(
        required_inputs,
        optional_inputs,
        inputs
    )
    if (length(errors)) {
        cli::cli_abort(c(
            "Future-weather recipe {.val {spec@name}} input requirements are not satisfied.",
            stats::setNames(errors, rep("x", length(errors)))
        ))
    }
    invisible(inputs)
}
# }}}

# Return inspectable catalog metadata for all built-in recipes without exposing
# backend runners or component functions.
#' @noRd
# epw_morph_recipes {{{
epw_morph_recipes <- function() {
    names <- sort(names(weather_method__catalog()))
    specs <- lapply(names, recipe__get)
    target_calendars <- vapply(
        specs,
        function(spec) {
            cal <- recipe__target_calendar(spec)
            if (length(cal)) cal else NA_character_
        },
        character(1L)
    )
    data.table::data.table(
        name = vapply(specs, function(s) s@name, character(1L)),
        version = vapply(specs, function(s) s@version, integer(1L)),
        label = vapply(specs, function(s) s@label, character(1L)),
        method = vapply(specs, function(s) s@method, character(1L)),
        backend = vapply(specs, function(s) s@backend, character(1L)),
        implementation = vapply(
            specs,
            function(s) s@implementation,
            character(1L)
        ),
        default_policy = vapply(
            specs,
            function(s) s@default_policy,
            character(1L)
        ),
        policies = lapply(specs, function(s) names(s@policy_profiles)),
        physical_policies = lapply(specs, function(s) s@physical_policies),
        calendar_policy = vapply(
            specs,
            function(s) s@calendar_policy,
            character(1L)
        ),
        target_calendar = target_calendars,
        output_type = vapply(specs, function(s) s@output_type, character(1L)),
        stochastic = vapply(specs, function(s) s@stochastic, logical(1L)),
        status = vapply(specs, function(s) s@status, character(1L)),
        source = lapply(specs, function(s) s@source),
        required_inputs = lapply(specs, function(s) {
            lapply(s@required_inputs, component__input_requirement_record)
        }),
        optional_inputs = lapply(specs, function(s) {
            lapply(s@optional_inputs, component__input_requirement_record)
        }),
        components = lapply(specs, function(s) s@components),
        diagnostics = lapply(specs, function(s) s@diagnostics),
        provenance = lapply(specs, function(s) s@provenance)
    )
}
# }}}

# vim: fdm=marker :
