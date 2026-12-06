test_that("R6 EPW morphing backends can be looked up, registered, and selected", {
    expect_true("original_morphing" %in% epw_morph_backends())
    expect_true("original_morphing_absolute" %in% epw_morph_backends())
    expect_false("original_morphing_change_factor" %in% epw_morph_backends())

    original_morphing <- epw_morph_backend("original_morphing")
    expect_true(inherits(original_morphing, "EpwMorphBackend"))
    expect_false(original_morphing$requires_reference)
    expect_true(original_morphing$accepts_reference)
    expect_equal(
        original_morphing$required_variables(),
        c("tas", "hurs", "psl", "rlds", "rsds", "sfcWind", "clt", "pr")
    )
    expect_equal(
        epw_morph_variables(original_morphing),
        epw_morph_variables("recommended")
    )
    expect_equal(
        epw_morph_variables("original_morphing"),
        epw_morph_variables("recommended")
    )
    expect_equal(
        original_morphing$validate_methods(c(tdb = "shift"))[["tdb"]],
        "shift"
    )
    expect_false(morpher__recipe_requires_reference(epw_morph_recipe(
        "original_morphing"
    )))
    expect_true(morpher__recipe_accepts_reference(epw_morph_recipe(
        "original_morphing"
    )))
    if (
        exists(
            "original_morphing_absolute",
            envir = EPW_MORPH_BACKEND_WARNINGS,
            inherits = FALSE
        )
    ) {
        rm("original_morphing_absolute", envir = EPW_MORPH_BACKEND_WARNINGS)
    }
    expect_warning(
        legacy <- epw_morph_backend("original_morphing_absolute"),
        "legacy absolute-target"
    )
    expect_false(legacy$requires_reference)
    expect_false(legacy$accepts_reference)
    expect_false(morpher__recipe_requires_reference(epw_morph_recipe(
        "original_morphing_absolute"
    )))
    expect_error(epw_morph_backend("missing-backend"), "Unknown")
    expect_error(
        epw_morph_register_backend("not-a-backend", list()),
        "EpwMorphBackend"
    )

    backend_name <- paste0("testbackend", Sys.getpid())
    rules <- data.table::data.table(
        step = "dry",
        epw_field = "dry_bulb_temperature",
        variable_id = "tas",
        optional_variable_id = NA_character_,
        method = "offset",
        required = TRUE,
        derived = FALSE,
        method_choices = list(c("offset", "plus_two"))
    )
    runner <- function(context, backend) {
        epw <- context$epw$clone()
        suppressMessages(epw$drop_unit())
        data <- data.table::as.data.table(epw$data())
        offset <- if (identical(context$recipe$methods[["dry"]], "plus_two")) {
            2
        } else {
            1
        }
        data[, `:=`(
            dry_bulb_temperature = dry_bulb_temperature + offset,
            custom_backend = backend$name
        )]
        epw_morph_result(context, epw = epw, data = data)
    }
    custom <- EpwMorphBackend$new(
        name = backend_name,
        methods = c(dry = "offset"),
        method_choices = c("offset", "plus_two"),
        rules = rules,
        runner = runner
    )
    required_name <- paste0(backend_name, "required")
    required <- EpwMorphBackend$new(
        name = required_name,
        methods = c(dry = "offset"),
        method_choices = c("offset", "plus_two"),
        rules = rules,
        requires_reference = TRUE,
        runner = runner
    )
    expect_true(required$requires_reference)
    expect_true(required$accepts_reference)
    expect_error(
        EpwMorphBackend$new(
            name = paste0(required_name, "invalid"),
            methods = c(dry = "offset"),
            method_choices = "offset",
            rules = rules,
            requires_reference = TRUE,
            accepts_reference = FALSE,
            runner = runner
        ),
        "must also accept"
    )

    epw_morph_register_backend(backend_name, custom, overwrite = TRUE)
    epw_morph_register_backend(required_name, required, overwrite = TRUE)
    expect_identical(epw_morph_backend(backend_name), custom)
    expect_error(
        epw_morph_register_backend(backend_name, custom),
        "already registered"
    )

    recipe <- epw_morph_recipe(
        name = backend_name,
        backend = backend_name,
        methods = c(dry = "plus_two")
    )
    expect_equal(recipe$methods[["dry"]], "plus_two")
    expect_equal(epw_morph_variables(recipe), "tas")
    expect_error(
        epw_morph_recipe(
            name = backend_name,
            backend = backend_name,
            methods = c(dry = "scale")
        ),
        "Unsupported"
    )
    required_recipe <- epw_morph_recipe(
        name = required_name,
        backend = required_name
    )
    expect_true(morpher__recipe_requires_reference(required_recipe))
    expect_true(morpher__recipe_requires_reference(required_recipe))
    context <- morpher__context(
        epw = epw_file_read(get_cache_epw()),
        climate = data.table::data.table(
            time = as.POSIXct("2060-01-01", tz = "UTC"),
            variable_id = "tas",
            period = "2060s",
            year = 2060L,
            lon = 104,
            lat = 1,
            units = "K",
            value = 300
        ),
        recipe = recipe
    )
    result <- morpher__run_context(context)

    expect_s3_class(result, "epw_morph_result")
    expect_equal(unique(result$data$custom_backend), backend_name)
})

test_that("complete default backend registration avoids rebuilding specs", {
    expect_setequal(
        names(morpher__default_backend_specs()),
        EPW_MORPH_BACKEND_DEFAULTS
    )
    registered <- epw_morph_backends()
    expect_true(all(EPW_MORPH_BACKEND_DEFAULTS %in% registered))
    testthat::local_mocked_bindings(
        morpher__default_backend_specs = function() {
            stop("Default backend specifications were rebuilt.")
        },
        .package = "epwshiftr"
    )

    expect_silent(epw_morph_backends())
    expect_silent(epw_morph_backend("original_morphing"))
})

# Exercise the existing backend interface where duplicate rules and overrides
# have distinct validation and update semantics.
test_that("backend rule lookup preserves duplicate steps and isolated results", {
    rules <- data.table::data.table(
        step = c("dry", "fixed", "dry"),
        epw_field = c(
            "dry_bulb_temperature",
            "wind_speed",
            "dew_point_temperature"
        ),
        variable_id = c("tas", "sfcWind", "tas"),
        method = c("offset", "fixed", "offset"),
        required = TRUE,
        method_choices = list(c("offset", "scale"), "fixed", "offset")
    )
    backend <- EpwMorphBackend$new(
        name = "rule_lookup_check",
        methods = c(dry = "offset", absent = "offset"),
        method_choices = c("offset", "scale"),
        rules = rules,
        runner = function(context, backend) context
    )
    original <- backend$rules()
    expect_identical(
        backend$validate_methods(c(dry = "scale")),
        c(dry = "scale", absent = "offset")
    )
    out <- backend$rules_with_methods(c(dry = "scale"))
    expect_identical(out$step, c("dry", "fixed", "dry"))
    expect_identical(out$method, c("scale", "fixed", "scale"))
    expect_equal(backend$rules(), original)
    data.table::set(out, j = "method", value = "changed")
    expect_equal(backend$rules(), original)
    expect_identical(
        backend$validate_methods(c(absent = "scale"))[["absent"]],
        "scale"
    )
    expect_error(backend$validate_methods(c(dry = "invalid")), "Unsupported")
    expect_error(backend$validate_methods(c(unknown = "offset")), "Unknown")
    expect_error(backend$validate_methods(c(dry = NA_character_)))
    expect_identical(backend$validate_methods(character()), backend$methods())
    # Duplicate named overrides retain the original first-name lookup behavior.
    expect_identical(
        backend$rules_with_methods(c(dry = "scale", dry = "offset"))$method,
        c("scale", "fixed", "scale")
    )
})

# Empty rule tables use the same interface and preserve their column types.
test_that("backend rule lookup keeps empty rules and no overrides", {
    backend <- EpwMorphBackend$new(
        name = "empty_rule_lookup_check",
        methods = character(),
        method_choices = character(),
        rules = data.table::data.table(
            step = character(),
            epw_field = character(),
            variable_id = character(),
            method = character(),
            required = logical()
        ),
        runner = function(context, backend) context
    )
    expect_equal(backend$rules_with_methods(), backend$rules())
    expect_identical(backend$rules_with_methods()$method, character())
})

test_that("EpwMorphBackend$print() outputs concise summary and returns self invisibly", {
    backend <- epw_morph_backend("original_morphing")
    out <- capture.output(
        ret <- withVisible(print(backend)),
        type = "message"
    )
    expect_false(ret$visible)
    expect_identical(ret$value, backend)
    expect_true(any(grepl("<EpwMorphBackend>", out, fixed = TRUE)))
    expect_true(any(grepl("original_morphing", out, fixed = TRUE)))
    expect_true(any(grepl("Reference: optional", out, fixed = TRUE)))
    expect_true(any(grepl("Required variables:", out, fixed = TRUE)))

    empty_backend <- EpwMorphBackend$new(
        name = "print_empty_check",
        methods = character(),
        method_choices = character(),
        rules = data.table::data.table(
            step = character(),
            epw_field = character(),
            variable_id = character(),
            method = character(),
            required = logical()
        ),
        runner = function(context, backend) context
    )
    out_empty <- capture.output(print(empty_backend), type = "message")
    expect_true(any(grepl("Execution: runner", out_empty, fixed = TRUE)))
    expect_true(any(grepl("Reference: none", out_empty, fixed = TRUE)))
    expect_false(any(grepl("Required variables:", out_empty, fixed = TRUE)))
})

# vim: fdm=marker :
