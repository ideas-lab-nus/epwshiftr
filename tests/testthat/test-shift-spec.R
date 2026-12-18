# Plan against shared local catalogs; no live ESGF request is needed.
test_local_dependencies(list(
    availability = test_cmip6_availability,
    shift_resolve__cmip6_period_coverage = test_cmip6_period_coverage
))

test_that("shift_request() and shift_site() create inspectable S7 stages", {
    req <- shift_request(
        project = "CMIP6",
        scenarios = "ssp585",
        variables = c("tas", "hurs"),
        frequency = "mon",
        time = 2060L,
        filters = list(table_id = "Amon")
    )
    site <- shift_site(
        "SIN",
        lon = 103.98,
        lat = 1.37,
        label = "singapore",
        epw = "baseline.epw"
    )
    site_from_path <- shift_site(epw = get_cache_epw(), id = "SIN")
    site_from_first_arg <- shift_site(get_cache_epw())
    site_from_epw <- shift_site(epw_file_read(get_cache_epw()))
    site_from_external_epw <- shift_site(test_external_epw(get_cache_epw()))

    expect_true(S7::S7_inherits(req, ShiftRequest))
    expect_true(S7::S7_inherits(site, ShiftSite))
    expect_true(S7::S7_inherits(site, S7::S7_object))
    expect_false(S7::S7_inherits(site, ShiftStage))
    expect_true(S7::S7_inherits(site_from_path, ShiftSite))
    expect_equal(shift_status(req), "new")
    expect_equal(
        req@meta$time,
        c("2060-01-01T00:00:00Z", "2060-12-31T23:59:59Z")
    )
    expect_equal(site_from_path@lon, 103.98)
    expect_equal(site_from_path@lat, 1.37)
    expect_equal(site_from_first_arg@id, "SGP_Singapore.486980_IWEC")
    expect_equal(site_from_first_arg@label, "Singapore")
    expect_equal(site_from_epw@id, "486980")
    expect_equal(site_from_epw@lon, 103.98)
    expect_equal(site_from_epw@lat, 1.37)
    expect_true(inherits(site_from_external_epw@epw, "EpwFile"))
    expect_equal(site_from_external_epw@id, "486980")
    expect_equal(nrow(shift_inspect(req, "diagnostics")), 0L)
    expect_equal(data.table::as.data.table(req)$variables, "tas,hurs")
    expect_true(data.table::as.data.table(site)$has_epw)
})

spec_test__future_plan <- function(
    climate,
    periods = list(`2060s` = 2060L),
    transform = monthly_transform("epwshiftr"),
    site = shift_site(epw = get_cache_epw()),
    store = tempfile("shift-store-"),
    dir = tempfile("future-epw-")
) {
    shift_epw_future(
        sites = site,
        climate = climate,
        periods = periods,
        transform = transform,
        dir = dir,
        control = shift_control(strict = FALSE, dry_run = TRUE),
        store = store
    )@meta$children[[1L]]
}

test_that("shift_request() applies typed ESGF controls and preserves provider facets", {
    req <- shift_request(
        project = "CMIP6",
        variables = "tas",
        filters = list(latest = TRUE, replica = FALSE, table_id = "Amon")
    )
    query <- shift_resolve__as_query(req)

    expect_true(query_param__value(query$latest()))
    expect_false(query_param__value(query$replica()))
    expect_identical(query_param__value(query$params()$table_id), "Amon")

    provider_req <- shift_request(
        project = "cmip6",
        frequency = c("monthly", "daily", "3hr")
    )
    provider_query <- shift_resolve__as_query(provider_req)
    expect_identical(provider_req@meta$project, "cmip6")
    expect_identical(provider_req@meta$frequency, c("monthly", "daily", "3hr"))
    expect_identical(query_param__value(provider_query$project()), "cmip6")
    expect_identical(
        query_param__value(provider_query$frequency()),
        c("monthly", "daily", "3hr")
    )
})

test_that("shift_cmip6() handles positional member and explicit or automatic model selection", {
    positional <- shift_cmip6("BCC-CSM2-MR", "ssp585", "r1i1p1f1")
    expect_identical(positional@model, "BCC-CSM2-MR")
    expect_identical(positional@member, "r1i1p1f1")
    expect_null(positional@n_models)

    default <- shift_cmip6(scenarios = "ssp585")
    bounded <- shift_cmip6(model = 2L, scenarios = "ssp585")
    all_models <- shift_cmip6(model = NULL, scenarios = "ssp585")
    explicit <- shift_cmip6(
        model = c("Model-A", "Model-B"),
        scenarios = "ssp585"
    )

    expect_null(default@model)
    expect_identical(default@n_models, 3L)
    expect_null(bounded@model)
    expect_identical(bounded@n_models, 2L)
    expect_null(all_models@model)
    expect_null(all_models@n_models)
    expect_identical(explicit@model, c("Model-A", "Model-B"))
    expect_null(explicit@n_models)
    expect_error(shift_cmip6(model = 0L, scenarios = "ssp585"))
    expect_error(shift_cmip6(model = 1.5, scenarios = "ssp585"))
})

test_that("Shift scientific labels preserve table policy and partitions", {
    expect_identical(shift_print__format_cmip6_tables(NULL), "auto by variable")
    expect_identical(shift_print__format_cmip6_tables("Amon"), "Amon (forced)")
    expect_identical(
        shift_print__format_cmip6_tables(c(snd = "LImon")),
        "auto by variable · snd=LImon"
    )
    expect_identical(
        shift_print__format_cmip6_frequencies(c(tas = "3hrPt", rsds = "3hr")),
        "tas=3hrPt | rsds=3hr"
    )
    selection <- data.table::data.table(
        source_id = "BCC-CSM2-MR",
        partition_key = "Amon=gn;LImon=gr"
    )
    expect_identical(
        shift_print__format_cmip6_partitions(selection),
        "Amon=gn · LImon=gr"
    )

    roundtrip <- function(climate) {
        encoded <- shift_persist__spec_json(list(
            climate = shift_persist__climate_spec_value(climate)
        ))
        decoded <- jsonlite::fromJSON(encoded, simplifyVector = TRUE)$climate
        shift_persist__climate_from_spec(decoded)
    }

    expect_identical(
        roundtrip(shift_cmip6(
            "BCC-CSM2-MR",
            "ssp585",
            table = c(snd = "LImon")
        ))@table,
        c(snd = "LImon")
    )
    expect_identical(
        roundtrip(shift_cmip6(
            "BCC-CSM2-MR",
            "ssp585",
            frequency = c(tas = "3hrPt", rsds = "3hr")
        ))@frequency,
        c(tas = "3hrPt", rsds = "3hr")
    )
    expect_identical(
        roundtrip(shift_cmip6(model = 2L, scenarios = "ssp585"))@n_models,
        2L
    )
    expect_null(
        roundtrip(shift_cmip6(model = NULL, scenarios = "ssp585"))@n_models
    )
    expect_null(shift_spec__cmip6_request_table_spec(c("3hr", "day")))
    expect_identical(shift_spec__cmip6_request_table_spec("3hr"), "3hr")
})

test_that("target-year vectors expand to independently named periods", {
    periods <- shift_spec__periods_from_input(c(2050, 2080))

    expect_identical(periods$period, c("2050", "2080"))
    expect_identical(periods$year, c(2050L, 2080L))
    expect_error(
        shift_spec__periods_from_input(c(2050, 2050)),
        "duplicated"
    )
})

test_that("weather transforms remain reusable and validate execution references", {
    periods <- epw_morph_periods(reference = 1995L)
    historical <- shift_reference(1995:2014)
    manual <- shift_reference(plan_id = "plan-reference", periods = periods)

    expect_equal(manual@mode, "plan")
    expect_equal(manual@plan_id, "plan-reference")
    expect_error(
        shift_reference(plan_id = character(), periods = periods),
        "length >= 1"
    )
    expect_error(
        shift_reference(
            years = 1995:2014,
            plan_id = "plan-reference",
            periods = periods
        ),
        "periods.*years|years"
    )
    expect_error(
        shift_control(dry_run = TRUE, background = TRUE),
        "dry_run.*background"
    )
    expect_true(shift_control(dry_run = TRUE)@dry_run)
    expect_true(shift_control(background = TRUE)@background)

    transform <- monthly_transform("original_morphing")
    expect_true(S7::S7_inherits(transform, WeatherTransformSpec))
    expect_true(transform__validate_execution_inputs(transform, historical))
    expect_true(transform__validate_execution_inputs(transform, manual))
    expect_error(
        transform__validate_execution_inputs(transform),
        "requires.*reference"
    )
    expect_error(
        transform__validate_execution_inputs(transform, 1995:2014),
        "ShiftReferenceSpec"
    )
    expect_error(
        transform__validate_execution_inputs(
            monthly_transform("epwshiftr"),
            observed_reference = manual
        ),
        "does not use.*calibration"
    )
})

test_that("shift_epw_future() validates plans, schema versions, EPW isolation, and reusable transforms", {
    transform <- monthly_transform("epwshiftr")
    mk_cmip6 <- function(model, scenarios, grid = "gr") {
        shift_cmip6(
            model,
            scenarios,
            "r1i1p1f1",
            grid = grid,
            frequency = "mon",
            table = "Amon"
        )
    }
    climate <- mk_cmip6("EC-Earth3", "ssp585")
    plan <- spec_test__future_plan(climate, transform = transform)

    expect_true(S7::S7_inherits(plan, ShiftPlan))
    expect_true(S7::S7_inherits(plan@meta$climate, ShiftCmip6Spec))
    expect_equal(
        c(plan@meta$climate@model, plan@meta$climate@scenarios),
        c("EC-Earth3", "ssp585")
    )
    expect_equal(shift_status(plan), "planned")
    expect_equal(nrow(shift_inspect(plan, "cases")), 1L)
    spec <- shift_persist__plan_spec(plan)
    expect_null(spec$request)
    expect_equal(
        c(spec$climate$model, spec$climate$scenarios),
        c("EC-Earth3", "ssp585")
    )
    expect_true(S7::S7_inherits(
        shift_persist__plan_from_spec(spec)@meta$climate,
        ShiftCmip6Spec
    ))
    legacy_spec <- spec
    legacy_spec$version <- 1L
    expect_error(
        shift_persist__plan_from_spec(legacy_spec),
        "unsupported schema version"
    )

    external_store <- tempfile("shift-external-epw-store-")
    external <- test_external_epw(get_cache_epw())
    orig_path <- external$path()
    ext_plan <- spec_test__future_plan(
        climate,
        transform = transform,
        site = shift_site(epw = external),
        store = external_store
    )
    expect_true(inherits(ext_plan@meta$site@epw, "EpwFile"))
    expect_true(startsWith(
        ext_plan@meta$site@epw$path(),
        normalizePath(external_store, winslash = "/", mustWork = TRUE)
    ))
    expect_identical(external$path(), orig_path)

    expect_error(
        spec_test__future_plan(
            shift_cmip6("EC-Earth3", "ssp585"),
            transform = 123L
        ),
        "WeatherTransformSpec"
    )
    expect_error(
        shift_epw_future(
            sites = shift_site(epw = get_cache_epw()),
            model = "EC-Earth3",
            scenarios = "ssp585",
            periods = list(`2060s` = 2060L),
            transform = transform,
            dir = tempfile("future-epw-"),
            control = shift_control(dry_run = TRUE)
        ),
        "unused arguments"
    )

    # Planning binds run-specific models/scenarios/periods without mutating transform
    first <- spec_test__future_plan(
        mk_cmip6("EC-Earth3", "ssp126"),
        periods = 2050,
        transform = transform
    )
    second <- spec_test__future_plan(
        mk_cmip6("BCC-CSM2-MR", c("ssp126", "ssp585"), "gn"),
        periods = c(2050, 2080),
        transform = transform
    )
    expect_identical(first@meta$transform, transform)
    expect_identical(second@meta$transform, transform)
    expect_identical(transform@method, "epwshiftr")
    expect_identical(first@meta$periods$period, "2050")
    expect_setequal(second@meta$periods$period, c("2050", "2080"))
    expect_equal(
        c(
            nrow(shift_inspect(first, "cases")),
            nrow(shift_inspect(second, "cases"))
        ),
        c(1L, 4L)
    )
})

test_that("R and CLI share strict year syntax", {
    for (value in c(
        "1995.5",
        "1995:1996.5",
        "1995::1996",
        "1995,x",
        "1995,",
        "1995,,1996",
        "",
        " "
    )) {
        expect_error(shift_reference(value), "year|character")
        expect_error(epwshiftr_cli_years(value), "year|character")
    }
    expected <- c(1995L, 1996L, 2001L, 2002L)
    expect_identical(
        shift_reference("1996:1995,2001:2002")@periods$year,
        expected
    )
    expect_identical(epwshiftr_cli_years("1996:1995,2001:2002"), expected)
    expect_error(shift_reference(1995.5), "integer")
    expect_error(shift_reference(NA_character_), "missing")
})

test_that("CMIP6 fields remain valid after construction", {
    climate <- shift_cmip6("Model-A", "ssp245")
    bad <- list(
        member = c("r1i1p1f1", NA_character_),
        grid = c("gn", "gr"),
        scenarios = character(),
        common = c(TRUE, FALSE),
        frequency = c("day", "mon"),
        table = c(tas = "Amon", tas = "Amon")
    )
    for (field in names(bad)) {
        expect_error(S7::prop(climate, field) <- bad[[field]], field)
    }
    expect_error(shift_cmip6("", "ssp245"), "model")
})

spec_test__file_env <- environment()

# Build immutable monthly scenario/reference NetCDF fixtures, precomputed ESGF
# docs, and one file-scoped extract cache once per test file so independent
# tests reuse warm source slices while keeping isolated stores and counters.
# spec_test__shared_fixtures {{{
spec_test__shared_fixtures <- local({
    bundle <- NULL
    function() {
        if (!is.null(bundle)) {
            return(bundle)
        }
        original_morphing_recipe <- transform__recipe(monthly_transform(
            "original_morphing"
        ))
        variables <- unique(c(
            setdiff(epw_morph_variables(original_morphing_recipe), "hurs"),
            "huss",
            "ps"
        ))
        nc_dir <- withr::local_tempdir(
            pattern = "spec-nc-",
            .local_envir = spec_test__file_env
        )
        write_year_nc <- function(year) {
            stats::setNames(
                vapply(
                    variables,
                    function(variable_id) {
                        path <- file.path(
                            nc_dir,
                            sprintf("%s_%d.nc", variable_id, year)
                        )
                        write_local_cmip6_netcdf_fixture(
                            path,
                            year,
                            variable_id = variable_id,
                            frequency = "mon"
                        )
                        path
                    },
                    character(1L)
                ),
                variables
            )
        }
        future_nc <- write_year_nc(2060L)
        reference_nc <- write_year_nc(1995L)

        # Represent each scenario-variable pair with a distinct ESGF identity
        # while reusing compact local NetCDF fixtures across scenario catalogs.
        workflow_docs <- function(paths, experiments, activity, start, end) {
            checksums <- vapply(paths, checksum_file, character(1L))
            data.table::rbindlist(
                lapply(experiments, function(experiment_id) {
                    data.table::rbindlist(
                        lapply(names(paths), function(variable_id) {
                            docs <- esgf_test__file_docs(
                                basename(paths[[variable_id]]),
                                opendap_url = paths[[variable_id]],
                                download_url = paths[[variable_id]],
                                variable_id = variable_id,
                                datetime_start = start,
                                datetime_end = end
                            )
                            docs$checksum <- checksums[[variable_id]]
                            docs$activity_id <- activity
                            docs$source_id <- "BCC-CSM2-MR"
                            docs$experiment_id <- experiment_id
                            docs$grid_label <- "gn"
                            docs$frequency <- "mon"
                            docs$table_id <- "Amon"
                            docs$dataset_id <- sprintf(
                                "dataset-%s-%s",
                                experiment_id,
                                variable_id
                            )
                            docs$master_id <- sprintf(
                                "master-%s-%s",
                                experiment_id,
                                variable_id
                            )
                            docs$instance_id <- sprintf(
                                "instance-%s-%s.v1",
                                experiment_id,
                                variable_id
                            )
                            docs$tracking_id <- sprintf(
                                "hdl:test/%s-%s",
                                experiment_id,
                                variable_id
                            )
                            docs$id <- sprintf(
                                "%s-%s|%s",
                                experiment_id,
                                variable_id,
                                docs$dataset_id
                            )
                            docs
                        }),
                        fill = TRUE
                    )
                }),
                fill = TRUE
            )
        }
        bundle <<- list(
            future_docs = workflow_docs(
                future_nc,
                c("ssp126", "ssp585"),
                "ScenarioMIP",
                "2060-01-01T00:00:00Z",
                "2060-12-31T23:59:59Z"
            ),
            reference_docs = workflow_docs(
                reference_nc,
                "historical",
                "CMIP",
                "1995-01-01T00:00:00Z",
                "1995-12-31T23:59:59Z"
            ),
            cache_dir = withr::local_tempdir(
                pattern = "spec-extract-cache-",
                .local_envir = spec_test__file_env
            )
        )
        bundle
    }
})
# }}}

# Provide independent query counters and per-test mocked bindings backed by the
# shared immutable NetCDF fixtures and file-scoped extract cache.
# spec_test__scenario_inputs {{{
spec_test__scenario_inputs <- function(.local_envir = parent.frame()) {
    fx <- spec_test__shared_fixtures()
    withr::local_options(
        list(epwshiftr.dir.cache = fx$cache_dir),
        .local_envir = .local_envir
    )
    future_docs <- fx$future_docs
    reference_docs <- fx$reference_docs

    calls <- new.env(parent = emptyenv())
    calls$file_calls <- 0L
    calls$historical_file_calls <- 0L
    calls$future_scenarios <- c("ssp126", "ssp585")
    testthat::local_mocked_bindings(
        query__collect = function(
            index_node,
            params,
            required_fields = NULL,
            all = FALSE,
            limit = TRUE,
            constraints = TRUE,
            dict_check = FALSE,
            progress_callback = NULL
        ) {
            type <- query_param__value(params$type())
            experiments <- as.character(shift_test__param_value(
                params,
                "experiment_id"
            ))
            variables_requested <- as.character(shift_test__param_value(
                params,
                "variable_id"
            ))
            experiments <- experiments[
                !is.na(experiments) & nzchar(experiments)
            ]
            variables_requested <- variables_requested[
                !is.na(variables_requested) & nzchar(variables_requested)
            ]
            if (identical(type, "Dataset")) {
                # File discovery is constrained through the selected Dataset
                # identity, so remember the preceding Dataset experiments for
                # the subsequent mocked File request.
                calls$dataset_experiments <- experiments
            }
            requested_experiments <- if (length(experiments)) {
                experiments
            } else {
                calls$dataset_experiments
            }
            docs <- if (identical(type, "Dataset")) {
                dataset <- esgf_test__dataset_docs(
                    if (length(variables_requested)) {
                        variables_requested[[1L]]
                    } else {
                        "tas"
                    }
                )
                dataset$source_id <- "BCC-CSM2-MR"
                dataset$experiment_id <- if (length(experiments)) {
                    experiments[[1L]]
                } else {
                    "ssp585"
                }
                dataset$frequency <- "mon"
                dataset
            } else {
                calls$file_calls <- calls$file_calls + 1L
                # Select historical fixtures only when the method explicitly
                # requested that experiment; baseline-reference runs never do.
                historical <- "historical" %in% requested_experiments
                if (historical) {
                    calls$historical_file_calls <- calls$historical_file_calls +
                        1L
                }
                catalog <- if (historical) reference_docs else future_docs
                if (!historical) {
                    catalog <- catalog[
                        catalog$experiment_id %in% calls$future_scenarios
                    ]
                }
                if (length(requested_experiments) && !historical) {
                    catalog <- catalog[
                        catalog$experiment_id %in% requested_experiments
                    ]
                }
                if (length(variables_requested)) {
                    catalog <- catalog[
                        catalog$variable_id %in% variables_requested
                    ]
                }
                as.data.frame(catalog)
            }
            fields <- query_param__value(params$fields())
            if (is.null(fields) || identical(fields, "*")) {
                fields <- names(docs)
            }
            params$fields(unique(c(fields, required_fields)))
            response <- esgf_test__response(docs)
            list(
                response = response,
                docs = response$response$docs,
                parameter = params
            )
        },
        .package = "epwshiftr",
        .env = .local_envir
    )

    calls
}
# }}}

# spec_test__future_run {{{
spec_test__future_run <- function(
    transform = monthly_transform("original_morphing"),
    reference = shift_reference(1995L),
    control = shift_control(strict = TRUE, overwrite = TRUE),
    dir = tempfile("shift-run-output-"),
    store = tempfile("shift-run-store-"),
    ...
) {
    shift_epw_future(
        sites = shift_site(epw = get_cache_epw()),
        climate = shift_cmip6(
            model = "BCC-CSM2-MR",
            scenarios = c("ssp126", "ssp585"),
            frequency = "mon",
            table = "Amon",
            index_nodes = "https://example.org"
        ),
        periods = list(`2060s` = 2060L),
        transform = transform,
        reference = reference,
        dir = dir,
        control = control,
        store = store,
        ...
    )@meta$children[[1L]]
}
# }}}

test_that("shift_epw_future() completes an explicit historical reference run", {
    skip_on_cran()
    local_test_cache()

    calls <- spec_test__scenario_inputs()

    output_dir <- tempfile("shift-run-output-")
    run <- spec_test__future_run(dir = output_dir, ui = shift_ui("none"))
    store_path <- run@store_path

    expect_equal(shift_status(run), "completed")
    expect_equal(nrow(shift_outputs(run)), 2L)
    expect_equal(nrow(shift_inspect(run, "missing")), 0L)
    expect_true(all(file.exists(shift_outputs(run)$export_path)))
    expect_true(all(vapply(
        shift_outputs(run)$export_path,
        function(path) {
            inherits(epw_file_read(path), "EpwFile")
        },
        logical(1L)
    )))
    expect_equal(calls$historical_file_calls, 1L)
    run_tables <- c("shift_run", "shift_run_case", "shift_run_event")
    expect_true(all(vapply(
        run_tables,
        function(table) {
            nrow(store__read_table(
                shift_inspect__store(run),
                table
            )) >=
                1L
        },
        logical(1L)
    )))
    expect_equal(nrow(shift_history(store_path, type = "run")), 1L)
    expect_equal(
        shift_status(shift_get(shift_inspect__ids(run)$run_id, store_path)),
        "completed"
    )
    expect_equal(
        shift_inspect__ids(shift_resume(run))$run_id,
        shift_inspect__ids(run)$run_id
    )
    delivery_files <- list.files(output_dir, recursive = TRUE, all.files = TRUE)
    expect_false(any(grepl("\\.(duckdb|parquet|json)$", delivery_files)))
})

test_that("shift_epw_future() completes baseline scenarios without historical discovery", {
    skip_on_cran()
    local_test_cache()

    calls <- spec_test__scenario_inputs()

    baseline_reference_run <- spec_test__future_run(
        transform = monthly_transform("epwshiftr"),
        reference = NULL,
        ui = shift_ui("none")
    )
    expect_equal(shift_status(baseline_reference_run), "completed")
    expect_equal(nrow(shift_outputs(baseline_reference_run)), 2L)
    expect_equal(calls$historical_file_calls, 0L)
})

test_that("shift_epw_future() preserves strict and partial missing-scenario outcomes", {
    skip_on_cran()
    local_test_cache()

    calls <- spec_test__scenario_inputs()

    calls$future_scenarios <- "ssp585"
    missing_run <- spec_test__future_run(
        transform = monthly_transform("bws_btws"),
        control = shift_control(),
        ui = shift_ui("none")
    )
    expect_identical(shift_status(missing_run), "failed")
    missing_diagnostics <- shift_inspect(missing_run, "diagnostics")
    expect_true("shift_resolver_exhausted" %in% missing_diagnostics$code)
    expect_true(any(grepl("ssp126", missing_diagnostics$message, fixed = TRUE)))

    partial <- spec_test__future_run(
        transform = monthly_transform("bws_btws"),
        control = shift_control(
            strict = TRUE,
            allow_partial = TRUE,
            overwrite = TRUE
        ),
        ui = shift_ui("none")
    )
    expect_equal(shift_status(partial), "partial")
    expect_equal(nrow(shift_outputs(partial)), 1L)
    expect_equal(nrow(shift_inspect(partial, "missing")), 1L)
    expect_equal(shift_inspect(partial, "missing")$experiment_id, "ssp126")
})

test_that("shift_epw_future() resumes referenced scenarios after an export interruption", {
    skip_on_cran()
    local_test_cache()

    calls <- spec_test__scenario_inputs()

    calls$future_scenarios <- c("ssp126", "ssp585")
    export_attempts <- 0L
    original_export <- shift_export__export_outputs
    testthat::local_mocked_bindings(
        shift_export__export_outputs = function(...) {
            export_attempts <<- export_attempts + 1L
            if (export_attempts == 1L) {
                stop("simulated interruption after morphing", call. = FALSE)
            }
            original_export(...)
        },
        .package = "epwshiftr"
    )
    failed_run <- spec_test__future_run(
        transform = monthly_transform("bws_btws"),
        control = shift_control(
            strict = TRUE,
            overwrite = TRUE,
            internal_outputs = TRUE
        ),
        ui = shift_ui("none")
    )
    expect_equal(shift_status(failed_run), "failed")
    expect_false(is.na(failed_run@meta$run$completed_at[[1L]]))
    expect_gt(nrow(shift_inspect(failed_run, "logs")), 0L)
    file_calls_before_resume <- calls$file_calls
    resumed <- shift_resume(failed_run, ui = shift_ui("none"))
    expect_equal(shift_status(resumed), "completed")
    expect_equal(calls$file_calls, file_calls_before_resume)
    expect_equal(nrow(shift_outputs(resumed)), 2L)
})

test_that("shift_climate__derive_hurs_climate() skips workflows with pre_morph_hurs disabled", {
    climate <- shift_stage__new(
        ShiftClimate,
        "climate",
        ids = list(plan_id = "plan-hourly-skip")
    )
    hourly_recipe <- transform__recipe(hourly_transform("kernel_qdm"))
    expect_false(weather_method__capability(hourly_recipe, "pre_morph_hurs"))
    expect_identical(
        shift_climate__derive_hurs_climate(climate, hourly_recipe),
        climate
    )
})

test_that("shift_climate__derive_hurs_climate() batches multi-identity lookups and commits atomically", {
    skip_on_cran()

    vars <- c("huss", "tas", "ps")
    nc_dir <- withr::local_tempdir(pattern = "spec-batch-hurs-nc-")
    build_docs <- function(experiment_id, prefix) {
        rows <- lapply(vars, function(v) {
            nc <- file.path(nc_dir, sprintf("%s_%s_2060.nc", prefix, v))
            write_local_cmip6_netcdf_fixture(
                nc,
                2060L,
                variable_id = v,
                frequency = "day"
            )
            doc <- esgf_test__file_docs(
                basename(nc),
                opendap_url = nc,
                download_url = nc,
                variable_id = v
            )
            doc$experiment_id <- experiment_id
            doc
        })
        data.table::rbindlist(rows, use.names = TRUE, fill = TRUE)
    }

    docs <- data.table::rbindlist(
        list(
            build_docs("ssp245", "batch-hurs-a"),
            build_docs("ssp585", "batch-hurs-b")
        ),
        use.names = TRUE,
        fill = TRUE
    )
    calls <- new.env(parent = emptyenv())
    calls$values <- character()
    calls$file_fields <- list()
    shift_test__mock_collect(docs, calls)

    request <- shift_request(
        project = "CMIP6",
        scenarios = c("ssp245", "ssp585"),
        variables = vars,
        frequency = "day"
    )
    store_path <- tempfile("shift-batch-derived-hurs-")
    on.exit(unlink(store_path, recursive = TRUE), add = TRUE)
    site <- shift_site(
        "SIN",
        lon = 103.98,
        lat = 1.37,
        label = "singapore",
        epw = get_cache_epw()
    )
    climate <- request |>
        shift_collect(store = store_path) |>
        shift_extract(
            sites = site,
            periods = epw_morph_periods(`2060s` = 2060L),
            time = c("2060-01-01T00:00:00Z", "2060-01-31T23:59:59Z"),
            fallback = "error"
        )

    fc_reads <- 0L
    tx_calls <- 0L
    orig_read_in <- store_catalog__read_in
    orig_tx <- store_catalog__replace_rows_tx
    testthat::local_mocked_bindings(
        store_catalog__read_in = function(conn, table, column, values, ...) {
            if (identical(table, "file_catalog")) {
                fc_reads <<- fc_reads + 1L
            }
            orig_read_in(conn, table, column, values, ...)
        },
        store_catalog__replace_rows_tx = function(...) {
            tx_calls <<- tx_calls + 1L
            orig_tx(...)
        },
        .package = "epwshiftr"
    )

    derived <- shift_climate__derive_hurs_climate(
        climate,
        epw_morph_recipe("original_morphing")
    )

    # 1 batched file_catalog read in derive_hurs + coverage reads, and 1 atomic TX commit.
    expect_equal(tx_calls, 1L)
    expect_lte(fc_reads, 3L)

    cov <- shift_inspect(derived, "coverage")
    hurs_cov <- cov[variable_id == "hurs"]
    expect_equal(nrow(hurs_cov), 2L)
    expect_true(all(hurs_cov$complete))
    expect_setequal(hurs_cov$experiment_id, c("ssp245", "ssp585"))
    expect_equal(length(derived@meta$derived_variables), 2L)
    expect_true(all(vapply(
        derived@meta$derived_variables,
        function(item) identical(item$reused, FALSE),
        logical(1L)
    )))

    hurs_data <- shift_data(derived, n = Inf, variables = "hurs")
    expect_gt(nrow(hurs_data), 0L)
    expect_true(all(hurs_data$units == "%"))
    expect_true(all(is.finite(hurs_data$value)))
    expect_true(all(hurs_data$derived_from == "huss,tas,ps"))

    # Resuming from the pre-derivation climate stage reuses both persisted plans
    # via the batched existing-coverage lookup with zero DB transactions.
    tx_calls <- 0L
    reused <- shift_climate__derive_hurs_climate(
        climate,
        epw_morph_recipe("original_morphing"),
        resume = TRUE
    )
    expect_equal(tx_calls, 0L)
    expect_identical(
        shift_inspect__ids(reused)$plan_id,
        shift_inspect__ids(derived)$plan_id
    )
    expect_true(all(vapply(
        reused@meta$derived_variables,
        function(item) identical(item$reused, TRUE),
        logical(1L)
    )))
})

test_that("shift_reference() supports named-list periods and rejects conflicting period", {
    plan_ref <- shift_reference(
        plan_id = "p1",
        periods = list(ref = 1995:2014)
    )
    expect_s7_class(plan_ref, ShiftReferenceSpec)
    expect_identical(plan_ref@mode, "plan")
    expect_identical(plan_ref@plan_id, "p1")
    expect_identical(unique(plan_ref@periods$period), "ref")
    expect_identical(plan_ref@periods$year, 1995:2014)

    hist_ref <- shift_reference(periods = list(ref = 1995:2014))
    expect_s7_class(hist_ref, ShiftReferenceSpec)
    expect_identical(hist_ref@mode, "historical")
    expect_identical(unique(hist_ref@periods$period), "ref")
    expect_identical(hist_ref@periods$year, 1995:2014)

    expect_error(
        shift_reference(
            plan_id = "p1",
            periods = list(ref = 1995:2014),
            period = "ref"
        ),
        "period"
    )
    expect_error(
        shift_reference(periods = list(ref = 1995:2014), period = "ref"),
        "period"
    )
})

test_that("shift_reference__resolve_historical() forwards sites and normalizes extraction_method", {
    store_path <- withr::local_tempdir("shift-ref-resolve-")
    req <- shift_request(
        provider = "esgf",
        project = "CMIP6",
        model = "EC-Earth3",
        scenarios = "ssp585",
        member = "r1i1p1f1",
        frequency = "mon",
        variables = "tas",
        filters = list(table_id = "Amon", grid_label = "gr")
    )
    stage <- shift_stage__new(
        ShiftFiles,
        "files",
        store_path = store_path,
        ids = list(query_id = "q-1"),
        meta = list(request = req, file_count = 1L)
    )
    site <- shift_site("SIN", lon = 103.98, lat = 1.37)
    recipe <- epw_morph_recipe("original_morphing")

    captured_args <- list()
    fake_files <- shift_stage__new(
        ShiftFiles,
        "files",
        store_path = store_path,
        ids = list(query_id = "q-hist"),
        meta = list(file_count = 1L)
    )
    fake_climate <- shift_stage__new(
        ShiftClimate,
        "climate",
        store_path = store_path,
        ids = list(plan_id = "p-hist"),
        meta = list(periods = shift_spec__periods_from_input(list(ref = 1995L)))
    )

    testthat::local_mocked_bindings(
        shift_inspect__store = function(...) {
            esg_store(store_path)
        },
        shift_inspect__file_catalog = function(...) {
            data.table::data.table()
        },
        shift_run__do_call_with_reporter = function(reporter, fn, args) {
            if (identical(fn, shift_collect)) {
                return(fake_files)
            }
            if (identical(fn, shift_extract)) {
                captured_args <<- append(captured_args, list(args))
                return(fake_climate)
            }
            stop("Unexpected call")
        },
        shift_climate__derive_hurs_climate = function(climate, ...) climate
    )

    spec_default <- shift_reference(periods = list(ref = 1995L))
    res_default <- shift_reference__resolve_historical(
        x = stage,
        recipe = recipe,
        site = site,
        spec = spec_default
    )
    expect_s7_class(res_default, ShiftClimate)
    call1 <- captured_args[[1L]]
    expect_true("sites" %in% names(call1))
    expect_false("site" %in% names(call1))
    expect_identical(call1$sites, site)
    expect_identical(call1$extraction_method, "nearest")
    expect_false("method" %in% names(call1))

    spec_legacy_method <- shift_reference(
        periods = list(ref = 1995L),
        extract = list(method = "bilinear")
    )
    res_override <- shift_reference__resolve_historical(
        x = stage,
        recipe = recipe,
        site = site,
        spec = spec_legacy_method
    )
    expect_s7_class(res_override, ShiftClimate)
    call2 <- captured_args[[2L]]
    expect_identical(call2$sites, site)
    expect_identical(call2$extraction_method, "bilinear")
    expect_false("method" %in% names(call2))
})

test_that("shift_cmip6() resolves ESGF index-node short aliases consistently with shift_cmip6_avail() and esg_query()", {
    bridge_url <- "https://esgf-node.ornl.gov/esgf-1-5-bridge"
    dkrz_url <- "https://esgf-data.dkrz.de"
    nci_url <- "https://esgf.nci.org.au"

    climate <- shift_cmip6(
        model = "ACCESS-CM2",
        scenarios = "ssp585",
        index_nodes = c(
            "ORNL",
            "llnl",
            "DKRZ",
            "https://esgf-data.dkrz.de/",
            "nci"
        )
    )
    expect_identical(
        climate@index_nodes,
        c(bridge_url, dkrz_url, nci_url)
    )
    expect_identical(
        climate@index_nodes,
        availability__index_nodes(c("ORNL", "LLNL", "dkrz", "NCI"))
    )
    expect_identical(
        shift_cmip6(scenarios = "ssp585")@index_nodes[[1L]],
        bridge_url
    )
    expect_identical(esg_query(index_node = "ORNL")$index_node(), bridge_url)
    expect_identical(esg_query(index_node = "dkrz")$index_node(), dkrz_url)
    expect_error(shift_cmip6("ACCESS-CM2", "ssp585", index_nodes = ""))
})

# vim: fdm=marker :
