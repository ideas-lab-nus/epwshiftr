# Keep high-level planning tests independent of live ESGF catalogs.
test_local_dependencies(list(
    availability = test_cmip6_availability,
    shift_resolve__cmip6_period_coverage = test_cmip6_period_coverage
))

resolve_test__catalog <- function(
    variables,
    source = "Model-A",
    experiments = "ssp126",
    member = "r1i1p1f1",
    grids = "gn",
    frequency = "mon",
    table = "Amon",
    start = "2055-01-01T00:00:00Z",
    end = "2065-12-31T23:59:59Z",
    span = NULL
) {
    freq_for <- function(v) {
        if (is.null(names(frequency))) frequency[[1L]] else frequency[[v]]
    }
    table_for <- function(v) {
        if (is.null(names(table))) table[[1L]] else table[[v]]
    }
    rows <- list()
    for (experiment in experiments) {
        for (grid in grids) {
            for (variable in variables) {
                tbl <- table_for(variable)
                fname <- if (is.null(span)) {
                    sprintf("%s_%s_%s.nc", experiment, variable, grid)
                } else {
                    sprintf(
                        "%s_%s_%s_%s_%s_%s_%s.nc",
                        variable,
                        tbl,
                        source,
                        experiment,
                        member,
                        grid,
                        span
                    )
                }
                docs <- esgf_test__file_docs(
                    fname,
                    variable_id = variable,
                    datetime_start = start,
                    datetime_end = end
                )
                docs$source_id <- source
                docs$experiment_id <- experiment
                docs$variant_label <- member
                docs$frequency <- freq_for(variable)
                docs$table_id <- tbl
                docs$grid_label <- grid
                docs$id <- sprintf("%s-%s-%s", experiment, variable, grid)
                docs$dataset_id <- sprintf(
                    "dataset-%s-%s-%s",
                    experiment,
                    variable,
                    grid
                )
                rows[[length(rows) + 1L]] <- docs
            }
        }
    }
    data.table::rbindlist(rows, use.names = TRUE, fill = TRUE)
}

resolve_test__files_stage <- function(docs, prefix = "shift-service-store-") {
    store_path <- tempfile(prefix)
    store <- EsgStore$new(store_path)
    query_id <- store$add_files(esgf_test__file_result(docs))
    store$close()
    shift_stage__new(
        ShiftFiles,
        "files",
        store_path = store_path,
        ids = list(query_id = query_id),
        meta = list(
            request = shift_request(),
            dataset_count = 1L,
            file_count = nrow(docs),
            fields = SHIFT_WORKFLOW_FILE_FIELDS
        )
    )
}

resolve_test__plan <- function(
    climate_spec,
    transform = monthly_transform("epwshiftr"),
    periods = epw_morph_periods(`2060s` = 2060L)
) {
    plan <- shift_spec__plan(
        request = shift_spec__request_from_cmip6(
            climate_spec,
            periods,
            transform
        ),
        site = shift_site(epw = get_cache_epw()),
        periods = periods,
        transform = transform,
        store = tempfile("resolver-store-")
    )
    plan@meta$climate <- climate_spec
    plan
}

test_that("historical workflow queries preserve years without exact datetime bounds", {
    reference_years <- 1995:2014
    plan <- shift_epw_future(
        sites = shift_site(epw = get_cache_epw()),
        climate = shift_cmip6(
            "BCC-CSM2-MR",
            c("ssp126", "ssp585"),
            index_nodes = "https://example.org"
        ),
        periods = list(`2060s` = 2055:2065),
        transform = monthly_transform("original_morphing"),
        reference = shift_reference(reference_years),
        dir = tempfile("historical-query-output-"),
        store = tempfile("historical-query-store-"),
        control = shift_control(dry_run = TRUE)
    )@meta$children[[1L]]
    request <- shift_resolve__historical_request(plan, "https://example.org")
    query <- shift_resolve__as_esg_query(request)

    expect_null(request@meta$time)
    expect_equal(plan@meta$reference@periods$year, reference_years)
    expect_false(grepl("datetime_start|datetime_stop", query$url()))

    # Real monthly CMIP6 Dataset metadata uses representative mid-month
    # timestamps. A December 16 endpoint still covers the calendar year 2014.
    variables <- epw_morph_variables(plan@meta$recipe)
    reference_catalog <- resolve_test__catalog(
        variables,
        source = "BCC-CSM2-MR",
        experiments = "historical",
        start = "1850-01-16T12:00:00Z",
        end = "2014-12-16T12:00:00Z"
    )
    candidates <- shift_resolve__cmip6_candidates(
        reference_catalog,
        models = "BCC-CSM2-MR",
        experiments = "historical",
        variables = variables,
        years = reference_years,
        frequency = "mon",
        table = "Amon"
    )
    expect_true(any(candidates$complete))

    error <- expect_error(
        shift_resolve__resolve_cmip6_selection(
            plan,
            future_catalog = data.table::data.table(),
            reference_catalog = data.table::data.table()
        ),
        class = "epwshiftr_shift_reference_catalog_empty"
    )
    expect_match(
        conditionMessage(error),
        "Historical reference catalog is empty"
    )
    expect_match(conditionMessage(error), "1995–2014")
})

test_that("workflow File collection fills omitted ESGF times from DRS names", {
    calls <- new.env(parent = emptyenv())
    calls$values <- character()
    calls$file_fields <- list()
    docs <- esgf_test__file_docs(
        "tas_Amon_BCC-CSM2-MR_ssp585_r1i1p1f1_gn_205501-206512.nc",
        datetime_start = NA_character_,
        datetime_end = NA_character_
    )
    shift_test__mock_collect(docs, calls)
    request <- shift_request(
        project = "CMIP6",
        model = "BCC-CSM2-MR",
        scenarios = "ssp585",
        variables = "tas",
        frequency = "mon",
        time = c(2055L, 2065L),
        filters = list(table_id = "Amon", grid_label = "gn"),
        options = list(time_filter_method = "auto")
    )
    files <- shift_collect(
        request,
        store = tempfile("shift-drs-time-store-")
    )
    catalog <- shift_inspect__file_catalog(
        shift_inspect__store(files),
        shift_inspect__ids(files)$query_id
    )

    expect_false(is.na(catalog$datetime_start[[1L]]))
    expect_false(is.na(catalog$datetime_end[[1L]]))
    expect_equal(format(catalog$datetime_start[[1L]], "%Y", tz = "UTC"), "2055")
    expect_equal(format(catalog$datetime_end[[1L]], "%Y", tz = "UTC"), "2065")
})

test_that("workflow resolver resolves both File service paths", {
    docs <- esgf_test__file_docs(
        "tas_day_Model_ssp585_r1i1p1f1_gn_20600101-20601231.nc"
    )
    files <- resolve_test__files_stage(docs)
    resolver_calls <- 0L
    resolver_check <- NULL
    test_local_dependencies(list(
        query_result__resolve_file_services = function(
            value,
            index_node = NULL,
            check = NULL
        ) {
            resolver_calls <<- resolver_calls + 1L
            resolver_check <<- check
            list(
                result = value,
                diagnostics = data.table::data.table(
                    service = c("OPENDAP", "HTTPServer"),
                    selected = TRUE
                )
            )
        }
    ))

    resolved <- shift_resolve__resolve_file_services(files, "future")
    resolved_store <- shift_inspect__store(resolved)
    on.exit(resolved_store$close(), add = TRUE)
    catalog <- shift_inspect__file_catalog(
        resolved_store,
        resolved@ids$query_id
    )

    expect_identical(resolver_calls, 1L)
    expect_identical(resolver_check$timeout, 10)
    expect_identical(resolver_check$concurrency, 8L)
    expect_identical(resolver_check$cache_seconds, 3600L)
    expect_identical(resolver_check$cache_failures_seconds, 1800L)
    expect_s7_class(resolved, ShiftFiles)
    expect_equal(nrow(catalog), 1L)
    expect_equal(
        catalog$url_opendap,
        sub("\\|.*$", "", docs$url[[1L]][[1L]])
    )
    expect_equal(
        catalog$url_download,
        sub("\\|.*$", "", docs$url[[1L]][[2L]])
    )

    shift_resolve__resolve_file_services(files, "future", refresh = TRUE)
    expect_identical(resolver_calls, 2L)
    expect_identical(resolver_check$cache_seconds, 0L)
    expect_identical(resolver_check$cache_failures_seconds, 0L)
})

test_that("resolver coverage defensively repairs cached catalogs without times", {
    catalog <- esgf_test__file_docs(
        "tas_Amon_BCC-CSM2-MR_ssp585_r1i1p1f1_gn_205501-206512.nc",
        variable_id = "tas",
        datetime_start = NA_character_,
        datetime_end = NA_character_
    )
    catalog$source_id <- "BCC-CSM2-MR"
    catalog$experiment_id <- "ssp585"
    catalog$frequency <- "mon"
    catalog$table_id <- "Amon"
    catalog$grid_label <- "gn"
    catalog$filename <- catalog$title
    catalog$title <- NA_character_
    catalog$datetime_start <- NULL
    catalog$datetime_end <- NULL
    candidates <- shift_resolve__cmip6_candidates(
        catalog,
        models = "BCC-CSM2-MR",
        experiments = "ssp585",
        variables = "tas",
        years = 2055:2065,
        frequency = "mon",
        table = "Amon"
    )

    expect_true(candidates$complete[[1L]])
    expect_true(is.na(candidates$missing[[1L]]))
})

test_that("catalog time enrichment keeps its label fallback order", {
    catalog <- data.table::rbindlist(
        list(
            esgf_test__file_docs(
                "tas_day_Model_ssp245_r1i1p1f1_gn_20410101-20411231.nc"
            ),
            esgf_test__file_docs(
                "tas_day_Model_ssp245_r1i1p1f1_gn_20420101-20421231.nc"
            ),
            esgf_test__file_docs(
                "tas_day_Model_ssp245_r1i1p1f1_gn_20430101-20431231.nc"
            )
        ),
        fill = TRUE
    )
    catalog$filename <- c(
        "tas_day_Model_ssp245_r1i1p1f1_gn_20910101-20911231.nc",
        "tas_day_Model_ssp245_r1i1p1f1_gn_20420101-20421231.nc",
        NA_character_
    )
    catalog$esgf_id <- c(
        "tas_day_Model_ssp245_r1i1p1f1_gn_20920101-20921231.nc",
        "tas_day_Model_ssp245_r1i1p1f1_gn_20930101-20931231.nc",
        "tas_day_Model_ssp245_r1i1p1f1_gn_20430101-20431231.nc"
    )
    catalog$title[[2L]] <- NA_character_
    catalog$title[[3L]] <- ""
    catalog$datetime_start <- NULL
    catalog$datetime_end <- NULL

    repaired <- shift_resolve__catalog_fill_time_ranges(catalog)

    expect_identical(
        substr(repaired$datetime_start, 1L, 4L),
        c("2041", "2042", "2043")
    )
    expect_identical(
        substr(repaired$datetime_end, 1L, 4L),
        c("2041", "2042", "2043")
    )
})

test_that("resolver inputs are not masked by provider convenience columns", {
    catalog <- data.table::as.data.table(esgf_test__file_docs(
        "tas_day_Model-A_ssp245_r1i1p1f1_gn_20410101-20411231.nc",
        variable_id = "tas",
        datetime_start = "2041-01-01T00:00:00Z",
        datetime_end = "2041-12-31T23:59:59Z"
    ))
    catalog$source_id <- "Model-A"
    catalog$experiment_id <- "ssp245"
    catalog$variant_label <- "r1i1p1f1"
    catalog$frequency <- "day"
    catalog$table_id <- "day"
    catalog$grid_label <- "gn"
    # These provider aliases deliberately disagree with the canonical fields.
    catalog$variable <- "provider-variable"
    catalog$grid <- "provider-grid"
    identity <- data.table::data.table(
        source_id = "Model-A",
        variant_label = "r1i1p1f1"
    )

    expect_true(shift_resolve__cmip6_input_complete(
        catalog,
        identity,
        experiment = "ssp245",
        variable = "tas",
        frequency = "day",
        table = "day",
        grid = "gn",
        years = 2041L
    ))
})

test_that("resolver enforces variable-specific CMIP6 frequencies", {
    recipe <- epw_morph_recipe("hourly_kernel_qdm")
    variables <- morpher__input_variables(recipe)
    frequencies <- morpher__recipe_required_frequency(recipe)
    tables <- shift_spec__cmip6_variable_tables(variables, frequencies)
    catalog <- resolve_test__catalog(
        variables,
        source = "Model-A",
        experiments = c("ssp245", "historical"),
        frequency = frequencies,
        table = tables,
        start = "1990-01-01T00:00:00Z",
        end = "2065-12-31T23:59:59Z",
        span = "19900101-20651231"
    )

    run_cand <- function(cat, freq = frequencies) {
        shift_resolve__cmip6_candidates(
            cat,
            models = "Model-A",
            experiments = c("ssp245", "historical"),
            variables = variables,
            years = 2000:2001,
            frequency = freq,
            requirements = morpher__variable_requirements(recipe)
        )
    }

    candidates <- run_cand(catalog)
    partitions <- shift_resolve__cmip6_partitions(
        candidates$partitions_json[[1L]]
    )
    expect_true(candidates$complete[[1L]])
    expect_identical(candidates$frequency[[1L]], "3hrPt+3hr+day")
    expect_identical(
        stats::setNames(partitions$frequency, partitions$variable_id)[
            variables
        ],
        frequencies
    )
    expect_false(any(partitions[
        variable_id %in% HOURLY_WEATHER_EXTREMA_VARIABLES,
        required
    ]))

    core <- run_cand(catalog[
        !variable_id %in% HOURLY_WEATHER_EXTREMA_VARIABLES
    ])
    core_parts <- shift_resolve__cmip6_partitions(core$partitions_json[[1L]])
    expect_true(core$complete[[1L]])
    expect_false(any(
        core_parts$variable_id %in% HOURLY_WEATHER_EXTREMA_VARIABLES
    ))

    expect_false(run_cand(catalog, freq = "3hr")$complete[[1L]])
})

test_that("resolver satisfies canonical hurs only from direct data or huss plus tas and ps", {
    requirements <- list(hurs = list("hurs", c("huss", "tas", "ps")))
    candidates <- function(variables) {
        shift_resolve__cmip6_candidates(
            resolve_test__catalog(
                variables,
                source = "BCC-CSM2-MR",
                experiments = "ssp126",
                span = "205501-206512"
            ),
            models = "BCC-CSM2-MR",
            experiments = "ssp126",
            variables = unique(unlist(requirements, recursive = TRUE)),
            years = 2055:2065,
            frequency = "mon",
            table = "Amon",
            requirements = requirements
        )
    }

    expect_true(candidates("hurs")$complete[[1L]])
    expect_true(candidates(c("huss", "tas", "ps"))$complete[[1L]])
    psl_only <- candidates(c("huss", "tas", "psl"))
    expect_false(psl_only$complete[[1L]])
    expect_match(psl_only$missing[[1L]], "huss\\+tas\\+ps")
})

test_that("shift_collect() uses Dataset collection before File collection", {
    skip_on_cran()

    calls <- new.env(parent = emptyenv())
    calls$values <- character()
    calls$file_fields <- list()
    shift_test__mock_collect(esgf_test__file_docs("tas_day.nc"), calls)

    # Inspect the wildcard on a standard node; bridge requests normalize away
    # the unsupported fields parameter before the mocked collector sees it.
    req <- shift_request(
        project = "CMIP6",
        scenarios = "ssp585",
        variables = "tas",
        frequency = "day",
        options = list(index_node = "https://example.org")
    )
    store_path <- tempfile("shift-store-")
    dataset_store_path <- tempfile("shift-datasets-store-")
    dataset_output <- capture.output(
        datasets <- shift_datasets(
            req,
            store = dataset_store_path,
            ui = shift_ui("log")
        ),
        type = "message"
    )
    expect_equal(datasets$count(), 1L)
    expect_true(any(grepl("Collect Datasets", dataset_output, fixed = TRUE)))
    expect_equal(calls$values, "Dataset")
    expect_true(calls$query_reporter[[1L]])
    dataset_run <- shift_get(datasets)
    expect_equal(shift_status(dataset_run), "completed")
    expect_equal(dataset_run@meta$run$task[[1L]], "datasets")
    expect_true(nzchar(attr(datasets, "epwshiftr.run_id", exact = TRUE)))
    expect_true(nzchar(attr(datasets, "epwshiftr.step_id", exact = TRUE)))
    dataset_event <- dataset_run@meta$events[
        message == "Querying Dataset catalog"
    ]
    dataset_details <- jsonlite::fromJSON(
        dataset_event$details_json[[1L]],
        simplifyVector = TRUE
    )
    expect_identical(dataset_details$total, 1L)
    expect_error(
        shift_collect(req, store = tempfile("shift-store-"), progress = FALSE),
        "no longer accepts"
    )

    files <- req |> shift_collect(store = store_path, label = "shift-test")

    expect_true(S7::S7_inherits(files, ShiftFiles))
    expect_equal(calls$values, c("Dataset", "Dataset", "File"))
    expect_true(all(calls$query_reporter))
    expect_identical(calls$file_fields[[1L]], "*")
    expect_equal(shift_status(files), "collected")
    expect_equal(shift_status(shift_get(files)), "waiting")
    collect_run <- shift_get(files)
    collect_event <- collect_run@meta$events[
        message == "Querying Dataset catalog"
    ]
    collect_details <- jsonlite::fromJSON(
        collect_event$details_json[[1L]],
        simplifyVector = TRUE
    )
    expect_identical(collect_details$total, 2L)
    expect_error(shift_resume(files), "waiting for its next stage")
    expect_equal(nrow(data.table::as.data.table(files)), 1L)
    expect_equal(shift_datasets(files)$count(), 1L)
    file_result <- shift_inspect(files, "files")
    expect_s3_class(file_result, "EsgResultFile")
    expect_equal(file_result$count(), 1L)
    expect_equal(file_result$filename, "tas_day.nc")
    expect_error(shift_inspect(req, "files"), "No File result")
    expect_false("error" %in% shift_check(files, strict = TRUE)$severity)

    printed <- paste(
        capture.output(print(files), type = "message"),
        collapse = "\n"
    )
    expect_match(printed, "ESGF Query Result [File]", fixed = TRUE)
    expect_match(printed, "Result count: 1", fixed = TRUE)
    expect_match(printed, "EC-Earth3", fixed = TRUE)
    expect_match(printed, "tas", fixed = TRUE)
    expect_no_match(printed, "<char>|Catalog:|Identity:")

    verbose <- paste(
        capture.output(
            print(files, width = 60L, verbose = TRUE),
            type = "message"
        ),
        collapse = "\n"
    )
    expect_match(verbose, "Workflow", fixed = TRUE)
    expect_match(verbose, "Store:", fixed = TRUE)
    expect_match(verbose, "Hidden columns", fixed = TRUE)

    detached <- shift_stage__new(
        ShiftFiles,
        "files",
        store_path = tempfile("missing-shift-store-"),
        ids = list(query_id = "query-detached"),
        meta = list(
            request = req,
            file_count = 1L,
            result_fields = c("source_id", "variable_id")
        )
    )
    detached_text <- paste(
        capture.output(print(detached), type = "message"),
        collapse = "\n"
    )
    expect_match(detached_text, "Result count: 1", fixed = TRUE)
    expect_match(detached_text, "Persisted preview unavailable", fixed = TRUE)

    capped_calls <- new.env(parent = emptyenv())
    capped_calls$values <- character()
    capped_calls$file_fields <- list()
    capped_calls$dataset_all <- logical()
    capped_calls$dataset_limit <- list()
    shift_test__mock_collect(esgf_test__file_docs("tas_day.nc"), capped_calls)
    shift_collect(
        req,
        store = tempfile("shift-capped-store-"),
        limit = 10L,
        ui = shift_ui("none")
    )
    expect_false(capped_calls$dataset_all[[1L]])
    expect_identical(capped_calls$dataset_limit[[1L]], 10L)

    store <- shift_inspect__store(files)
    store$add_files(esgf_test__file_result(esgf_test__file_docs(
        "hurs_day.nc",
        variable_id = "hurs"
    )))
    dl <- shift_download(files, run = FALSE, check = FALSE)
    expect_equal(nrow(data.table::as.data.table(dl)), 1L)
    expect_equal(shift_datasets(dl)$count(), 1L)
    expect_equal(shift_inspect(dl, "files")$filename, "tas_day.nc")

    rds <- tempfile(fileext = ".rds")
    saveRDS(files, rds)
    restored <- readRDS(rds)
    expect_equal(shift_status(restored), "collected")
    expect_equal(nrow(data.table::as.data.table(restored)), 1L)
})

test_that("rejected resolver nodes remain results rather than diagnostics", {
    store_path <- tempfile("shift-rejected-node-store-")
    plan <- shift_epw_future(
        sites = shift_site(epw = get_cache_epw()),
        climate = shift_cmip6(
            "BCC-CSM2-MR",
            "ssp585",
            member = "r1i1p1f1",
            grid = "gn"
        ),
        periods = list(`2060s` = 2060L),
        transform = monthly_transform("epwshiftr"),
        dir = tempfile("shift-rejected-node-output-"),
        store = store_path,
        control = shift_control(dry_run = TRUE)
    )@meta$children[[1L]]
    store_path <- plan@store_path
    run_id <- shift_run_store__run_register(plan)
    store <- shift_inspect__store(plan)
    on.exit(store$close(), add = TRUE)
    shift_run_store__event_append(
        store,
        run_id,
        "resolve",
        "rejected",
        "DKRZ rejected: missing hurs.",
        details = list(
            stage = "resolve",
            phase = "unit",
            unit_type = "index_node",
            node = INDEX_NODES[["DKRZ"]],
            future_files = 12L,
            reference_files = 4L,
            error = "missing hurs",
            outcome = "rejected"
        )
    )

    run <- shift_run_store__run_handle(store, run_id)
    expect_equal(nrow(shift_inspect(run, "diagnostics", refresh = FALSE)), 0L)
    nodes <- shift_ui_state__ui_event_nodes(run@meta$events)
    expect_equal(nodes$node, "DKRZ")
    expect_equal(nodes$result, "coverage: missing hurs")
})

test_that("file year selection preserves an exact disjoint year union", {
    rows <- data.table::data.table(
        datetime_start = c(
            "2041-01-01T00:00:00Z",
            "2061-01-01T00:00:00Z",
            NA_character_
        ),
        datetime_end = c(
            "2060-12-31T23:59:59Z",
            "2070-12-31T23:59:59Z",
            NA_character_
        )
    )

    expect_identical(
        shift_resolve__file_year_match(rows, c(2041:2060, 2071:2090)),
        c(TRUE, FALSE, TRUE)
    )
})

test_that("resolver exhaustion preserves closest candidate, recovery, and retry semantics", {
    node_rec <- function(
        node,
        kind,
        future = NA_integer_,
        ref = NA_integer_,
        res = NULL
    ) {
        list(
            node = node,
            kind = kind,
            future_files = future,
            reference_files = ref,
            resolution = res
        )
    }
    future <- data.table::data.table(
        source_id = "BCC-CSM2-MR",
        variant_label = "r1i1p1f1",
        grid_label = "gn",
        frequency = "mon",
        table_id = "Amon",
        complete = FALSE,
        missing = "ssp126/hurs: no files; ssp585/tas: missing years 2055"
    )
    ref2 <- data.table::copy(future)
    data.table::set(ref2, j = "variant_label", value = "r2i1p1f1")
    reference <- data.table::rbindlist(list(data.table::copy(future), ref2))
    data.table::set(
        reference,
        j = c("complete", "missing"),
        value = list(TRUE, NA_character_)
    )
    node_diagnostic <- shift_resolve__cmip6_resolution_diagnostic(
        future,
        reference,
        "BCC-CSM2-MR",
        reference_required = TRUE
    )
    records <- list(
        node_rec("DKRZ", "coverage", 28L, 39L, node_diagnostic),
        node_rec("IPSL", "timeout")
    )
    aggregate <- shift_resolve__resolver_failure_diagnostic(records)
    condition <- tryCatch(
        shift_resolve__abort_resolver_exhausted(records),
        epwshiftr_shift_resolver_exhausted = identity
    )

    expect_identical(node_diagnostic$reason, "future_incomplete")
    # The reference-only r2 identity has one generic unavailable marker, but
    # r1 is the real future near-match and must remain the diagnostic identity.
    expect_identical(node_diagnostic$closest$member, "r1i1p1f1")
    expect_match(node_diagnostic$missing[[1L]], "ssp126/hurs", fixed = TRUE)
    expect_equal(
        c(
            aggregate$nodes_checked,
            aggregate$coverage_failures,
            aggregate$timeout_failures
        ),
        c(2L, 1L, 1L)
    )
    expect_false(aggregate$retryable)
    expect_identical(aggregate$recovery, "inspect")
    expect_s3_class(condition, "epwshiftr_shift_resolution_error")
    expect_null(conditionCall(condition))
    expect_match(conditionMessage(condition), "2 nodes checked", fixed = TRUE)

    # Recommend retry only when every node failure is transient
    transient <- shift_resolve__resolver_failure_diagnostic(list(
        node_rec("IPSL", "timeout"),
        node_rec("LIU", "network")
    ))
    expect_true(transient$retryable)
    expect_identical(transient$recovery, "retry")
})

test_that("resolution evidence tolerates omitted aggregate counters", {
    evidence <- shift_print__resolution_evidence(list(
        summary = "Selection incomplete",
        closest = list(model = "BCC-CSM2-MR", member = "r1i1p1f1", grid = "gn"),
        missing = "future: ssp585/hurs"
    ))

    expect_length(evidence, 2L)
    expect_match(evidence[[1L]], "BCC-CSM2-MR/r1i1p1f1/gn", fixed = TRUE)
    expect_match(evidence[[2L]], "ssp585/hurs", fixed = TRUE)
})

test_that("CMIP6 resolver preserves explicit member/grid choices and rejects ties", {
    transform <- monthly_transform("epwshiftr")
    variables <- epw_morph_variables(transform__recipe(transform))

    # Create two otherwise equivalent non-native grids so automatic preference
    # rules cannot choose one without user input.
    catalogs <- resolve_test__catalog(
        variables,
        source = "EC-Earth3",
        experiments = "ssp585",
        grids = c("gr1", "gr2"),
        start = "2060-01-01T00:00:00Z",
        end = "2060-12-31T23:59:59Z"
    )

    make_plan <- function(member = NULL, grid = NULL) {
        resolve_test__plan(
            shift_cmip6(
                "EC-Earth3",
                "ssp585",
                member = member,
                grid = grid,
                frequency = "mon",
                table = "Amon"
            ),
            transform = transform
        )
    }
    expect_error(
        shift_resolve__resolve_cmip6_selection(make_plan(), catalogs),
        class = "epwshiftr_shift_resolution_ambiguity"
    )
    expect_equal(
        shift_resolve__resolve_cmip6_selection(
            make_plan("r1i1p1f1", "gr1"),
            catalogs
        )$grid_label,
        "gr1"
    )
    expect_error(
        shift_resolve__resolve_cmip6_selection(
            make_plan("r2i1p1f1", "gr1"),
            catalogs
        ),
        "No complete CMIP6 member/grid candidate"
    )
})

test_that("workflow resolver removes HTTP-only files when downloads are forbidden", {
    docs <- esgf_test__file_docs(
        "tas_day_Model_ssp585_r1i1p1f1_gn_20600101-20601231.nc"
    )
    docs$url <- I(list(
        "https://example.org/files/tas.nc|application/netcdf|HTTPServer"
    ))
    files <- resolve_test__files_stage(docs, "shift-opendap-only-store-")

    test_local_dependencies(list(
        query_result__resolve_file_services = function(
            value,
            index_node = NULL,
            check = NULL
        ) {
            expect_identical(check$sample_per_node, 9L)
            expect_identical(check$concurrency, 1L)
            expect_equal(check$timeout, 20)
            list(
                result = value,
                diagnostics = data.table::data.table(
                    service = "HTTPServer",
                    selected = TRUE
                )
            )
        }
    ))

    resolved <- shift_resolve__resolve_file_services(
        files,
        "future",
        require_opendap = TRUE
    )
    resolved_store <- shift_inspect__store(resolved)
    on.exit(resolved_store$close(), add = TRUE)
    catalog <- shift_inspect__file_catalog(
        resolved_store,
        resolved@ids$query_id
    )

    expect_equal(nrow(catalog), 0L)
})

# Exercise Dataset -> File collection where a real noleap Dataset endpoint is
# earlier than the Gregorian request end, but the DRS File covers native 2100.
test_that("CF-aware collection retains final-year File candidates", {
    skip_if_not_installed("duckdb")
    dataset_queries <- list()
    docs <- esgf_test__file_docs(
        "tas_Amon_CMCC-ESM2_ssp245_r1i1p1f1_gn_201501-210012.nc",
        datetime_start = NA_character_,
        datetime_end = NA_character_,
        frequency = "mon",
        table_id = "Amon"
    )
    data.table::set(docs, j = "source_id", value = "CMCC-ESM2")
    data.table::set(docs, j = "experiment_id", value = "ssp245")
    data.table::set(docs, j = "grid_label", value = "gn")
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
            if (identical(type, "Dataset")) {
                bounds <- params$datetime_range()
                dataset_queries[[length(dataset_queries) + 1L]] <<- bounds
                data <- esgf_test__dataset_docs("tas", "mon")
                # Replay the observed containment rejection, rather than always
                # returning a successful Dataset fixture regardless of the query.
                if (!is.null(query_param__value(bounds$stop))) data <- data[0L]
            } else {
                data <- docs
            }
            params$fields(unique(c(names(data), required_fields)))
            response <- esgf_test__response(data)
            list(
                response = response,
                docs = response$response$docs,
                parameter = params
            )
        },
        .package = "epwshiftr"
    )
    request <- shift_spec__cmip6_scenario(
        "CMCC-ESM2",
        "ssp245",
        years = 2081:2100,
        member = "r1i1p1f1",
        variables = "tas",
        frequency = "mon",
        table_id = "Amon",
        grid_label = "gn",
        index_node = "https://example.org",
        options = list(time_filter_method = "auto")
    )
    files <- shift_collect(request, store = tempfile("end-window-store-"))
    store <- shift_inspect__store(files)
    on.exit(store$close(), add = TRUE)
    catalog <- shift_inspect__file_catalog(
        store,
        shift_inspect__ids(files)$query_id
    )
    expect_equal(nrow(catalog), 1L)
    expect_equal(format(catalog$datetime_end, "%Y", tz = "UTC"), "2100")
    expect_null(query_param__value(dataset_queries[[1L]]$stop))
    # Candidate retention cannot promote a File that actually stops in 2099.
    short <- data.table::copy(catalog)
    data.table::set(
        short,
        j = "datetime_end",
        value = as.POSIXct("2099-12-31", tz = "UTC")
    )
    candidates <- shift_resolve__cmip6_candidates(
        short,
        models = "CMCC-ESM2",
        experiments = "ssp245",
        variables = "tas",
        years = 2081:2100,
        frequency = "mon",
        table = "Amon"
    )
    expect_false(any(candidates$complete))
})

# Explicit metadata-mode requests retain their documented Dataset date filter;
# File-aware strategies defer to DRS/native coordinates without changing time intent.
test_that("only File-aware strategies defer Dataset containment dates", {
    for (mode in c("auto", "drs", "opendap", "metadata", "default")) {
        request <- shift_request(
            project = "CMIP6",
            model = "CMCC-ESM2",
            scenarios = "ssp245",
            variables = "tas",
            frequency = "mon",
            time = c(2081L, 2100L),
            options = if (mode == "default") {
                list()
            } else {
                list(time_filter_method = mode)
            }
        )
        query <- shift_resolve__as_esg_query(request)
        bounds <- query$datetime_range()
        if (mode %in% c("auto", "drs", "opendap")) {
            expect_null(query_param__value(bounds$start))
            expect_null(query_param__value(bounds$stop))
        } else {
            expect_match(query$url(), "2100")
            expect_false(is.null(query_param__value(bounds$stop)))
        }
        expect_equal(
            request@meta$time,
            c("2081-01-01T00:00:00Z", "2100-12-31T23:59:59Z")
        )
    }
})

# NetCDF end coverage is taken from the original 360-day bounds.
test_that("retained final-year File can be verified on its native calendar", {
    path <- tempfile(fileext = ".nc")
    write_local_cmip6_netcdf_fixture(
        path,
        year = 2100L,
        calendar = "360_day",
        frequency = "mon"
    )
    dataset <- EsgDataset$new(path)
    dataset$open()
    on.exit(dataset$close(), add = TRUE)
    axis <- dataset$get_time_axis(variable = "tas")
    expect_identical(axis$calendar, "360_day")
    expect_identical(unique(axis$coordinates$cf_year), 2100L)
    expect_identical(axis$coordinates$cf_month, 1:12)
    expect_equal(max(axis$bounds$raw_values), 360)
})

# Build real-shaped File catalogue rows with explicit role, native identity and
# span. These checks target the failed cross-role selection, not weather values.
resolvecheck__paired_catalog <- function(
    variables,
    experiment,
    member = "r1i1p1f1"
) {
    historical <- experiment == "historical"
    resolve_test__catalog(
        variables,
        source = "Model-A",
        experiments = experiment,
        member = member,
        start = if (historical) {
            "1995-01-01T00:00:00Z"
        } else {
            "2055-01-01T00:00:00Z"
        },
        end = if (historical) {
            "2014-12-31T23:59:59Z"
        } else {
            "2065-12-31T23:59:59Z"
        },
        span = if (historical) "199501-201412" else "205501-206512"
    )
}

# Exercise the same strict role candidates and paired selection used by plans.
resolvecheck__paired_selection <- function(
    future_catalog,
    reference_catalog,
    requirements = list(hurs = list("hurs", c("huss", "tas", "ps"))),
    frequency = "mon",
    table = "Amon"
) {
    variables <- unique(unlist(requirements, recursive = TRUE))
    future <- shift_resolve__cmip6_candidates(
        future_catalog,
        "Model-A",
        "ssp126",
        variables,
        2055:2065,
        frequency,
        table,
        requirements,
        "gn"
    )
    reference <- shift_resolve__cmip6_candidates(
        reference_catalog,
        "Model-A",
        "historical",
        variables,
        1995:2014,
        frequency,
        table,
        requirements,
        "gn"
    )
    shift_resolve__cmip6_paired_alternatives(
        future,
        reference,
        future_catalog,
        reference_catalog,
        "Model-A",
        "ssp126",
        "historical",
        2055:2065,
        1995:2014,
        variables,
        frequency,
        table,
        requirements,
        "gn"
    )
}

test_that("paired humidity routes select matching hurs or huss+tas+ps without leaking unused alternatives", {
    all_vars <- c("hurs", "huss", "tas", "ps")
    huss_vars <- c("huss", "tas", "ps")
    future_all <- resolvecheck__paired_catalog(all_vars, "ssp126")
    ref_huss <- resolvecheck__paired_catalog(huss_vars, "historical")

    # Unmatched future HURS cannot hide a complete paired HUSS route
    paired_huss <- resolvecheck__paired_selection(future_all, ref_huss)
    expect_true(all(paired_huss$future$complete))
    expect_identical(
        paired_huss$future$requirement_key,
        paired_huss$reference$requirement_key
    )
    expect_match(paired_huss$future$requirement_key, "huss")
    shared <- shift_resolve__cmip6_shared_partitions(
        paired_huss$future$partitions_json[[1L]],
        paired_huss$reference$partitions_json[[1L]]
    )
    expect_setequal(shared$future$variable_id, huss_vars)
    expect_setequal(shared$reference$variable_id, huss_vars)

    # Paired direct HURS route retains recipe preference
    paired_hurs <- resolvecheck__paired_selection(
        future_all,
        resolvecheck__paired_catalog(all_vars, "historical")
    )
    expect_equal(nrow(paired_hurs$future), 1L)
    expect_identical(
        paired_hurs$future$requirement_key,
        paired_hurs$reference$requirement_key
    )
    expect_false(grepl("huss", paired_hurs$future$requirement_key))

    # Non-selected humidity alternatives do not become optional fields
    reordered <- resolvecheck__paired_selection(
        future_all,
        resolvecheck__paired_catalog(all_vars, "historical"),
        requirements = list(hurs = list(huss_vars, "hurs"))
    )
    partitions <- shift_resolve__cmip6_partitions(reordered$future$partitions_json[[
        1L
    ]])
    expect_false("hurs" %in% partitions$variable_id)
    expect_setequal(partitions$variable_id, huss_vars)

    # Named native overrides follow the selected humidity route
    named <- resolvecheck__paired_selection(
        future_all,
        ref_huss,
        frequency = stats::setNames(rep("mon", length(all_vars)), all_vars),
        table = stats::setNames(rep("Amon", length(all_vars)), all_vars)
    )
    expect_identical(
        named$future$requirement_key,
        named$reference$requirement_key
    )
    expect_match(named$future$requirement_key, "huss")
})

test_that("paired humidity selection rejects mismatched pressure, members, or incomplete spans", {
    all_vars <- c("hurs", "huss", "tas", "ps")
    huss_vars <- c("huss", "tas", "ps")
    future_all <- resolvecheck__paired_catalog(all_vars, "ssp126")

    short_ref <- resolvecheck__paired_catalog(huss_vars, "historical")
    data.table::set(
        short_ref,
        j = "datetime_end",
        value = "2013-12-31T23:59:59Z"
    )
    data.table::set(
        short_ref,
        j = "filename",
        value = sub("201412", "201312", short_ref$filename, fixed = TRUE)
    )
    data.table::set(
        short_ref,
        j = "title",
        value = sub("201412", "201312", short_ref$title, fixed = TRUE)
    )

    for (reference in list(
        resolvecheck__paired_catalog(c("huss", "tas", "psl"), "historical"),
        resolvecheck__paired_catalog(huss_vars, "historical", "r2i1p1f1"),
        short_ref
    )) {
        selected <- resolvecheck__paired_selection(future_all, reference)
        diagnostic <- shift_resolve__cmip6_resolution_diagnostic(
            selected$future,
            selected$reference,
            "Model-A",
            reference_required = TRUE
        )
        expect_equal(diagnostic$shared_complete_candidates, 0L)
    }

    # Unsuccessful native identities remain inspectable after pairing
    multi_future <- data.table::rbindlist(lapply(
        c("r1i1p1f1", "r2i1p1f1"),
        function(member) {
            resolvecheck__paired_catalog(all_vars, "ssp126", member)
        }
    ))
    multi_ref <- data.table::rbindlist(list(
        resolvecheck__paired_catalog(huss_vars, "historical"),
        resolvecheck__paired_catalog(
            c("huss", "tas", "psl"),
            "historical",
            "r2i1p1f1"
        )
    ))
    multi_selected <- resolvecheck__paired_selection(multi_future, multi_ref)
    expect_setequal(
        multi_selected$reference$variant_label,
        c("r1i1p1f1", "r2i1p1f1")
    )
    expect_false(multi_selected$reference$complete[
        multi_selected$reference$variant_label == "r2i1p1f1"
    ])
})

# Construct an explicit one-model plan with automatic member choice.
# selection_test__plan {{{
selection_test__plan <- function(member = NULL, reference = TRUE) {
    transform <- monthly_transform("epwshiftr")
    climate <- shift_cmip6(
        "EC-Earth3",
        "ssp585",
        member = member,
        frequency = "mon",
        table = "Amon",
        index_nodes = "https://example.org"
    )
    periods <- epw_morph_periods(future = 2060L)
    plan <- shift_spec__plan(
        shift_spec__request_from_cmip6(climate, periods, transform),
        site = shift_site(epw = get_cache_epw()),
        periods = periods,
        transform = transform,
        reference = if (reference) shift_reference(1991L) else NULL,
        store = tempfile("selection-store-")
    )
    plan@meta$climate <- climate
    plan
}
# }}}

# Catalog alternatives distinguish coverage loss, historical pairing, and an
# eligible non-preferred member without changing the scientific selector.
# selection_test__catalog {{{
selection_test__catalog <- function(plan, reference = FALSE) {
    variables <- epw_morph_variables(plan@meta$recipe)
    members <- if (reference) {
        c("r1i1p1f1", "r2i1p1f1", "r3i1p1f1")
    } else {
        paste0("r", 1:4, "i1p1f1")
    }
    rows <- lapply(members, function(member) {
        wanted <- if (!reference && member == "r3i1p1f1") {
            setdiff(variables, "tas")
        } else {
            variables
        }
        data.table::rbindlist(
            lapply(wanted, function(variable) {
                docs <- esgf_test__file_docs(
                    paste(member, variable, "nc", sep = "."),
                    variable_id = variable,
                    datetime_start = if (reference) {
                        "1991-01-16T12:00:00Z"
                    } else {
                        "2060-01-16T12:00:00Z"
                    },
                    datetime_end = if (reference) {
                        "1991-12-16T12:00:00Z"
                    } else {
                        "2060-12-16T12:00:00Z"
                    }
                )
                docs$variant_label <- member
                docs$experiment_id <- if (reference) "historical" else "ssp585"
                docs$activity_id <- if (reference) "CMIP" else "ScenarioMIP"
                docs$frequency <- "mon"
                docs$table_id <- "Amon"
                docs$grid_label <- "gn"
                docs$id <- paste(
                    docs$experiment_id,
                    member,
                    variable,
                    sep = "-"
                )
                # Unique logical files keep different members and periods
                # from being interpreted as replicas of the same input.
                docs$tracking_id <- paste0("hdl:synthetic/", docs$id)
                docs$dataset_id <- paste0("dataset-", docs$id)
                docs$instance_id <- paste0(docs$id, ".v20260101")
                docs$master_id <- docs$id
                docs
            }),
            fill = TRUE
        )
    })
    data.table::rbindlist(rows, fill = TRUE)
}
# }}}

test_that("selection evidence captures actual eligibility and explicit constraints", {
    plan <- selection_test__plan()
    future <- selection_test__catalog(plan)
    reference <- selection_test__catalog(plan, TRUE)
    saved <- NULL
    selected <- shift_resolve__resolve_cmip6_selection(
        plan,
        future,
        reference,
        record = function(value) saved <<- value
    )
    expect_identical(selected$variant_label, "r1i1p1f1")
    reason <- stats::setNames(saved$future$reason, saved$future$variant_label)
    expect_identical(
        unname(reason[paste0("r", 1:4, "i1p1f1")]),
        c(
            "selected",
            "eligible_alternative_not_selected",
            "future_coverage_incomplete",
            "no_complete_matching_reference"
        )
    )
    expect_match(
        saved$future$missing[saved$future$variant_label == "r3i1p1f1"],
        "tas"
    )
    expect_true(saved$reference_required)
    expect_length(saved$models_without_candidates, 0L)
    expect_false("reason" %in% names(future))

    explicit <- selection_test__plan("r2i1p1f1")
    selected <- shift_resolve__resolve_cmip6_selection(
        explicit,
        future,
        reference,
        record = function(value) saved <<- value
    )
    expect_identical(selected$variant_label, "r2i1p1f1")
    expect_true(all(
        saved$future$reason[saved$future$variant_label != "r2i1p1f1"] ==
            "user_member_constraint"
    ))
    expect_error(
        shift_resolve__resolve_cmip6_selection(
            plan,
            future,
            reference[0L],
            record = function(value) saved <<- value
        ),
        "Historical reference catalog is empty"
    )
    expect_equal(nrow(saved$future), 4L)
    expect_equal(nrow(saved$reference), 0L)
    expect_false(any(saved$future$selected))
})

test_that("public selection reads durable records and marks legacy absence", {
    plan <- selection_test__plan()
    saved <- NULL
    shift_resolve__resolve_cmip6_selection(
        plan,
        selection_test__catalog(plan),
        selection_test__catalog(plan, TRUE),
        record = function(value) saved <<- value
    )
    saved$phase <- "catalog"
    record <- list(
        schema_version = 1L,
        index_node = "https://example.org",
        outcome = "resolved",
        checks = list(saved),
        error = NULL
    )
    expect_identical(shift_inspect(plan, "selection")$state, "planned")
    run_id <- shift_run_store__run_register(plan)
    store <- shift_inspect__store(plan)
    on.exit(store$close(), add = TRUE)
    expect_error(
        shift_inspect(shift_get(run_id, store), "selection"),
        "after the run finishes"
    )
    shift_run_store__run_update(store, run_id, status = "failed")
    legacy <- shift_inspect(shift_get(run_id, store), "selection")
    expect_identical(legacy$state, "not_recorded")
    expect_length(legacy$attempts, 0L)
    shift_selection__persist(store, run_id, record)
    shift_selection__persist(store, run_id, record)
    store$close()
    result <- shift_inspect(run_id, "selection", store = plan@store_path)
    expect_identical(result$state, "recorded")
    expect_length(result$attempts, 1L)
    expect_length(result$attempts[[1L]]$checks, 1L)
    expect_s3_class(result$attempts[[1L]]$checks[[1L]]$future, "data.table")
    expect_identical(result$requested$climate$model, "EC-Earth3")
    expect_identical(result$requested$periods$future, 2060L)
    expect_equal(
        result$attempts[[1L]]$checks[[1L]]$future$reason,
        saved$future$reason
    )
})

test_that("shared selection records persist without changing workflow intent", {
    plan <- selection_test__plan()
    original <- shift_persist__plan_spec(plan)
    expect_null(original$stages$shared_inputs)
    plan@meta$shared_inputs <- list(index_node = "https://example.org")
    before <- shift_persist__plan_spec(plan)
    saved <- NULL
    shift_resolve__resolve_cmip6_selection(
        plan,
        selection_test__catalog(plan),
        selection_test__catalog(plan, TRUE),
        record = function(value) saved <<- value
    )
    record <- list(
        schema_version = 1L,
        index_node = "https://example.org",
        outcome = "failed",
        checks = list(saved),
        error = "Service unavailable"
    )
    plan@meta$shared_inputs$selection_records <- list(shift_persist__spec_json(
        record
    ))
    # Recreate the receipt shape used when a later session starts a batch child.
    plan@meta$shared_inputs <- jsonlite::fromJSON(
        shift_persist__spec_json(plan@meta$shared_inputs),
        simplifyVector = TRUE
    )
    expect_identical(shift_persist__plan_spec(plan), before)
    run_id <- shift_run_store__run_register(plan)
    store <- shift_inspect__store(plan)
    on.exit(store$close(), add = TRUE)
    shift_run_store__run_update(store, run_id, status = "failed")
    read <- shift_inspect(shift_get(run_id, store), "selection")
    expect_identical(read$attempts[[1L]]$error, "Service unavailable")
    expect_length(read$attempts[[1L]]$checks, 1L)
    expect_equal(
        read$attempts[[1L]]$checks[[1L]]$future$reason,
        saved$future$reason
    )
    expect_equal(nrow(read$attempts[[1L]]$checks[[1L]]$reference), 3L)
})

# Only network responses and the post-selection extraction stage are replaced.
# The public workflow executes real catalog storage, candidate resolution and
# durable run inspection on both success and service-failure paths.
test_that("public workflow keeps pre-service candidates and service outcomes", {
    skip_on_cran()
    plan <- selection_test__plan()
    docs <- data.table::rbindlist(
        list(
            selection_test__catalog(plan),
            selection_test__catalog(plan, TRUE)
        ),
        fill = TRUE
    )
    calls <- new.env(parent = emptyenv())
    calls$values <- character()
    shift_test__mock_collect_filtered(docs, calls)
    service_failed <- FALSE
    testthat::local_mocked_bindings(
        query_result__resolve_file_services = function(value, ...) {
            if (service_failed) {
                stop("Synthetic service access failure")
            }
            list(
                result = value,
                diagnostics = data.table::data.table(
                    service = "OPENDAP",
                    selected = TRUE
                )
            )
        },
        shift_extract = function(...) stop("Synthetic stop after selection"),
        .package = "epwshiftr"
    )
    error <- tryCatch(shift_run(plan, ui = shift_ui("none")), error = identity)
    expect_match(conditionMessage(error), "Synthetic stop after selection")
    read <- shift_inspect(error$run_id, "selection", store = plan@store_path)
    expect_identical(read$state, "recorded")
    expect_identical(read$attempts[[1L]]$outcome, "resolved")
    checks <- read$attempts[[1L]]$checks
    expect_identical(
        vapply(checks, `[[`, character(1L), "phase"),
        c("catalog", "services")
    )
    expect_equal(nrow(checks[[1L]]$future), 4L)
    expect_equal(nrow(checks[[2L]]$future), 1L)
    expect_true(nzchar(checks[[1L]]$query_ids$future))
    expect_false(identical(
        checks[[1L]]$query_ids$future,
        checks[[2L]]$query_ids$future
    ))

    service_failed <- TRUE
    failed_plan <- selection_test__plan()
    error <- tryCatch(
        shift_run(failed_plan, ui = shift_ui("none")),
        error = identity
    )
    read <- shift_inspect(
        error$run_id,
        "selection",
        store = failed_plan@store_path
    )
    expect_identical(read$attempts[[1L]]$outcome, "failed")
    expect_identical(read$attempts[[1L]]$failure_phase, "services")
    expect_match(read$attempts[[1L]]$error, "Synthetic service access failure")
    expect_length(read$attempts[[1L]]$checks, 1L)
    expect_true(any(read$attempts[[1L]]$checks[[1L]]$future$selected))
})

test_that("period coverage accepts neutral progress and catalog_reader ports without UI calls", {
    candidates <- data.table::data.table(
        source_id = "Model-A",
        variant_label = "r1i1p1f1",
        grid_label = "gn",
        table = list(c(tas = "day"))
    )
    events <- list()
    reader <- eligibility__catalog_reader(
        files = function(request, ...) {
            exp_id <- request@meta$experiment[[1L]]
            data.table::data.table(
                source_id = "Model-A",
                variant_label = "r1i1p1f1",
                experiment_id = exp_id,
                variable_id = "tas",
                frequency = "day",
                table_id = "day",
                grid_label = "gn",
                latest = TRUE,
                datetime_start = if (identical(exp_id, "historical")) {
                    "1995-01-01T00:00:00Z"
                } else {
                    "2050-01-01T00:00:00Z"
                },
                datetime_end = if (identical(exp_id, "historical")) {
                    "2014-12-31T23:59:59Z"
                } else {
                    "2050-12-31T23:59:59Z"
                }
            )
        }
    )
    covered <- test_dependency_originals$shift_resolve__cmip6_period_coverage(
        candidates = candidates,
        climate = shift_cmip6(model = NULL, scenarios = "ssp585"),
        transform = daily_transform("isimip3basd"),
        variables = "tas",
        frequency = c(tas = "day"),
        periods = shift_spec__periods_from_years(2050L),
        reference = shift_reference(1995:2014),
        node = "https://example.org",
        store = tempfile("coverage-port-"),
        ui = shift_ui(progress = "none"),
        progress = function(scope, scope_periods) {
            events[[length(events) + 1L]] <<- list(
                scope = scope,
                years = sort(unique(scope_periods$year))
            )
        },
        catalog_reader = reader
    )
    expect_equal(nrow(covered), 1L)
    expect_identical(covered$source_file_count, 2L)
    expect_identical(
        vapply(events, `[[`, character(1L), "scope"),
        c("Future coverage", "Historical coverage")
    )
    expect_identical(events[[1L]]$years, 2050L)
    expect_identical(events[[2L]]$years, 1995:2014)
    expect_identical(
        shift_resolve__error_summary("! First failure line\nDetails"),
        "First failure line"
    )
    expect_identical(shift_resolve__error_summary(NULL), "Unknown error.")
})

test_that("allow_partial paired OR alternatives preserve case_count and never crash with 13-vs-14 rbindlist mismatch", {
    requirements <- list(
        hurs = list("hurs", c("huss", "tas", "ps")),
        psl = list("psl", "ps")
    )
    variables <- unique(unlist(requirements, recursive = TRUE))
    scenarios <- c("ssp126", "ssp585")

    # Member r1i1p1f2: complete across both scenarios via hurs + psl (case_count = 2)
    # Member r2i1p1f2: partial (ssp126 only via huss + tas + ps, missing ssp585; case_count = 1)
    # Member r3i1p1f2: incomplete in future (tas only; retained via anti-join with case_count = 0)
    future_catalog <- data.table::rbindlist(list(
        resolvecheck__paired_catalog(
            c("hurs", "psl"),
            "ssp126",
            member = "r1i1p1f2"
        ),
        resolvecheck__paired_catalog(
            c("hurs", "psl"),
            "ssp585",
            member = "r1i1p1f2"
        ),
        resolvecheck__paired_catalog(
            c("huss", "tas", "ps"),
            "ssp126",
            member = "r2i1p1f2"
        ),
        resolvecheck__paired_catalog("tas", "ssp126", member = "r3i1p1f2")
    ))
    reference_catalog <- data.table::rbindlist(list(
        resolvecheck__paired_catalog(
            c("hurs", "psl"),
            "historical",
            member = "r1i1p1f2"
        ),
        resolvecheck__paired_catalog(
            c("huss", "tas", "ps"),
            "historical",
            member = "r2i1p1f2"
        ),
        resolvecheck__paired_catalog(
            c("hurs", "psl"),
            "historical",
            member = "r3i1p1f2"
        )
    ))

    future_partial <- shift_resolve__cmip6_partial_candidates(
        future_catalog,
        models = "Model-A",
        experiments = scenarios,
        variables = variables,
        years = 2055:2065,
        frequency = "mon",
        table = "Amon",
        requirements = requirements,
        grid = "gn"
    )
    reference_cand <- shift_resolve__cmip6_candidates(
        reference_catalog,
        models = "Model-A",
        experiments = "historical",
        variables = variables,
        years = 1995:2014,
        frequency = "mon",
        table = "Amon",
        requirements = requirements,
        grid = "gn"
    )

    paired <- shift_resolve__cmip6_paired_alternatives(
        future = future_partial,
        reference = reference_cand,
        future_catalog = future_catalog,
        reference_catalog = reference_catalog,
        models = "Model-A",
        scenarios = scenarios,
        reference_experiment = "historical",
        future_years = 2055:2065,
        reference_years = 1995:2014,
        variables = variables,
        frequency = "mon",
        table = "Amon",
        requirements = requirements,
        grid = "gn",
        allow_partial = TRUE
    )

    expect_true("case_count" %in% names(paired$future))
    expect_false(anyNA(paired$future$case_count))
    expect_identical(
        paired$future[variant_label == "r1i1p1f2"]$case_count,
        2L
    )
    expect_identical(
        paired$future[variant_label == "r2i1p1f2"]$case_count,
        1L
    )
    expect_true(paired$future[variant_label == "r2i1p1f2"]$complete)
    expect_identical(
        paired$future[variant_label == "r3i1p1f2"]$case_count,
        0L
    )
    expect_false(paired$future[variant_label == "r3i1p1f2"]$complete)

    # Downstream shift_resolve__cmip6_select() prefers max(case_count) and
    # survives NA entries in case_count without silently dropping valid rows.
    complete_pairs <- shift_resolve__cmip6_complete_pairs(
        paired$future,
        paired$reference
    )
    picked <- shift_resolve__choose_cmip6_candidates(
        complete_pairs,
        models = "Model-A",
        member = NULL,
        grid = "gn"
    )
    expect_identical(picked$variant_label, "r1i1p1f2")

    with_na <- data.table::copy(complete_pairs)
    data.table::set(
        with_na,
        i = which(with_na$variant_label == "r2i1p1f2"),
        j = "case_count",
        value = NA_integer_
    )
    picked_na <- shift_resolve__choose_cmip6_candidates(
        with_na,
        models = "Model-A",
        member = NULL,
        grid = "gn"
    )
    expect_identical(picked_na$variant_label, "r1i1p1f2")
})

# vim: fdm=marker :
