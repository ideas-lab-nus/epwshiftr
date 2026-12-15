# cli_run {{{
cli_run <- function(store, ..., quiet = TRUE) {
    args <- c(
        if (isTRUE(quiet)) "--quiet",
        if (!is.null(store)) c("--store", store),
        c(...)
    )
    epwshiftr_cli(args)
}
# }}}

# cli_test_store {{{
cli_test_store <- function(label = "cli query", track = TRUE) {
    dir <- tempfile("esg-store-")
    store <- EsgStore$new(dir)
    query_id <- store$add_query(
        esg_query("https://example.org")$experiment_id("ssp585")$variable_id(
            "tas"
        )$limit(1L),
        label = label,
        track = track
    )
    list(dir = dir, store = store, query_id = query_id)
}
# }}}

# cli_test_mock_query_collect {{{
cli_test_mock_query_collect <- function(file_docs, env = parent.frame()) {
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
            response <- esgf_test__response(file_docs)
            params$fields(c(
                query_param__value(params$fields()),
                required_fields
            ))
            list(
                response = response,
                docs = response$response$docs,
                parameter = params
            )
        },
        .package = "epwshiftr",
        .env = env
    )
}
# }}}

# cli_shift_test_write_config {{{
cli_shift_test_write_config <- function(
    config,
    path = tempfile(fileext = ".json")
) {
    jsonlite::write_json(
        config,
        path,
        auto_unbox = TRUE,
        pretty = TRUE,
        null = "null"
    )
    path
}
# }}}

# Under `pkgload::load_all()` (no installed `Meta/package.rds`), force
# `source__apply()` to run serially (`epwshiftr.execution.workers = 1L`) so background
# mirai workers do not fail to load an uninstalled source tree.
# test_local_serial_source_apply {{{
test_local_serial_source_apply <- function(env = parent.frame()) {
    pkg_installed <- file.exists(file.path(
        getNamespaceInfo(asNamespace("epwshiftr"), "path"),
        "Meta",
        "package.rds"
    ))
    if (isTRUE(pkg_installed)) {
        return(invisible(FALSE))
    }
    orig_source_apply <- source__apply
    testthat::local_mocked_bindings(
        source__apply = function(
            jobs,
            read,
            collect,
            on_error = NULL,
            reporter = NULL,
            ...
        ) {
            withr::with_options(
                list(epwshiftr.execution.workers = 1L),
                orig_source_apply(
                    jobs = jobs,
                    read = read,
                    collect = collect,
                    on_error = on_error,
                    reporter = NULL
                )
            )
        },
        .package = "epwshiftr",
        .env = env
    )
    invisible(TRUE)
}
# }}}

# cli_shift_test_config {{{
cli_shift_test_config <- function(
    path,
    store = NULL,
    epw = get_cache_epw(),
    epw_hint = NULL
) {
    if (is.null(epw_hint)) {
        base_dir <- file.path(dirname(path), "baselines")
        dir.create(base_dir, recursive = TRUE, showWarnings = FALSE)
        epw_name <- paste0(tools::file_path_sans_ext(basename(path)), ".epw")
        epw_dest <- file.path(base_dir, epw_name)
        file.copy(epw, epw_dest, overwrite = TRUE)
        epw_hint <- file.path("baselines", epw_name)
    }

    config <- list(
        `$schema` = REPRO_SPEC_SCHEMA_URI,
        schema_version = REPRO_SCHEMA_VERSION,
        pipeline = "future_epw",
        sites = list(list(
            id = "Singapore",
            epw_hint = epw_hint
        )),
        sources = list(
            cmip6 = list(
                provider = "cmip6",
                model = repro__json_array("EC-Earth3"),
                scenarios = repro__json_array("ssp585"),
                member = repro__json_array("r1i1p1f1"),
                grid = "gr",
                frequency = "mon",
                table = "Amon",
                index_nodes = repro__json_array("https://example.org"),
                common = TRUE
            )
        ),
        periods = list(`2060s` = repro__json_array(2060L)),
        transforms = list(list(
            scale = "monthly",
            method = "epwshiftr"
        )),
        reference = NULL,
        calibration = NULL,
        aggregate = NULL,
        control = list(
            strict = FALSE,
            allow_partial = FALSE,
            extraction_method = "nearest",
            output_layout = "flat",
            download = "auto"
        )
    )
    invisible(cli_shift_test_write_config(config, path))
}
# }}}

# cli_shift_test_mock_monthly_fixtures {{{
cli_shift_test_mock_monthly_fixtures <- function(env = parent.frame()) {
    variables <- epw_morph_variables(
        transform__recipe(monthly_transform("epwshiftr"))
    )
    files <- stats::setNames(
        vapply(
            variables,
            function(variable_id) {
                path <- tempfile(fileext = ".nc")
                write_local_cmip6_netcdf_fixture(
                    path,
                    2060L,
                    variable_id = variable_id,
                    frequency = "mon"
                )
                path
            },
            character(1L)
        ),
        variables
    )
    withr::defer(unlink(files), envir = env)
    docs <- data.table::rbindlist(
        lapply(variables, function(variable_id) {
            esgf_test__file_docs(
                basename(files[[variable_id]]),
                opendap_url = files[[variable_id]],
                download_url = files[[variable_id]],
                variable_id = variable_id,
                frequency = "mon",
                table_id = "Amon"
            )
        }),
        fill = TRUE
    )
    # Each synthetic variable represents a separate CMIP6 File identity.
    future_id <- paste0("future-", docs$variable_id)
    data.table::set(docs, j = "dataset_id", value = future_id)
    data.table::set(docs, j = "master_id", value = future_id)
    data.table::set(
        docs,
        j = "instance_id",
        value = paste0(future_id, ".v20260101")
    )
    data.table::set(
        docs,
        j = "tracking_id",
        value = paste0("hdl:21.14100/", future_id)
    )
    data.table::set(docs, j = "id", value = paste0(docs$title, "|", future_id))
    data.table::set(
        docs,
        j = "checksum",
        value = vapply(
            files[docs$variable_id],
            checksum_file,
            character(1L),
            algo = "sha256"
        )
    )
    test_local_serial_source_apply(env = env)
    calls <- shift_test__mock_collect(docs, env = env)
    calls$files <- files
    calls
}
# }}}

# cli_shift_test_store_with_query {{{
cli_shift_test_store_with_query <- function(nc) {
    dir <- tempfile("esg-store-")
    store <- EsgStore$new(dir)
    docs <- esgf_test__file_docs(
        basename(nc),
        opendap_url = nc,
        download_url = nc
    )
    query_id <- store$add_files(esgf_test__file_result(docs))
    store$close()
    list(dir = dir, query_id = query_id)
}
# }}}

# cli_shift_test_store_with_extract {{{
cli_shift_test_store_with_extract <- function(nc) {
    setup <- cli_shift_test_store_with_query(nc)
    plan <- cli_run(
        setup$dir,
        "extract",
        "plan",
        "--query",
        setup$query_id,
        "--site-id",
        "SIN",
        "--lon",
        "103.98",
        "--lat",
        "1.37",
        "--time",
        "2060-01-01T00:00:00Z,2060-12-31T23:59:59Z",
        "--variable",
        "tas"
    )
    run <- cli_run(
        setup$dir,
        "extract",
        "run",
        "--plan",
        paste(plan$result$plan_id, collapse = ",")
    )
    testthat::expect_equal(plan$status, 0L)
    testthat::expect_equal(run$status, 0L)
    testthat::expect_true(all(run$result$status == "done"))
    c(setup, list(plan_id = plan$result$plan_id))
}
# }}}

# vim: fdm=marker :
