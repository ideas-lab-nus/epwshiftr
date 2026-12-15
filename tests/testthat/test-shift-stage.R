# Plan against shared local catalogs; no live ESGF request is needed.
test_local_dependencies(list(
    availability = test_cmip6_availability,
    shift_resolve__cmip6_period_coverage = test_cmip6_period_coverage
))

stage_test__site <- function() {
    shift_site(
        "SIN",
        lon = 103.98,
        lat = 1.37,
        label = "singapore",
        epw = get_cache_epw()
    )
}

stage_test__calls <- function() {
    calls <- new.env(parent = emptyenv())
    calls$values <- character()
    calls$file_fields <- list()
    calls
}

stage_test__file_env <- environment()
stage_test__cache_dir <- withr::local_tempdir(
    pattern = "stage-extract-cache-",
    .local_envir = stage_test__file_env
)
withr::local_options(
    list(epwshiftr.dir.cache = stage_test__cache_dir),
    .local_envir = stage_test__file_env
)

stage_test__nc_fixtures <- local({
    cache_dir <- NULL
    files <- new.env(parent = emptyenv())
    function(variables, year, frequency = "day") {
        if (is.null(cache_dir) || !dir.exists(cache_dir)) {
            cache_dir <<- withr::local_tempdir(
                pattern = "stage-nc-",
                .local_envir = stage_test__file_env
            )
            files <<- new.env(parent = emptyenv())
        }
        stats::setNames(
            vapply(
                variables,
                function(variable_id) {
                    freq <- if (length(frequency) == 1L) {
                        frequency
                    } else {
                        frequency[[variable_id]]
                    }
                    key <- sprintf("%s_%d_%s", variable_id, year, freq)
                    path <- files[[key]]
                    if (is.null(path) || !file.exists(path)) {
                        path <- file.path(cache_dir, paste0(key, ".nc"))
                        write_local_cmip6_netcdf_fixture(
                            path,
                            year,
                            variable_id = variable_id,
                            frequency = freq
                        )
                        files[[key]] <- path
                    }
                    path
                },
                character(1L)
            ),
            variables
        )
    }
})

stage_test__file_docs <- function(
    paths,
    prefix = NULL,
    frequency = NULL,
    table_id = NULL,
    datetime_start = NULL,
    datetime_end = NULL,
    activity_id = NULL,
    experiment_id = NULL
) {
    docs <- data.table::rbindlist(
        lapply(names(paths), function(variable_id) {
            args <- list(
                basename(paths[[variable_id]]),
                opendap_url = paths[[variable_id]],
                download_url = paths[[variable_id]],
                variable_id = variable_id
            )
            if (!is.null(datetime_start)) {
                args$datetime_start <- datetime_start
            }
            if (!is.null(datetime_end)) {
                args$datetime_end <- datetime_end
            }
            row <- do.call(esgf_test__file_docs, args)
            if (!is.null(frequency)) {
                row$frequency <- frequency
            }
            if (!is.null(table_id)) {
                row$table_id <- table_id
            }
            row
        }),
        fill = TRUE
    )
    if (!is.null(activity_id)) {
        data.table::set(docs, j = "activity_id", value = activity_id)
    }
    if (!is.null(experiment_id)) {
        data.table::set(docs, j = "experiment_id", value = experiment_id)
    }
    if (!is.null(prefix)) {
        tag <- paste0(prefix, "-", docs$variable_id)
        data.table::set(docs, j = "dataset_id", value = tag)
        data.table::set(docs, j = "master_id", value = tag)
        data.table::set(
            docs,
            j = "instance_id",
            value = paste0(tag, ".v20260101")
        )
        data.table::set(
            docs,
            j = "tracking_id",
            value = paste0("hdl:21.14100/", tag)
        )
        data.table::set(docs, j = "id", value = paste0(docs$title, "|", tag))
    }
    docs
}

test_that("shift diagnostics normalize empty partial tables", {
    partial <- data.table::data.table(
        stage = character(),
        severity = character()
    )
    diagnostics <- shift_stage__diagnostics_normalize(partial)

    expect_equal(nrow(diagnostics), 0L)
    expect_identical(diagnostics$code, character())
})

test_that("shift_inspect__with_store closes opened stores on return and error", {
    closed <- 0L
    fake_store <- structure(
        list(
            path = tempfile("fake-store-"),
            close = function() {
                closed <<- closed + 1L
                invisible(NULL)
            }
        ),
        class = "EsgStore"
    )
    testthat::local_mocked_bindings(
        shift_inspect__store = function(x, create = FALSE) fake_store
    )
    stage <- shift_stage__new(
        ShiftFiles,
        "files",
        store_path = fake_store$path,
        ids = list(query_id = "q-1")
    )
    expect_identical(
        shift_inspect__with_store(stage, function(store) store$path),
        fake_store$path
    )
    expect_identical(closed, 1L)
    expect_error(
        shift_inspect__with_store(stage, function(store) stop("boom")),
        "boom"
    )
    expect_identical(closed, 2L)
    # Caller-owned EsgStore instances stay open.
    expect_identical(
        shift_inspect__with_store(fake_store, function(store) store$path),
        fake_store$path
    )
    expect_identical(closed, 2L)
})

test_that("morph case failures update only their matching public case", {
    cases <- data.table::data.table(
        source_id = "IPSL-CM6A-LR",
        experiment_id = c("ssp126", "ssp585"),
        variant_label = "r1i1p1f1",
        grid_label = "gr",
        period = "2050",
        status = "ready",
        missing_reason = NA_character_
    )
    morph_cases <- data.table::copy(cases)
    data.table::set(morph_cases, j = "status", value = c("failed", "completed"))
    data.table::set(
        morph_cases,
        j = "last_error",
        value = c("bounded target failed", NA_character_)
    )

    updated <- shift_run__apply_morph_case_status(cases, morph_cases)

    expect_identical(updated$status, c("failed", "ready"))
    expect_identical(
        updated$missing_reason,
        c("bounded target failed", NA_character_)
    )
})

test_that("shift_extract() fallback policy is available from collected files", {
    skip_on_cran()

    nc <- stage_test__nc_fixtures("tas", 2060L)[["tas"]]

    docs <- esgf_test__file_docs(
        basename(nc),
        download_url = sprintf("https://example.org/%s", basename(nc)),
        include_opendap = FALSE
    )
    docs$size <- file.info(nc)$size
    # This queued target has no GET receipt: only the fixture publisher's
    # expected content hash can authorize reusing the manually placed bytes.
    data.table::set(docs, j = "checksum", value = checksum_file(nc))
    data.table::set(docs, j = "checksum_type", value = "SHA256")

    calls <- stage_test__calls()
    shift_test__mock_collect(docs, calls)

    req <- shift_request(
        project = "CMIP6",
        scenarios = "ssp585",
        variables = "tas",
        frequency = "day"
    )
    site <- stage_test__site()
    files <- shift_collect(req, store = tempfile("shift-store-"))
    periods <- epw_morph_periods(`2060s` = 2060L)
    time <- c("2060-01-02T00:00:00Z", "2060-01-03T23:59:59Z")

    remote_only <- shift_extract(
        files,
        sites = site,
        periods = periods,
        time = time,
        fallback = "error"
    )
    expect_equal(shift_status(remote_only), "blocked")
    expect_true(any(
        shift_inspect(remote_only, "coverage")$status %in% "failed"
    ))
    expect_match(
        paste(
            shift_inspect(remote_only, "diagnostics")$message,
            collapse = "\n"
        ),
        "OPeNDAP is not available"
    )

    queued <- shift_download(files, run = FALSE, check = FALSE)
    task <- data.table::as.data.table(queued)[1L]
    target <- task$target_path[[1L]]
    if (!shift_test__is_absolute_path(target)) {
        target <- file.path(files@store_path, target)
    }
    dir.create(dirname(target), recursive = TRUE, showWarnings = FALSE)
    expect_true(file.copy(nc, target, overwrite = TRUE))

    local_fallback <- shift_extract(
        files,
        sites = site,
        periods = periods,
        time = time,
        fallback = "auto"
    )
    expect_equal(
        shift_status(local_fallback),
        "extracted",
        info = paste(
            shift_inspect(local_fallback, "diagnostics")$message,
            collapse = "\n"
        )
    )
    expect_true(all(shift_inspect(local_fallback, "coverage")$complete))
    store <- shift_inspect__store(files)
    withr::defer(store$close())
    artifact <- store$query(
        "SELECT metadata_json FROM artifact WHERE kind = 'extract' ORDER BY artifact_id"
    )
    receipt <- jsonlite::fromJSON(
        artifact$metadata_json,
        simplifyVector = FALSE
    )$source_lineage$receipt
    expect_true(receipt$checksum_verified)
    expect_null(receipt$source_url)
    expect_identical(receipt$local_sha256, checksum_file(nc))
})

test_that("humidity fallback persists a canonical hurs extraction artifact", {
    skip_on_cran()

    variables <- c("huss", "tas", "ps", "snd")
    paths <- stage_test__nc_fixtures(
        variables,
        2060L,
        frequency = c(huss = "day", tas = "day", ps = "day", snd = "mon")
    )
    docs <- stage_test__file_docs(paths, prefix = "humidity")
    # Model the production layout where optional snow depth is a separate
    # complete identity that has no atmospheric humidity source variables.
    snd_rows <- which(docs$variable_id == "snd")
    data.table::set(docs, i = snd_rows, j = "frequency", value = "mon")
    data.table::set(docs, i = snd_rows, j = "table_id", value = "LImon")

    calls <- stage_test__calls()
    shift_test__mock_collect(docs, calls)

    request <- shift_request(
        project = "CMIP6",
        scenarios = "ssp585",
        variables = variables,
        frequency = "day"
    )
    climate <- request |>
        shift_collect(store = tempfile("shift-derived-hurs-store-")) |>
        shift_extract(
            sites = stage_test__site(),
            periods = epw_morph_periods(`2060s` = 2060L),
            time = c("2060-01-01T00:00:00Z", "2060-01-31T23:59:59Z"),
            fallback = "error"
        )
    derived <- shift_climate__derive_hurs_climate(
        climate,
        epw_morph_recipe("original_morphing")
    )
    coverage <- shift_inspect(derived, "coverage")
    hurs <- coverage[variable_id == "hurs"]
    snd <- coverage[variable_id == "snd"]
    data <- shift_data(derived, variables = "hurs")

    expect_equal(nrow(hurs), 1L)
    expect_true(hurs$complete[[1L]])
    expect_equal(nrow(snd), 1L)
    expect_identical(snd$table_id[[1L]], "LImon")
    expect_true(all(data$units == "%"))
    expect_true(all(is.finite(data$value)))
    expect_true(all(data$derived_from == "huss,tas,ps"))
    expect_true(all(data$value > 0 & data$value < 150))

    artifact <- shift_inspect__with_store(derived, function(store) {
        artifact_id <- store$query(sprintf(
            "SELECT artifact_id FROM extraction_result WHERE plan_id = %s LIMIT 1",
            ddb_literal(priv(store)$conn, hurs$plan_id[[1L]])
        ))$artifact_id[[1L]]
        store$query(sprintf(
            "SELECT metadata_json FROM artifact WHERE artifact_id = %s",
            ddb_literal(priv(store)$conn, artifact_id)
        ))
    })
    expect_match(artifact$metadata_json[[1L]], "huss,tas,ps")

    reused <- shift_climate__derive_hurs_climate(
        derived,
        epw_morph_recipe("original_morphing"),
        resume = TRUE
    )
    expect_equal(
        shift_inspect__ids(reused)$plan_id,
        shift_inspect__ids(derived)$plan_id
    )
})

test_that("shift_morph() uses complete extraction plans by default", {
    skip_on_cran()

    nc <- stage_test__nc_fixtures("tas", 2060L)[["tas"]]

    good <- esgf_test__file_docs(
        basename(nc),
        opendap_url = nc,
        download_url = nc,
        variable_id = "tas"
    )
    bad <- esgf_test__file_docs(
        "hurs_missing_opendap.nc",
        opendap_url = "https://example.org/hurs_missing_opendap.nc",
        download_url = "https://example.org/hurs_missing_opendap.nc",
        variable_id = "hurs",
        include_opendap = FALSE
    )
    docs <- data.table::rbindlist(list(good, bad), fill = TRUE)

    calls <- stage_test__calls()
    shift_test__mock_collect(docs, calls)

    req <- shift_request(
        project = "CMIP6",
        scenarios = "ssp585",
        variables = c("tas", "hurs"),
        frequency = "day"
    )
    climate <- req |>
        shift_collect(
            store = tempfile("shift-store-"),
            label = "complete-subset"
        ) |>
        shift_extract(
            sites = stage_test__site(),
            periods = epw_morph_periods(`2060s` = 2060L),
            time = c("2060-01-01T00:00:00Z", "2060-12-31T23:59:59Z"),
            fallback = "error"
        )

    coverage <- shift_inspect(climate, "coverage")
    expect_true(any(coverage$complete))
    expect_true(any(!coverage$complete))

    transform <- daily_transform("epwshiftr", variables = "temperature")
    expect_warning(
        morphed <- shift_morph(
            climate,
            transform = transform,
            reference = climate,
            strict = FALSE
        ),
        "experimental"
    )
    expect_warning(
        blocked <- shift_morph(
            climate,
            transform = transform,
            reference = climate,
            strict = FALSE,
            complete_only = FALSE,
            overwrite = TRUE
        ),
        "experimental"
    )

    expect_equal(
        shift_inspect__ids(morphed)$plan_id,
        coverage$plan_id[coverage$complete]
    )
    expect_true(any(
        shift_inspect(morphed, "diagnostics")$code %in%
            "ignored_incomplete_extraction"
    ))
    expect_equal(shift_status(morphed), "morphed")
    expect_equal(shift_status(blocked), "blocked")
})

test_that("shift_morph() resolves automatic and manual historical references", {
    skip_on_cran()

    variables <- epw_morph_variables(
        transform__recipe(monthly_transform("original_morphing"))
    )
    future_nc <- stage_test__nc_fixtures(variables, 2060L, frequency = "mon")
    reference_nc <- stage_test__nc_fixtures(variables, 1995L, frequency = "mon")

    future_docs <- stage_test__file_docs(
        future_nc,
        prefix = "future",
        frequency = "mon",
        table_id = "Amon"
    )
    reference_docs <- stage_test__file_docs(
        reference_nc,
        prefix = "historical",
        frequency = "mon",
        table_id = "Amon",
        datetime_start = "1995-01-01T00:00:00Z",
        datetime_end = "1995-12-31T23:59:59Z",
        activity_id = "CMIP",
        experiment_id = "historical"
    )
    calls <- stage_test__calls()
    shift_test__mock_collect_sequence(list(future_docs, reference_docs), calls)

    req <- shift_request(
        project = "CMIP6",
        scenarios = "ssp585",
        variables = variables,
        frequency = "mon"
    )
    store_path <- tempfile("shift-store-")
    future_periods <- epw_morph_periods(`2060s` = 2060L)
    reference_periods <- epw_morph_periods(reference = 1995L)

    climate <- req |>
        shift_collect(
            store = store_path,
            label = "future",
            ui = shift_ui("none")
        ) |>
        shift_extract(
            sites = stage_test__site(),
            periods = future_periods,
            variables = variables,
            ui = shift_ui("none")
        )

    transform <- monthly_transform("original_morphing")
    collect_count_before_baseline <- length(calls$collect_times)
    baseline_reference <- shift_morph(
        climate,
        transform = monthly_transform("epwshiftr"),
        strict = TRUE,
        overwrite = TRUE,
        ui = shift_ui("none")
    )
    expect_true(S7::S7_inherits(baseline_reference, ShiftMorphed))
    expect_null(baseline_reference@meta$reference)
    expect_equal(length(calls$collect_times), collect_count_before_baseline)
    missing_reference <- shift_inspect__with_store(climate, function(store) {
        morpher <- epw_morpher(
            store = store,
            epw = get_cache_epw(),
            transform = transform
        )
        morpher$preflight(
            plan_id = shift_inspect__ids(climate)$plan_id,
            periods = future_periods,
            strict = FALSE
        )
    })
    expect_true(any(missing_reference$code == "missing_reference_climate"))
    auto <- shift_morph(
        climate,
        transform = transform,
        reference = shift_reference(1995L),
        strict = TRUE,
        overwrite = TRUE,
        ui = shift_ui("none")
    )
    historical_collect_times <- calls$collect_times[3:4]
    expect_equal(
        vapply(historical_collect_times, `[[`, character(1L), "type"),
        c("Dataset", "File")
    )
    expect_true(all(vapply(
        historical_collect_times,
        function(x) {
            is.null(x$datetime_start) && is.null(x$datetime_stop)
        },
        logical(1L)
    )))
    reference_climate <- auto@meta$reference
    reference_ids <- shift_inspect__ids(reference_climate)
    plan_reference <- shift_reference(
        plan_id = reference_ids$plan_id,
        periods = reference_periods
    )
    manual <- shift_morph(
        climate,
        transform = transform,
        reference = reference_climate,
        strict = TRUE,
        ui = shift_ui("none")
    )
    manual_plan <- shift_morph(
        climate,
        transform = transform,
        reference = plan_reference,
        strict = TRUE,
        ui = shift_ui("none")
    )

    expect_true(S7::S7_inherits(auto, ShiftMorphed))
    expect_true(S7::S7_inherits(reference_climate, ShiftClimate))
    expect_true(S7::S7_inherits(auto@meta$reference_spec, ShiftReferenceSpec))
    expect_equal(auto@meta$reference_spec@mode, "historical")
    expect_equal(shift_status(auto), "morphed")
    expect_equal(shift_status(reference_climate), "extracted")
    reference_rows <- shift_inspect__with_store(
        reference_climate,
        function(store) {
            shift_inspect__extraction_result_rows(store, reference_ids$plan_id)
        }
    )
    expect_equal(unique(reference_rows$experiment_id), "historical")
    expect_equal(shift_status(manual), "morphed")
    expect_equal(shift_status(manual_plan), "morphed")
    expect_error(
        shift_morph(
            climate,
            transform = monthly_transform("epwshiftr"),
            calibration = reference_climate
        ),
        "does not use.*calibration"
    )
    expect_true(sum(calls$values %in% "File") >= 2L)
})

test_that("ShiftRun handles continue directly across manual stage APIs", {
    skip_on_cran()

    nc <- stage_test__nc_fixtures("tas", 2060L)[["tas"]]
    docs <- stage_test__file_docs(c(tas = nc), prefix = "run-pipe")
    calls <- stage_test__calls()
    shift_test__mock_collect(docs, calls)

    req <- shift_request(
        project = "CMIP6",
        scenarios = "ssp585",
        variables = "tas",
        frequency = "day"
    )
    site <- stage_test__site()
    store_path <- tempfile("shift-run-pipe-store-")
    export_dir <- tempfile("shift-run-pipe-export-")
    on.exit(unlink(c(store_path, export_dir), recursive = TRUE), add = TRUE)

    files <- shift_collect(req, store = store_path, ui = shift_ui("none"))
    run_id <- files@ids$run_id
    run_files <- shift_get(run_id, store = store_path)

    expect_error(
        shift_morph(
            run_files,
            transform = daily_transform("epwshiftr", variables = "temperature"),
            strict = FALSE,
            ui = shift_ui("none")
        ),
        "currently at stage.*files.*ShiftFiles"
    )

    climate <- run_files |>
        shift_extract(
            sites = site,
            periods = epw_morph_periods(`2060s` = 2060L),
            time = c("2060-01-01T00:00:00Z", "2060-12-31T23:59:59Z"),
            ui = shift_ui("none")
        )
    expect_true(S7::S7_inherits(climate, ShiftClimate))
    expect_identical(climate@ids$run_id, run_id)

    expect_warning(
        morphed <- shift_get(run_id, store = store_path) |>
            shift_morph(
                transform = daily_transform(
                    "epwshiftr",
                    variables = "temperature"
                ),
                reference = climate,
                strict = FALSE,
                ui = shift_ui("none")
            ),
        "experimental"
    )
    expect_true(S7::S7_inherits(morphed, ShiftMorphed))
    expect_identical(morphed@ids$run_id, run_id)

    epws <- shift_get(run_id, store = store_path) |>
        shift_write(dir = "shift-epw", ui = shift_ui("none"))
    expect_true(S7::S7_inherits(epws, ShiftOutputs))
    expect_identical(epws@ids$run_id, run_id)
    expect_identical(
        shift_status(shift_get(run_id, store = store_path)),
        "waiting"
    )

    exported <- shift_get(run_id, store = store_path) |>
        shift_write(dir = export_dir, ui = shift_ui("none"))
    expect_true(S7::S7_inherits(exported, ShiftOutputs))
    expect_identical(exported@ids$run_id, run_id)
    expect_true(all(file.exists(shift_outputs(exported)$export_path)))
    expect_identical(
        shift_status(shift_get(run_id, store = store_path)),
        "completed"
    )

    # ShiftRun also bridges shift_download() -> shift_extract() via ShiftDownload.
    store_dl <- tempfile("shift-run-dl-store-")
    on.exit(unlink(store_dl, recursive = TRUE), add = TRUE)
    files_dl <- shift_collect(req, store = store_dl, ui = shift_ui("none"))
    dl_run_id <- files_dl@ids$run_id
    dl <- shift_get(dl_run_id, store = store_dl) |>
        shift_download(run = FALSE, check = FALSE, ui = shift_ui("none"))
    expect_true(S7::S7_inherits(dl, ShiftDownload))
    expect_identical(dl@ids$run_id, dl_run_id)
    climate_dl <- shift_get(dl_run_id, store = store_dl) |>
        shift_extract(
            sites = site,
            periods = epw_morph_periods(`2060s` = 2060L),
            time = c("2060-01-02T00:00:00Z", "2060-01-03T23:59:59Z"),
            ui = shift_ui("none")
        )
    expect_true(S7::S7_inherits(climate_dl, ShiftClimate))
    expect_identical(climate_dl@ids$run_id, dl_run_id)
})

test_that("shift_write() exports ShiftOutputs without rewriting store EPWs", {
    skip_on_cran()

    nc <- stage_test__nc_fixtures("tas", 2060L)[["tas"]]
    docs <- stage_test__file_docs(c(tas = nc), prefix = "export-outputs")
    calls <- stage_test__calls()
    shift_test__mock_collect(docs, calls)

    req <- shift_request(
        project = "CMIP6",
        scenarios = "ssp585",
        variables = "tas",
        frequency = "day"
    )
    site <- stage_test__site()
    store_path <- tempfile("shift-export-store-")
    export_dir <- tempfile("shift-export-dir-")
    export_dir2 <- tempfile("shift-export-dir2-")
    on.exit(
        unlink(c(store_path, export_dir, export_dir2), recursive = TRUE),
        add = TRUE
    )

    climate <- shift_collect(req, store = store_path, ui = shift_ui("none")) |>
        shift_extract(
            sites = site,
            periods = epw_morph_periods(`2060s` = 2060L),
            time = c("2060-01-01T00:00:00Z", "2060-12-31T23:59:59Z"),
            ui = shift_ui("none")
        )
    expect_warning(
        morphed <- shift_morph(
            climate,
            transform = daily_transform("epwshiftr", variables = "temperature"),
            reference = climate,
            strict = FALSE,
            ui = shift_ui("none")
        ),
        "experimental"
    )
    epws <- shift_write(morphed, dir = "shift-epw", ui = shift_ui("none"))
    store_files <- file.path(store_path, shift_outputs(epws)$path)
    expect_true(all(file.exists(store_files)))

    export_dir_flat <- withr::local_tempdir()
    flat_out <- shift_write(
        morphed,
        dir = "shift-epw-flat",
        separate = FALSE,
        export_dir = export_dir_flat,
        ui = shift_ui("none")
    )
    reopened_flat <- shift_outputs(shift_get(flat_out))
    expect_identical(
        dirname(reopened_flat$export_path[[1L]]),
        normalizePath(export_dir_flat, winslash = "/", mustWork = TRUE)
    )
    expect_equal(
        nrow(shift_check(shift_get(flat_out))[severity == "error"]),
        0L
    )

    expect_error(
        shift_write(epws, ui = shift_ui("none")),
        "requires a target directory"
    )
    expect_error(
        shift_write(
            epws,
            dir = export_dir,
            export_dir = export_dir2,
            ui = shift_ui("none")
        ),
        "only one of `dir` or `export_dir`"
    )

    exported <- NULL
    exported2 <- NULL
    local({
        testthat::local_mocked_bindings(
            epw_morpher = function(...) {
                stop("Store EPWs should not be rewritten")
            }
        )
        exported <<- shift_write(epws, dir = export_dir, ui = shift_ui("none"))
        expect_true(S7::S7_inherits(exported, ShiftOutputs))
        expect_true(all(file.exists(shift_outputs(exported)$export_path)))
        expect_identical(
            normalizePath(
                exported@meta$export_dir,
                winslash = "/",
                mustWork = TRUE
            ),
            normalizePath(export_dir, winslash = "/", mustWork = TRUE)
        )
        expect_identical(shift_status(shift_get(exported)), "completed")

        exported2 <<- shift_write(
            epws,
            export_dir = export_dir2,
            ui = shift_ui("none")
        )
        expect_true(all(file.exists(shift_outputs(exported2)$export_path)))

        # Secondary exports leave the prior internal-only stage isolated, and content
        # mismatches abort without overwrite = TRUE.
        expect_true(all(is.na(shift_outputs(epws)$export_path)))
        writeLines("TAMPERED", shift_outputs(exported2)$export_path[[1L]])
        expect_error(
            shift_write(
                epws,
                dir = export_dir2,
                overwrite = FALSE,
                resume = TRUE,
                ui = shift_ui("none")
            ),
            "different content"
        )
        unlink(shift_outputs(exported)$export_path)
        expect_equal(nrow(shift_check(epws)[severity == "error"]), 0L)
    })

    # Reusing the same epw_output row for an internal-only shift_write() clears
    # secondary export fields across both the returned and reopened handles.
    unlink(shift_outputs(exported2)$export_path)
    epws_int_reuse <- shift_write(
        morphed,
        dir = "shift-epw",
        ui = shift_ui("none")
    )
    reopened_int <- shift_persist__stage_from_ref(
        shift_persist__stage_ref(epws_int_reuse)
    )
    expect_true(all(is.na(shift_outputs(epws_int_reuse)$export_path)))
    expect_true(all(is.na(shift_outputs(reopened_int)$export_path)))
    expect_equal(nrow(shift_check(reopened_int)[severity == "error"]), 0L)

    # Directory targets are rejected before export writes or backups mutate them.
    dir_collide <- withr::local_tempdir()
    tgt_dir <- shift_export__export_target_path(
        shift_outputs(epws)[1L],
        dir = dir_collide,
        separate = TRUE
    )
    dir.create(tgt_dir, recursive = TRUE, showWarnings = FALSE)
    expect_error(
        shift_write(
            epws,
            dir = dir_collide,
            overwrite = TRUE,
            ui = shift_ui("none")
        ),
        "existing directory"
    )
    expect_true(dir.exists(tgt_dir))

    # morph_store__epw_output_file_valid() matches shift_check() require_integrity = TRUE.
    ext_only_row <- data.table::copy(shift_outputs(exported)[1L])
    data.table::set(ext_only_row, j = "export_sha256", value = NA_character_)
    data.table::set(ext_only_row, j = "export_size", value = NA_real_)
    data.table::set(ext_only_row, j = "artifact_id", value = NA_character_)
    ext_file <- file.path(withr::local_tempdir(), "no-meta.epw")
    writeLines("EPW-PLACEHOLDER", ext_file)
    data.table::set(ext_only_row, j = "export_path", value = ext_file)
    expect_false(morph_store__epw_output_file_valid(
        ext_only_row,
        store_path,
        check_export = TRUE
    ))
    expect_true(morph_store__epw_output_file_valid(
        ext_only_row,
        store_path,
        check_export = TRUE,
        require_integrity = FALSE
    ))
})

test_that("shift_extract() accepts named-list periods and shift_inspect() respects refresh", {
    skip_on_cran()

    nc <- stage_test__nc_fixtures("tas", 2060L)[["tas"]]
    docs <- stage_test__file_docs(c(tas = nc), prefix = "named-periods")
    calls <- stage_test__calls()
    shift_test__mock_collect(docs, calls)

    req <- shift_request(
        project = "CMIP6",
        scenarios = "ssp585",
        variables = "tas",
        frequency = "day"
    )
    site <- stage_test__site()
    store_root <- withr::local_tempdir("shift-named-periods-")

    climate <- shift_collect(req, store = store_root, ui = shift_ui("none")) |>
        shift_extract(
            sites = site,
            periods = list(p2060 = 2060L),
            time = c("2060-01-01T00:00:00Z", "2060-12-31T23:59:59Z"),
            ui = shift_ui("none")
        )
    expect_s7_class(climate, ShiftClimate)
    expect_identical(unique(climate@meta$periods$period), "p2060")
    expect_identical(climate@meta$periods$year, 2060L)
    expect_identical(
        shift_persist__periods_value(list(p2060 = 2060L)),
        list(p2060 = 2060L)
    )

    run <- shift_get(climate)
    expect_s7_class(run, ShiftRun)

    # shift_inspect() with refresh = FALSE avoids reloading ShiftRun from disk
    # across explain, selection, and logs views.
    reload_calls <- 0L
    orig_run_get <- shift_run_store__run_get
    testthat::local_mocked_bindings(
        shift_run_store__run_get = function(...) {
            reload_calls <<- reload_calls + 1L
            orig_run_get(...)
        }
    )
    expect_s3_class(
        shift_inspect(run, "explain", refresh = FALSE),
        "data.table"
    )
    expect_type(shift_inspect(run, "selection", refresh = FALSE), "list")
    expect_s3_class(shift_inspect(run, "logs", refresh = FALSE), "data.table")
    expect_identical(reload_calls, 0L)

    # Calling shift_inspect() with a character run ID reloads exactly once.
    reload_calls <- 0L
    expect_s3_class(
        shift_inspect(run@ids$run_id, "explain", store = store_root),
        "data.table"
    )
    expect_identical(reload_calls, 1L)

    expect_error(
        shift_inspect(climate, "explain"),
        "shift_inspect.*expects"
    )
})

test_that("shift_get() does not treat a non-batch store directory matching id as a batch", {
    parent <- withr::local_tempdir("shift-get-collision-")
    run_id <- "run_same_name"
    store_dir <- file.path(parent, run_id)
    dir.create(store_dir, recursive = TRUE)

    called_batch <- FALSE
    called_run <- FALSE
    testthat::local_mocked_bindings(
        shift_batch_get = function(...) {
            called_batch <<- TRUE
            stop("Should not dispatch to shift_batch_get")
        },
        shift_run_store__run_get = function(id, store = NULL) {
            called_run <<- TRUE
            list(id = id, store = store)
        }
    )

    res <- shift_get(run_id, store = store_dir)
    expect_false(called_batch)
    expect_true(called_run)
    expect_identical(res$id, run_id)
})

test_that("effective output paths fall back on NA export_path and attach_export_path keeps existing values", {
    rows <- data.table::data.table(
        output_id = c("o1", "o2"),
        path = c("outputs/a.epw", "outputs/b.epw"),
        export_path = c(NA_character_, "/export/b.epw")
    )
    expect_identical(
        shift_stage__effective_output_paths(rows),
        c("outputs/a.epw", "/export/b.epw")
    )
    expect_identical(
        shift_stage__effective_output_paths(rows[0L]),
        character()
    )

    attached <- shift_outputs_enrich__attach_export_path(
        rows,
        data.table::data.table(
            output_id = c("o1", "o2"),
            export_path = c("/export/a.epw", NA_character_)
        ),
        overwrite = TRUE
    )
    expect_identical(attached$export_path, c("/export/a.epw", "/export/b.epw"))
})

test_that("shift_stage__check_outputs distinguishes pruned EPW artifacts from missing external EPWs", {
    tmp <- withr::local_tempdir()
    rows <- data.table::data.table(
        output_id = c("o-ext", "o-pruned"),
        morph_id = c("m1", "m1"),
        case_id = c("c1", "c2"),
        period = c("2060s", "2060s"),
        path = c(NA_character_, "outputs/future-epw/c2.epw"),
        export_path = c(file.path(tmp, "missing-ext.epw"), NA_character_),
        storage_state = c("external", "pruned"),
        readback_verified = c(TRUE, TRUE),
        qa_status = c("pass", "pass"),
        qa_json = c("{}", "{}")
    )

    diags <- shift_stage__check_outputs(
        outputs = rows,
        store_path = tmp,
        morph_id = "m1",
        expected_outputs = TRUE
    )
    expect_identical(
        diags$code,
        c("missing_exported_epw_output", "pruned_epw_output")
    )
    expect_identical(diags$severity, c("error", "warning"))

    # Resolve paths preserves 1:1 row alignment even when a middle row lacks paths.
    aligned <- shift_stage__resolve_output_paths(
        data.table::data.table(
            path = c("outputs/a.epw", NA_character_, "outputs/c.epw"),
            export_path = c(NA_character_, NA_character_, NA_character_),
            storage_state = c("internal", "internal", "internal")
        ),
        store_path = tmp
    )
    expect_identical(
        aligned,
        c(
            store_abs_path("outputs/a.epw", root = tmp),
            NA_character_,
            store_abs_path("outputs/c.epw", root = tmp)
        )
    )
})

test_that("shift_check(ShiftMorphed) distinguishes pruned from missing morph results", {
    tmp <- withr::local_tempdir()
    store <- EsgStore$new(tmp)
    on.exit(try(store$close(), silent = TRUE), add = TRUE)
    now <- state__now_utc()
    store__replace_rows(
        store,
        "epw_morph_result",
        data.frame(
            result_id = c("r-pruned", "r-missing"),
            morph_id = c("m1", "m1"),
            case_id = c("c1", "c2"),
            artifact_id = c(NA_character_, NA_character_),
            output_path = c(
                "outputs/epw-morph/r1.parquet",
                "outputs/epw-morph/r2.parquet"
            ),
            row_count = c(8760L, 8760L),
            output_type = c("representative_year", "representative_year"),
            sequence_id = c(NA_character_, NA_character_),
            weather_year = c(NA_integer_, NA_integer_),
            calendar = c(NA_character_, NA_character_),
            stochastic_seed = c(NA_integer_, NA_integer_),
            member_count = c(1L, 1L),
            provenance_json = c("{}", "{}"),
            storage_state = c("pruned", "internal"),
            pruned_at = c(now, state__na_utc()),
            created_at = c(now, now),
            stringsAsFactors = FALSE
        ),
        "result_id"
    )
    store$close()

    morphed <- shift_stage__new(
        ShiftMorphed,
        "morphed",
        store_path = tmp,
        ids = list(morph_id = "m1")
    )
    diags <- shift_check(morphed)
    expect_identical(
        diags$code,
        c("pruned_morph_result", "missing_morph_result")
    )
    expect_identical(diags$severity, c("warning", "error"))
})

# vim: fdm=marker :
