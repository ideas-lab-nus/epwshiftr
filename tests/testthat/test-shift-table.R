test_that("shift_table unwraps cleanly and interoperates with data.table and collapse", {
    tr <- weather_transforms()
    expect_s3_class(tr, "shift_table")
    expect_true(data.table::is.data.table(tr))
    expect_identical(attr(tr, "shift_view", exact = TRUE), "transforms")

    dt <- data.table::as.data.table(tr, key = "method")
    expect_identical(class(dt), c("data.table", "data.frame"))
    expect_identical(data.table::key(dt), "method")
    expect_null(attr(dt, "shift_view", exact = TRUE))
    expect_null(attr(dt, "shift_source_cols", exact = TRUE))
    expect_s3_class(tr, "shift_table")

    keyed <- data.table::copy(tr)
    data.table::setkeyv(keyed, "method")
    data.table::setindexv(keyed, "scale")
    df <- as.data.frame(keyed)
    expect_identical(class(df), "data.frame")
    for (a in c(
        "shift_view",
        "shift_source_cols",
        ".internal.selfref",
        "sorted",
        "index"
    )) {
        expect_null(attr(df, a, exact = TRUE))
    }

    withr::local_output_sink(tempfile())
    ret <- withVisible(print(tr, n = 2L, width = 100L))
    expect_false(ret$visible)
    expect_identical(ret$value, tr)

    expect_output(
        print(tr[rep(seq_len(nrow(tr)), 8L)], n = Inf, all = TRUE),
        "136:"
    )

    sel <- collapse::fselect(
        collapse::fsubset(tr, scale == "monthly"),
        scale,
        method
    )
    expect_true(is.data.frame(sel))
    expect_gt(nrow(sel), 0L)
})

test_that("print.shift_table() renders compact views and formatting edge cases", {
    withr::local_options(list(cli.num_colors = 1L, cli.unicode = FALSE))
    tr <- weather_transforms()
    tr_copy <- data.table::copy(tr)
    tr_copy[, custom_note := "ok"]
    narrow_tbl <- tr[
        1:2,
        .(
            method = method,
            long_col = status,
            mean_global_horizontal_radiation_wh_m2 = 1.0
        )
    ]
    outs_det <- shift_table__new(
        data.table::data.table(
            method = "original_morphing",
            model = "EC-Earth3",
            experiment_id = "ssp585",
            period = "2060s",
            weather_year = NA_integer_,
            qa_status = "ok",
            readback_verified = TRUE,
            output_type = "representative_year",
            export_path = "/tmp/out-a.epw",
            path = "outputs/a.epw"
        ),
        view = "outputs"
    )
    outs_multi <- data.table::copy(outs_det)
    data.table::set(outs_multi, j = "weather_year", value = 2060L)
    outs_mixed <- outs_det[c(1L, 1L)]
    data.table::set(
        outs_mixed,
        i = 1L,
        j = "export_path",
        value = NA_character_
    )
    sum_plain <- shift_table__new(
        data.table::data.table(
            site_id = "SGP",
            method = "epwshiftr",
            model = "EC-Earth3",
            scenario = "ssp585",
            period = "2060s",
            status = "completed",
            epw_files = 1L
        ),
        view = "summary"
    )
    sum_weather <- shift_table__new(
        data.table::data.table(
            site_id = "SGP",
            method = "epwshiftr",
            model = "EC-Earth3",
            scenario = "ssp585",
            period = "2060s",
            status = "completed",
            epw_files = 1L,
            mean_temperature_c = 28.12
        ),
        view = "summary"
    )
    explain_det <- shift_table__new(
        data.table::data.table(
            method = "epwshiftr",
            model = "EC-Earth3",
            step = "transform",
            detail = "Daily temperature morphing"
        ),
        view = "explain"
    )
    multiline_tbl <- tr[
        1L,
        .(
            severity = "warning",
            stage = "morph",
            method = method,
            model = "EC-Earth3",
            code = "multiline",
            message = paste(
                "line1\nline2\tok",
                paste(rep("long diagnostic text", 8L), collapse = " ")
            )
        )
    ]

    expect_snapshot({
        print(tr, n = 4L, width = 100L)
        print(tr, n = 4L, width = 80L)
        print(narrow_tbl, width = 40L)
        print(tr[scale == "monthly"], width = 100L)
        print(tr[1:3, .(method, status)], width = 100L)
        print(tr_copy, n = 3L, width = 120L)
        print(tr[1:2, .(method, `my note` = label)], width = 40L)
        print(tr[1:2, .(method, required_inputs)], width = 100L)
        print(
            tr[1L, .(mean_global_horizontal_radiation_wh_m2 = label)],
            width = 40L
        )
        print(tr[1L, .(method, method = toupper(method))], width = 80L)
        print(outs_det, width = 160L)
        print(outs_multi, width = 120L)
        print(outs_mixed, width = 200L)
        print(sum_plain, width = 92L)
        print(sum_weather, width = 120L)
        print(explain_det, width = 120L)
        print(multiline_tbl, width = 90L)
        print(tr[0L])
    })
})

test_that("shift_id() and tabular inspection entry points return shift_table consistently", {
    skip_on_cran()

    test_local_dependencies(list(
        availability = test_cmip6_availability,
        shift_resolve__cmip6_period_coverage = test_cmip6_period_coverage
    ))
    tmp <- withr::local_tempdir()
    test_local_serial_source_apply()
    fix <- repro_test__future_fixture(
        tmp,
        future_years = 2060L,
        hist_year = 2019L,
        n_hist_years = 1L,
        frequency = "day"
    )
    shift_test__mock_collect(fix$docs)
    store_dir <- file.path(tmp, "store")
    tr <- daily_transform("epwshiftr", variables = "temperature")

    batch <- suppressWarnings(shift_epw_future(
        sites = fix$site,
        climate = fix$climate,
        periods = list(`2060s` = 2060L),
        transform = tr,
        reference = shift_reference(2019L),
        dir = file.path(tmp, "out"),
        store = store_dir,
        control = shift_control(strict = FALSE),
        ui = shift_ui("none")
    ))
    child <- batch@meta$children[[1L]]

    expect_identical(shift_id(batch), batch@ids$batch_id)
    expect_identical(shift_id(child), child@ids$run_id)
    expect_identical(
        shift_id(shift_get(shift_id(batch), store = store_dir)),
        shift_id(batch)
    )

    expect_s3_class(shift_outputs(batch, refresh = FALSE), "shift_table")
    expect_s3_class(
        shift_outputs(batch, refresh = FALSE, aggregated = TRUE),
        "shift_table"
    )
    expect_s3_class(shift_summary(batch, refresh = FALSE), "shift_table")
    expect_s3_class(
        shift_summary(batch, weather = TRUE, refresh = FALSE),
        "shift_table"
    )
    expect_s3_class(shift_history(store = store_dir), "shift_table")
    expect_s3_class(
        shift_history(store = file.path(tmp, "missing")),
        "shift_table"
    )
    expect_s3_class(shift_data(batch, n = 5L, refresh = FALSE), "shift_table")

    for (what in c(
        "diagnostics",
        "cases",
        "missing",
        "coverage",
        "explain",
        "logs"
    )) {
        view <- shift_inspect(batch, what, refresh = FALSE)
        expect_s3_class(view, "shift_table")
        expect_identical(attr(view, "shift_view", exact = TRUE), what)
        expect_identical(
            class(data.table::as.data.table(view)),
            c("data.table", "data.frame")
        )
    }

    expect_type(shift_inspect(batch, "selection", refresh = FALSE), "list")
    expect_identical(
        class(data.table::as.data.table(batch)),
        c("data.table", "data.frame")
    )
    expect_identical(
        class(data.table::as.data.table(child)),
        c("data.table", "data.frame")
    )

    chk_batch <- shift_check(batch)
    expect_s3_class(chk_batch, "shift_table")
    expect_identical(attr(chk_batch, "shift_view", exact = TRUE), "diagnostics")
    chk_child <- shift_check(child)
    expect_s3_class(chk_child, "shift_table")
    expect_identical(attr(chk_child, "shift_view", exact = TRUE), "diagnostics")
})

test_that("shift_era5() print and shift_check() expose public workflow summaries", {
    withr::local_options(list(cli.num_colors = 1L, cli.unicode = FALSE))
    era5 <- shift_era5(2015:2024)
    expect_match(
        paste(capture.output(print(era5), type = "message"), collapse = "\n"),
        "inferred by workflow",
        fixed = TRUE
    )
    chk <- shift_check(era5)
    expect_s3_class(chk, "shift_table")
    expect_identical(attr(chk, "shift_view", exact = TRUE), "diagnostics")
})

# vim: fdm=marker :
