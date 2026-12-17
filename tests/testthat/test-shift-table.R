test_that("shift_table wraps views cleanly and unwraps via as.data.table() and as.data.frame()", {
    tr <- weather_transforms()
    expect_s3_class(tr, "shift_table")
    expect_s3_class(tr, "data.table")
    expect_s3_class(tr, "data.frame")
    expect_true(data.table::is.data.table(tr))
    expect_identical(attr(tr, "shift_view", exact = TRUE), "transforms")

    dt <- data.table::as.data.table(tr)
    expect_identical(class(dt), c("data.table", "data.frame"))
    expect_null(attr(dt, "shift_view", exact = TRUE))
    expect_null(attr(dt, "shift_source_cols", exact = TRUE))
    # Unwrapping must not mutate the original shift_table handle in place.
    expect_s3_class(tr, "shift_table")
    expect_identical(attr(tr, "shift_view", exact = TRUE), "transforms")

    df <- as.data.frame(tr)
    expect_identical(class(df), "data.frame")
    expect_null(attr(df, "shift_view", exact = TRUE))
    expect_null(attr(df, "shift_source_cols", exact = TRUE))
    expect_null(attr(df, ".internal.selfref", exact = TRUE))

    lines <- capture.output(ret <- withVisible(print(tr, width = 100L)))
    expect_false(ret$visible)
    expect_identical(ret$value, tr)
    expect_true(any(grepl("# <shift_table: transforms>", lines, fixed = TRUE)))
    expect_true(any(grepl("more row\\(s\\)", lines)))
    expect_true(any(grepl("more column\\(s\\)", lines)))

    lines_n2 <- capture.output(print(tr, n = 2L, width = 100L))
    expect_true(any(grepl("15 more row\\(s\\)", lines_n2)))

    lines_all <- capture.output(print(tr, all = TRUE, topn = 2L))
    expect_false(any(grepl("# <shift_table", lines_all, fixed = TRUE)))

    # Row filtering keeps curated default columns; column subsetting respects
    # explicitly chosen columns without hiding them.
    sub_rows <- tr[scale == "monthly"]
    expect_s3_class(sub_rows, "shift_table")
    sub_row_lines <- capture.output(print(sub_rows, width = 100L))
    expect_true(any(grepl("original_morphing", sub_row_lines, fixed = TRUE)))

    sub_cols <- tr[, .(method, status)]
    sub_col_lines <- capture.output(print(sub_cols, width = 100L))
    expect_true(any(grepl("status", sub_col_lines, fixed = TRUE)))
    expect_false(any(grepl("more column\\(s\\)", sub_col_lines)))

    # In-place := additions stay visible in print output.
    tr_copy <- data.table::copy(tr)
    tr_copy[, custom_note := "ok"]
    added_lines <- capture.output(print(tr_copy, width = 120L))
    expect_true(any(grepl("custom_note", added_lines, fixed = TRUE)))

    # Zero-row shift_table prints a compact header and column summary.
    empty_tbl <- tr[0L]
    empty_lines <- capture.output(print(empty_tbl))
    expect_true(any(grepl("0 x 21", empty_lines, fixed = TRUE)))
    expect_true(any(grepl("^# Columns \\(21\\):", empty_lines)))
})

test_that("shift_id() and all tabular inspection entry points return shift_table consistently", {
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
    out_dir <- file.path(tmp, "out")
    tr <- daily_transform("epwshiftr", variables = "temperature")

    batch <- suppressWarnings(shift_epw_future(
        sites = fix$site,
        climate = fix$climate,
        periods = list(`2060s` = 2060L),
        transform = tr,
        reference = shift_reference(2019L),
        dir = out_dir,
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
    expect_s3_class(shift_history(store = store_dir), "shift_table")
    expect_s3_class(
        shift_history(store = file.path(tmp, "missing-store")),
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

    sel <- shift_inspect(batch, "selection", refresh = FALSE)
    expect_type(sel, "list")
    expect_false(inherits(sel, "shift_table"))

    expect_identical(
        class(data.table::as.data.table(batch)),
        c("data.table", "data.frame")
    )
    expect_identical(
        class(data.table::as.data.table(child)),
        c("data.table", "data.frame")
    )

    # Diagnostic views with long messages fit within requested width without
    # wrapping box borders across console lines.
    diag_view <- shift_table__new(
        data.table::data.table(
            severity = "warning",
            stage = "morph",
            method = "bws_btws",
            code = "long_code",
            message = paste(rep("long diagnostic text", 12L), collapse = " ")
        ),
        view = "diagnostics"
    )
    diag_lines <- capture.output(print(diag_view, width = 90L))
    expect_true(all(
        cli::ansi_nchar(
            diag_lines[!grepl("^#", diag_lines)],
            type = "width"
        ) <=
            90L
    ))
})
