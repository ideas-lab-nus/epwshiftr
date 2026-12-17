test_that("shift_table wraps views cleanly and unwraps via as.data.table() and as.data.frame()", {
    tr <- weather_transforms()
    n_tr <- nrow(tr)
    p_tr <- ncol(tr)
    expect_s3_class(tr, "shift_table")
    expect_true(data.table::is.data.table(tr))
    expect_identical(attr(tr, "shift_view", exact = TRUE), "transforms")

    dt <- data.table::as.data.table(tr, key = "method")
    expect_identical(class(dt), c("data.table", "data.frame"))
    expect_identical(data.table::key(dt), "method")
    expect_null(attr(dt, "shift_view", exact = TRUE))
    expect_null(attr(dt, "shift_source_cols", exact = TRUE))
    # Unwrapping must not mutate the original shift_table handle in place.
    expect_s3_class(tr, "shift_table")
    expect_identical(attr(tr, "shift_view", exact = TRUE), "transforms")

    # as.data.frame() removes all data.table/key/index metadata cleanly.
    keyed_tr <- data.table::copy(tr)
    data.table::setkeyv(keyed_tr, "method")
    data.table::setindexv(keyed_tr, "scale")
    df <- as.data.frame(keyed_tr)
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

    lines <- capture.output(ret <- withVisible(print(tr, width = 100L)))
    expect_false(ret$visible)
    expect_identical(ret$value, tr)
    expect_true(any(grepl("# <shift_table: transforms>", lines, fixed = TRUE)))
    expect_true(any(grepl("more row\\(s\\)", lines)))
    expect_true(any(grepl("more column\\(s\\)", lines)))

    lines_n2 <- capture.output(print(tr, n = 2L, width = 100L))
    expect_true(any(grepl(sprintf("%d more row\\(s\\)", n_tr - 2L), lines_n2)))

    # Explicit n = Inf with all = TRUE prints every row beyond data.table's 100-row cap.
    big_tbl <- tr[rep(seq_len(n_tr), 8L)]
    lines_all_inf <- capture.output(print(big_tbl, n = Inf, all = TRUE))
    expect_false(any(grepl("# <shift_table", lines_all_inf, fixed = TRUE)))
    expect_true(any(grepl("^\\s*60:", lines_all_inf)))
    expect_true(any(grepl(sprintf("^\\s*%d:", nrow(big_tbl)), lines_all_inf)))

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

    # In-place := additions stay visible ahead of wide trailing columns.
    tr_copy <- data.table::copy(tr)
    tr_copy[, custom_note := "ok"]
    added_lines <- capture.output(print(tr_copy, width = 120L))
    expect_true(any(grepl("custom_note", added_lines, fixed = TRUE)))

    # Non-syntactic column names, S7 list-columns, narrow headers, and newlines
    # render cleanly inside requested console widths without crashing.
    nonsyn_lines <- capture.output(
        print(tr[, .(method, `my note` = label)], width = 40L)
    )
    expect_true(any(grepl("my note", nonsyn_lines, fixed = TRUE)))
    expect_true(all(
        cli::ansi_nchar(
            nonsyn_lines[!grepl("^#", nonsyn_lines)],
            type = "width"
        ) <=
            40L
    ))

    s7_lines <- capture.output(
        print(tr[, .(method, required_inputs)], width = 100L)
    )
    expect_true(any(grepl("<[0-9]+ WeatherInput", s7_lines)))

    narrow_wide_hdr <- capture.output(
        print(
            tr[1L, .(mean_global_horizontal_radiation_wh_m2 = label)],
            width = 40L
        )
    )
    expect_true(all(
        cli::ansi_nchar(
            narrow_wide_hdr[!grepl("^#", narrow_wide_hdr)],
            type = "width"
        ) <=
            40L
    ))

    dup_lines <- capture.output(
        print(tr[1L, .(method, method = toupper(method))], width = 80L)
    )
    expect_true(any(grepl("ORIGINAL_MORPHING", dup_lines, fixed = TRUE)))

    newline_tbl <- tr[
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
    newline_lines <- capture.output(print(newline_tbl, width = 90L))
    expect_true(any(grepl("line1 line2 ok", newline_lines, fixed = TRUE)))
    expect_true(all(
        cli::ansi_nchar(
            newline_lines[!grepl("^#", newline_lines)],
            type = "width"
        ) <=
            90L
    ))

    # collapse verbs interoperate directly with shift_table.
    sel <- collapse::fselect(
        collapse::fsubset(tr, scale == "monthly"),
        scale,
        method
    )
    expect_true(is.data.frame(sel))
    expect_gt(nrow(sel), 0L)

    # Zero-row shift_table prints a compact header and column summary.
    empty_tbl <- tr[0L]
    empty_lines <- capture.output(print(empty_tbl))
    expect_true(any(grepl(sprintf("0 x %d", p_tr), empty_lines, fixed = TRUE)))
    expect_true(any(grepl(sprintf("^# Columns \\(%d\\):", p_tr), empty_lines)))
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

    # Dry-run plan explanations show step/detail rather than hiding them.
    plan_batch <- shift_epw_future(
        sites = fix$site,
        climate = fix$climate,
        periods = list(`2060s` = 2060L),
        transform = tr,
        reference = shift_reference(2019L),
        dir = file.path(tmp, "out-dry"),
        store = store_dir,
        control = shift_control(strict = FALSE, dry_run = TRUE),
        ui = shift_ui("none")
    )
    explain_lines <- capture.output(
        print(shift_inspect(plan_batch, "explain"), width = 120L)
    )
    explain_box <- explain_lines[!grepl("^#", explain_lines)]
    expect_true(any(grepl("step", explain_box, fixed = TRUE)))
    expect_true(any(grepl("detail", explain_box, fixed = TRUE)))
})

# vim: fdm=marker :
