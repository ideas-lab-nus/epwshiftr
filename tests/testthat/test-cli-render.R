# epwshiftr_cli_render_table() {{{
test_that("epwshiftr_cli_render_table() renders stable boxed tables", {
    testthat::local_reproducible_output(crayon = FALSE, unicode = TRUE)
    withr::local_options(cli.num_colors = 1L, width = 96L)

    rows <- data.frame(
        status = c("queued", "error", "done"),
        filename = c("queued.nc", "failed.nc", "done.nc"),
        bytes_done = c(0, 128, 1024),
        size = c(1024, 1024, 1024),
        attempts = c(0L, 2L, 1L),
        last_error = c(NA_character_, "temporary failure", NA_character_),
        stringsAsFactors = FALSE
    )

    text <- capture.output(
        epwshiftr:::epwshiftr_cli_render_table(
            rows,
            title = "Snapshot table",
            columns = c(
                "status",
                "filename",
                "bytes_done",
                "size",
                "attempts",
                "last_error"
            )
        ),
        type = "message"
    )
    text <- text[nzchar(text)]

    expect_snapshot(cat(paste(text, collapse = "\n")))
})

test_that("epwshiftr_cli_render_table() snapshots narrow table adaptation", {
    testthat::local_reproducible_output(crayon = FALSE, unicode = TRUE)
    withr::local_options(cli.num_colors = 1L, width = 54L)

    rows <- data.frame(
        status = "queued",
        filename = "very-long-climate-file-name-for-cli-output.nc",
        bytes_done = 0,
        size = 1024,
        attempts = 0,
        last_error = "this error message should be hidden",
        session_id = paste(rep("s", 64L), collapse = ""),
        task_id = paste(rep("t", 64L), collapse = ""),
        file_key = paste(rep("f", 64L), collapse = ""),
        stringsAsFactors = FALSE
    )

    text <- capture.output(
        epwshiftr:::epwshiftr_cli_render_table(
            rows,
            title = "Narrow table",
            columns = c(
                "status",
                "filename",
                "bytes_done",
                "size",
                "attempts",
                "last_error",
                "session_id",
                "task_id",
                "file_key"
            )
        ),
        type = "message"
    )
    text <- text[nzchar(text)]

    expect_snapshot(cat(paste(text, collapse = "\n")))
})

test_that("epwshiftr_cli_render_table() reports rows beyond a limited preview", {
    testthat::local_reproducible_output(crayon = FALSE, unicode = TRUE)
    withr::local_options(cli.num_colors = 1L, width = 96L)

    rows <- data.frame(
        source_id = c("BCC-CSM2-MR", "ACCESS-ESM1-5"),
        variable_id = c("tas", "hurs"),
        stringsAsFactors = FALSE
    )
    text <- capture.output(
        epwshiftr:::epwshiftr_cli_render_table(
            rows,
            title = "Files",
            columns = names(rows),
            max_rows = 2L,
            total_rows = 5L,
            more_hint = "use `shift_inspect(x, \"files\")` for the complete catalog."
        ),
        type = "message"
    )

    expect_true(any(grepl("3 more rows", text, fixed = TRUE)))
    expect_true(any(grepl("shift_inspect(x, \"files\")", text, fixed = TRUE)))
})
# }}}

# epwshiftr_cli_context() and epwshiftr_cli_render() {{{
test_that("epwshiftr_cli_render() renders selected query search columns and rejects unknown ones", {
    testthat::local_reproducible_output(crayon = FALSE, unicode = TRUE)
    withr::local_options(cli.num_colors = 1L, width = 96L)

    rows <- data.frame(
        title = "tas_Amon.nc",
        source_id = "EC-Earth3",
        variable_id = "tas",
        size = 1024,
        stringsAsFactors = FALSE
    )
    context <- epwshiftr:::epwshiftr_cli_context(list(
        help = FALSE,
        args = c(
            "query",
            "search",
            "--columns",
            "source_id,variable_id",
            "project=CMIP6"
        )
    ))
    expect_equal(context$columns, c("source_id", "variable_id"))

    text <- capture.output(
        epwshiftr:::epwshiftr_cli_render(rows, context = context),
        type = "message"
    )
    expect_true(any(grepl("Source Id", text, fixed = TRUE)))
    expect_true(any(grepl("Variable Id", text, fixed = TRUE)))
    expect_false(any(grepl("Title", text, fixed = TRUE)))
    expect_false(any(grepl("Size", text, fixed = TRUE)))

    expect_error(
        epwshiftr:::epwshiftr_cli_render(
            rows,
            context = list(
                group = "query",
                command = "search",
                columns = "missing_column"
            )
        ),
        "Unknown display column"
    )
})
# }}}

# terminal-primitives shared helpers {{{
test_that("terminal-primitives unify progress bars, table cells, status tokens, and adapters", {
    testthat::local_reproducible_output(crayon = FALSE, unicode = TRUE)
    withr::local_options(cli.num_colors = 1L)

    expect_identical(
        epwshiftr:::term__progress_bar(
            c(0, 128, 1024, NA_real_),
            c(1024, 1024, 1024, 1024),
            width = 8L,
            style = "bracket"
        ),
        c("[--------]   0%", "[#-------]  12%", "[########] 100%", "-")
    )
    line_bar <- cli::ansi_strip(epwshiftr:::term__progress_bar(
        1,
        2,
        width = 8L,
        style = "line"
    ))
    expect_identical(nchar(line_bar), 8L)
    expect_match(
        cli::ansi_strip(epwshiftr:::term__determinate(1, 2, width = 80L)),
        "1/2 \u00b7 50%"
    )
    expect_null(epwshiftr:::term__determinate(1, 0, width = 80L))

    expect_identical(epwshiftr:::term__status_token("done"), "completed")
    expect_identical(epwshiftr:::term__status_token("error"), "failed")
    expect_identical(epwshiftr:::term__status_token("stale"), "partial")
    expect_identical(epwshiftr:::term__status_token("queued"), "running")
    expect_identical(epwshiftr:::term__status_token("unknown"), "muted")
    expect_identical(epwshiftr:::term__status_token("-"), "none")
    expect_identical(
        cli::ansi_strip(epwshiftr:::term__colorize("failed", "err")),
        "err"
    )

    expect_identical(
        as.character(epwshiftr:::term__cell(
            c("ok", NA_character_),
            width = 4L
        )),
        c("ok  ", "\u2014   ")
    )
    expect_identical(
        epwshiftr:::term__truncate(c("short", "1234567890"), width = 7L),
        c("short", "1234...")
    )
    expect_identical(
        epwshiftr:::term__table_types(data.frame(
            a = 1L,
            b = "x",
            c = TRUE,
            stringsAsFactors = FALSE
        )),
        c("<int>", "<char>", "<lgcl>")
    )

    adapter <- epwshiftr:::term__adapter(
        width = 90L,
        height = 15L,
        is_tty = TRUE,
        is_ansi_tty = TRUE,
        is_dynamic_tty = TRUE,
        env = c(CI = "0", TERM = "xterm-256color")
    )
    expect_identical(epwshiftr:::term__width(terminal = adapter), 90L)
    expect_identical(epwshiftr:::term__height(terminal = adapter), 14L)
    expect_identical(adapter$env_get("TERM"), "xterm-256color")
    expect_identical(adapter$env_get("MISSING", "fallback"), "fallback")

    utf8_term <- epwshiftr:::term__adapter(is_utf8 = TRUE)
    ascii_term <- epwshiftr:::term__adapter(is_utf8 = FALSE)
    expect_identical(
        cli::ansi_strip(epwshiftr:::term__format_named_cell(
            c(TRUE, FALSE, NA),
            "readback",
            terminal = utf8_term
        )),
        c("\u2714", "\u2716", "-")
    )
    expect_identical(
        cli::ansi_strip(epwshiftr:::term__format_named_cell(
            c(TRUE, FALSE, NA),
            "readback",
            terminal = ascii_term
        )),
        c("yes", "no", "-")
    )
    expect_identical(
        cli::ansi_strip(epwshiftr:::term__format_named_cell(
            c("pass", "warn", "fail", NA_character_),
            "qa",
            terminal = utf8_term
        )),
        c("\u2714", "!", "\u2716", "-")
    )
    expect_identical(
        cli::ansi_strip(epwshiftr:::term__format_named_cell(
            c("pass", "warn", "fail", NA_character_),
            "qa",
            terminal = ascii_term
        )),
        c("pass", "warn", "fail", "-")
    )
    expect_identical(
        epwshiftr:::term__title(c("size", "sha", "qa", "product_id")),
        c("Size", "SHA", "QA", "Product Id")
    )
})
# }}}

# vim: fdm=marker :
