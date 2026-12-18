# Keep high-level planning tests independent of live ESGF catalogs.
test_local_dependencies(list(
    availability = test_cmip6_availability,
    shift_resolve__cmip6_period_coverage = test_cmip6_period_coverage
))

UI_TEST_STAGES <- c(
    "resolve",
    "extract_future",
    "extract_reference",
    "coverage",
    "morph",
    "write_epw"
)

ui_test__plain <- function(x, collapse = "\n") {
    paste(cli::ansi_strip(x), collapse = collapse)
}
ui_test__msg <- function(expr, collapse = "\n") {
    ui_test__plain(capture.output(expr, type = "message"), collapse = collapse)
}

ui_test__plan <- function(table = NULL) {
    shift_epw_future(
        sites = shift_site(epw = get_cache_epw()),
        climate = shift_cmip6(
            "BCC-CSM2-MR",
            c("ssp126", "ssp585"),
            member = "r1i1p1f1",
            grid = "gn",
            table = table
        ),
        periods = list(`2060s` = 2055:2065),
        transform = monthly_transform("epwshiftr"),
        dir = tempfile("shift-ui-output-"),
        store = tempfile("shift-ui-store-"),
        control = shift_control(dry_run = TRUE)
    )@meta$children[[1L]]
}

test_that("ShiftRequest print shares the ESGF query renderer", {
    req <- shift_request(
        project = "CMIP6",
        scenarios = c("ssp126", "ssp585"),
        variables = c("tas", "hurs"),
        frequency = "mon",
        filters = list(table_id = "Amon")
    )

    printed <- paste(
        capture.output(print(req, width = 60L), type = "message"),
        collapse = "\n"
    )
    expect_match(printed, "(^|\n)[=═]{2} ESGF request")
    expect_match(printed, "(^|\n)[*•] Index node: auto")
    expect_match(printed, "experiment_id = ssp126, ssp585", fixed = TRUE)
    expect_match(printed, "table_id = Amon", fixed = TRUE)
    expect_no_match(printed, "stage:  request", fixed = TRUE)

    verbose <- paste(
        capture.output(print(req, verbose = TRUE), type = "message"),
        collapse = "\n"
    )
    expect_match(verbose, "Workflow", fixed = TRUE)
    expect_match(verbose, "Status: new", fixed = TRUE)
})

test_that("Shift configuration printers use compact semantic receipts", {
    withr::local_options(cli.num_colors = 1L)
    climate <- shift_cmip6("BCC-CSM2-MR", c("ssp126", "ssp585"))
    control <- shift_control()
    expect_false(control@refresh)
    expect_true(shift_control(refresh = TRUE)@refresh)
    expect_error(shift_control(refresh = NA), "May not be NA")
    ui <- shift_ui()
    reference <- shift_reference(1995:2014)
    transform <- monthly_transform("epwshiftr")
    site <- shift_site("SIN", 103.98, 1.37, label = "Singapore")

    visible <- NULL
    capture.output(
        visible <- withVisible(print(control, width = 72L)),
        type = "message"
    )
    expect_false(visible$visible)
    expect_identical(visible$value, control)

    expect_snapshot(shift_test__print_objects(
        list(climate, control, ui, reference, transform, site),
        width = 72L
    ))
    expect_snapshot(shift_test__print_objects(
        list(climate, control, ui, reference, transform, site),
        width = 100L,
        n = 3L,
        verbose = TRUE
    ))
})

test_that("Shift plan and stage printers use bounded semantic previews", {
    withr::local_options(cli.num_colors = 1L)
    site <- shift_site("SIN", 103.98, 1.37, label = "Singapore")
    periods <- epw_morph_periods(`2060s` = 2055:2065)
    transform <- monthly_transform("original_morphing")
    climate_spec <- shift_cmip6("BCC-CSM2-MR", c("ssp126", "ssp585"))
    plan <- shift_spec__plan(
        request = shift_spec__request_from_cmip6(
            climate_spec,
            periods,
            transform
        ),
        site = shift_site(epw = get_cache_epw()),
        periods = periods,
        transform = transform,
        reference = shift_reference(1995:2014),
        epw = list(
            dir = "outputs/future-epw",
            separate = TRUE,
            export_dir = file.path(tempdir(), "shift-print-output")
        ),
        store = file.path(tempdir(), "shift-print-store")
    )
    plan@meta$climate <- climate_spec
    tasks <- data.table::data.table(
        status = c("done", "done", "queued", "error"),
        filename = sprintf("tas_%02d.nc", 1:4),
        bytes_done = c(100, 200, 0, 20),
        size = c(100, 200, 300, 400),
        speed_bps = c(10, 20, 0, 0),
        eta_seconds = c(0, 0, 30, NA),
        data_node = "example.org",
        attempts = c(1L, 1L, 0L, 2L),
        last_error = c(NA, NA, NA, "connection failed")
    )
    download <- shift_stage__new(
        ShiftDownload,
        "download",
        ids = list(session_id = "session-print"),
        meta = list(session = tasks)
    )
    coverage <- data.table::data.table(
        complete = c(TRUE, TRUE, FALSE),
        status = c("done", "done", "failed"),
        experiment_id = c("ssp126", "ssp585", "ssp585"),
        variable_id = c("tas", "tas", "hurs"),
        variant_label = "r1i1p1f1",
        grid_label = "gn",
        time_start = as.POSIXct("2055-01-01", tz = "UTC"),
        time_stop = as.POSIXct("2065-12-31", tz = "UTC"),
        output_time_count = c(132L, 132L, 0L),
        output_rows = c(132L, 132L, 0L),
        last_error = c(NA, NA, "missing years")
    )
    climate <- shift_stage__new(
        ShiftClimate,
        "climate",
        meta = list(site = site, periods = periods, coverage = coverage)
    )
    morph_rows <- data.table::data.table(
        case_id = sprintf("case-%d", 1:4),
        source_id = "BCC-CSM2-MR",
        experiment_id = rep(c("ssp126", "ssp585"), each = 2L),
        variant_label = "r1i1p1f1",
        period = "2060s",
        status = "result_done",
        row_count = 8760L,
        output_path = sprintf("morph/case-%d.parquet", 1:4)
    )
    morphed <- shift_stage__new(
        ShiftMorphed,
        "morphed",
        meta = list(
            transform = transform,
            recipe = transform__recipe(transform),
            reference_spec = shift_reference(1995:2014),
            results = morph_rows
        )
    )
    output_rows <- data.table::data.table(
        source_id = "BCC-CSM2-MR",
        experiment_id = rep(c("ssp126", "ssp585"), 6L),
        variant_label = "r1i1p1f1",
        period = "2060s",
        path = sprintf("outputs/future-%02d.epw", 1:12),
        export_path = sprintf("/exports/future-%02d.epw", 1:12),
        created_at = as.POSIXct("2026-01-01", tz = "UTC")
    )
    outputs <- shift_stage__new(
        ShiftOutputs,
        "outputs",
        meta = list(outputs = output_rows, export_dir = "/exports")
    )

    output_text <- capture.output(
        print(outputs, width = 72L, n = 3L),
        type = "message"
    )
    expect_true(any(grepl("9 more rows", output_text, fixed = TRUE)))
    output_default <- capture.output(
        print(outputs, width = 72L),
        type = "message"
    )
    expect_true(any(grepl("2 more rows", output_default, fixed = TRUE)))
    output_all <- capture.output(
        print(outputs, width = 72L, n = Inf),
        type = "message"
    )
    expect_false(any(grepl("more rows", output_all, fixed = TRUE)))

    for (width in c(60L, 80L, 120L)) {
        for (object in list(plan, download, climate, morphed, outputs)) {
            lines <- cli::ansi_strip(capture.output(
                print(object, width = width, n = 3L),
                type = "message"
            ))
            expect_lte(max(cli::ansi_nchar(lines, type = "width")), width)
        }
    }

    expect_snapshot(
        shift_test__print_objects(
            list(plan, download, climate, morphed, outputs),
            width = 80L,
            n = 3L
        ),
        transform = shift_test__normalize_print
    )
    expect_snapshot(
        shift_test__print_objects(
            list(plan, download, climate, morphed, outputs),
            width = 100L,
            n = 3L,
            verbose = TRUE
        ),
        transform = shift_test__normalize_print
    )
})

test_that("ShiftRun print refreshes state and reuses the static dashboard", {
    withr::local_options(cli.num_colors = 1L)
    store_path <- tempfile("shift-print-run-store-")
    plan <- shift_epw_future(
        sites = shift_site(epw = get_cache_epw()),
        climate = shift_cmip6("BCC-CSM2-MR", c("ssp126", "ssp585")),
        periods = list(`2060s` = 2055:2065),
        transform = monthly_transform("original_morphing"),
        reference = shift_reference(1995:2014),
        dir = tempfile("shift-print-run-output-"),
        store = store_path,
        control = shift_control(dry_run = TRUE)
    )@meta$children[[1L]]
    store_path <- plan@store_path
    run_id <- shift_run_store__run_register(plan)
    stale <- shift_get(run_id, store = store_path)
    store <- shift_inspect__store(plan)
    shift_run_store__run_update(
        store,
        run_id,
        status = "waiting",
        current_stage = "collect"
    )
    store$close()

    printed <- capture.output(print(stale, width = 72L), type = "message")
    expect_true(any(grepl("READY", printed, fixed = TRUE)))
    expect_true(any(grepl("Future EPW", printed, fixed = TRUE)))
    expect_true(any(grepl("Cases", printed, fixed = TRUE)))
    expect_false(any(grepl("MemberNA|StatusNA|plannedNA", printed)))
    expect_lte(
        max(cli::ansi_nchar(cli::ansi_strip(printed), type = "width")),
        72L
    )

    view <- shift_ui_view__ui_run_view(
        shift_inspect__refresh(stale),
        width = 72L,
        detail = "normal",
        motion = "none"
    )
    direct <- capture.output(
        term__print_view(view, include_tables = TRUE),
        type = "message"
    )
    expect_identical(printed, direct)
})

test_that("ShiftRun print falls back to a cached static snapshot", {
    withr::local_options(cli.num_colors = 1L)
    spec <- list(
        task = "future_epw",
        climate = list(
            model = "BCC-CSM2-MR",
            scenarios = c("ssp126", "ssp585"),
            member = NULL,
            grid = NULL
        ),
        periods = list(`2060s` = 2055:2065),
        transform = list(
            scale = "monthly",
            method = "original_morphing",
            recipe = "original_morphing_monthly",
            recipe_version = 1L,
            reconstruction = "original_morphing_field_equations",
            options = list()
        ),
        reference = list(
            mode = "historical",
            periods = list(reference = 1995:2014)
        ),
        control = list(download = "auto")
    )
    run_row <- data.table::data.table(
        run_id = "run_print_12345678",
        task = "future_epw",
        spec_json = jsonlite::toJSON(spec, auto_unbox = TRUE, null = "null"),
        status = "completed",
        current_stage = "write_epw",
        output_dir = "/exports",
        started_at = as.POSIXct("2026-01-01 00:00:00", tz = "UTC"),
        updated_at = as.POSIXct("2026-01-01 00:00:05", tz = "UTC"),
        completed_at = as.POSIXct("2026-01-01 00:00:05", tz = "UTC"),
        last_error = NA_character_
    )
    cases <- data.table::data.table(
        experiment_id = c("ssp126", "ssp585"),
        variant_label = NA_character_,
        period = "2060s",
        status = "completed",
        required = TRUE,
        export_path = c("/exports/ssp126.epw", "/exports/ssp585.epw")
    )
    events <- data.table::data.table(
        stage = character(),
        status = character(),
        message = character(),
        details_json = character(),
        created_at = as.POSIXct(character(), tz = "UTC")
    )
    run <- shift_stage__new(
        ShiftRun,
        "run",
        ids = list(run_id = "run_print_12345678"),
        meta = list(run = run_row, cases = cases, events = events)
    )

    printed <- capture.output(print(run, width = 72L), type = "message")
    expect_true(any(grepl("COMPLETED", printed, fixed = TRUE)))
    expect_true(any(grepl(
        "Persisted preview unavailable",
        printed,
        fixed = TRUE
    )))
    expect_false(any(grepl("MemberNA|StatusNA|completedNA", printed)))
    limited <- capture.output(print(run, width = 72L, n = 1L), type = "message")
    expect_true(any(grepl("1 more case", limited, fixed = TRUE)))
    expect_snapshot(print(run, width = 72L))
    expect_snapshot(print(run, width = 100L, verbose = TRUE))
})

test_that("shift_ui() maps presentation modes without changing scientific intent", {
    expect_equal(shift_ui_render__mode(shift_ui("none")), "none")
    expect_equal(
        shift_ui_render__motion(shift_ui("dynamic", motion = "auto")),
        "full"
    )
    expect_equal(
        shift_ui_render__motion(shift_ui("log", motion = "full")),
        "none"
    )

    store <- tempfile("shift-ui-store-")
    output <- tempfile("shift-ui-output-")
    climate <- shift_cmip6(
        "EC-Earth3",
        "ssp585",
        "r1i1p1f1",
        grid = "gr",
        frequency = "mon",
        table = "Amon"
    )
    make_plan <- function(ui) {
        shift_epw_future(
            sites = shift_site(epw = get_cache_epw()),
            climate = climate,
            periods = list(`2060s` = 2060L),
            transform = monthly_transform("epwshiftr"),
            dir = output,
            store = store,
            control = shift_control(dry_run = TRUE),
            ui = ui
        )@meta$children[[1L]]
    }
    expect_identical(
        shift_persist__plan_spec(make_plan(shift_ui("none"))),
        shift_persist__plan_spec(make_plan(shift_ui(
            "log",
            detail = "debug",
            motion = "full",
            refresh = 0.05,
            heartbeat = 1
        )))
    )
})

test_that("ShiftReporter persists structured milestones while none mode stays silent", {
    store <- EsgStore$new(tempfile("shift-reporter-store-"))
    on.exit(store$close(), add = TRUE)
    reporter <- shift_reporter__reporter(
        shift_ui("none"),
        store = store,
        run_id = "reporter-run"
    )
    expect_silent({
        reporter$stage_started("resolve", "Resolving inputs.")
        reporter$unit_started(
            "Querying future catalog.",
            current = 1L,
            total = 2L,
            details = list(
                unit_type = "query",
                node = "example.org",
                scenario = "ssp585"
            )
        )
        reporter$unit_completed(
            "Future catalog resolved.",
            current = 1L,
            total = 2L,
            details = list(variable = "tas", access_method = "OPeNDAP")
        )
        reporter$stage_completed("Inputs resolved.")
    })
    events <- store__read_table(store, "shift_run_event")
    expect_equal(nrow(events), 4L)
    details <- lapply(
        events$details_json,
        jsonlite::fromJSON,
        simplifyVector = TRUE
    )
    unit <- details[[which(events$message == "Future catalog resolved.")]]
    expect_equal(unit$stage, "resolve")
    expect_equal(unit$unit_type, "query")
    expect_equal(unit$node, "example.org")
    expect_equal(unit$variable, "tas")
    expect_equal(unit$outcome, "completed")
})

test_that("shared truncation footer preserves display behavior", {
    testthat::local_reproducible_output(crayon = FALSE, unicode = TRUE)

    vector_footer <- capture.output(
        print__truncation_footer(letters[1:3], 2L, newline_before = FALSE),
        type = "message"
    )
    expect_identical(vector_footer, "# ... with 1 more item")

    table_footer <- capture.output(
        print__truncation_footer(data.frame(value = 1:4), 2L),
        type = "message"
    )
    expect_identical(table_footer, c("", "# ... with 2 more items"))

    complete_footer <- capture.output(
        print__truncation_footer(letters[1:2], 2L),
        type = "message"
    )
    expect_identical(complete_footer, character())
})

test_that("shared status and compact views adapt to stage, width, and transfer metrics", {
    resolve_state <- shift_test__ui_state(
        stage_sequence = UI_TEST_STAGES,
        stage_current = 1L,
        stage_total = 6L,
        unit_label = strrep("DKRZ waiting ", 8L),
        unit_current = 1L,
        unit_total = 6L,
        plan_context = list(
            line = "BCC-CSM2-MR \u00b7 ssp126 + ssp585 \u00b7 2060s \u00b7 original_morphing",
            selection = "member auto \u00b7 grid auto"
        ),
        elapsed_seconds = 12
    )
    wide <- unname(shift_ui_view__ui_status_lines(resolve_state, width = 80L))
    wide_plain <- cli::ansi_strip(wide)
    wide_text <- paste(wide_plain, collapse = "\n")
    expect_gte(length(wide), 9L)
    expect_true(all(cli::ansi_nchar(wide, type = "width") == 79L))
    expect_match(wide_plain[[1L]], "^╭─ Future EPW.*RUNNING")
    expect_match(wide_text, "BCC-CSM2-MR.*original_morphing")
    expect_match(wide_text, "node 1 of 6.*member auto")
    expect_false(grepl("%", wide_text, fixed = TRUE))
    expect_match(utils::tail(wide_plain, 1L), "^╰─")

    narrow <- cli::ansi_strip(shift_ui_view__ui_status_lines(
        resolve_state,
        width = 59L
    ))
    expect_false(any(grepl("^[╭├╰│]", narrow)))
    expect_match(narrow[[1L]], "Future EPW", fixed = TRUE)

    compact_state <- shift_test__ui_state(
        unit_label = "Checking catalog",
        unit_current = 2L,
        unit_total = 6L,
        current_details = list(
            current = 2L,
            total = 6L,
            node = INDEX_NODES[["CEDA"]],
            catalog_role = "reference"
        ),
        elapsed_seconds = 15
    )
    compact <- cli::ansi_strip(shift_ui_view__ui_compact_line(
        compact_state,
        width = 80L,
        motion = "full",
        frame = 1L
    ))
    expect_match(compact, "Resolve.*2/6.*CEDA.*reference.*15s")
    expect_lte(nchar(compact, type = "width"), 80L)

    dl_state <- shift_test__ui_state(
        stage = "download",
        elapsed_seconds = 20,
        unit_current = 2L,
        unit_total = 8L,
        current_details = list(
            unit_type = "download_session",
            current = 2L,
            total = 8L,
            bytes_done = 1024^2,
            bytes_total = 4 * 1024^2,
            speed_bps = 512 * 1024,
            eta_seconds = 6,
            active_task_count = 2L,
            active_files = c("tas.nc", "hurs.nc")
        )
    )
    dl_text <- ui_test__plain(shift_ui_view__ui_status_lines(
        dl_state,
        width = 100L
    ))
    expect_match(dl_text, "2/8.*1\\.0 MiB/4\\.0 MiB.*512\\.0 KiB/s.*ETA 6s")
    expect_match(dl_text, "2 active", fixed = TRUE)

    base <- shift_test__ui_state(
        unit_label = "case",
        unit_current = 1L,
        unit_total = 2L,
        current_details = list(current = 1L, total = 2L),
        cases_ready = 1L
    )
    st <- function(...) {
        ui_test__plain(shift_ui_view__ui_status_lines(
            utils::modifyList(base, list(...)),
            width = 80L
        ))
    }
    expect_match(st(stage = "coverage"), "Cases.*1/2.*ready 1.*missing 1")
    expect_match(st(stage = "morph"), "Cases.*1/2")
    expect_match(
        st(stage = "write_epw", outputs_completed = 1L),
        "EPWs.*1/2.*exported 1 files"
    )
})

test_that("ShiftFrameRenderer paints atomically, suspends/restores, and commits cleanly", {
    writes <- character()
    hidden <- 0L
    shown <- 0L
    terminal <- term__adapter(
        height = 24L,
        num_colors = 1L,
        write = function(text) writes <<- c(writes, text),
        hide_cursor = function() hidden <<- hidden + 1L,
        show_cursor = function() shown <<- shown + 1L
    )

    renderer <- ShiftFrameRenderer$new(
        backend = "frame",
        terminal = terminal
    )
    expect_true(renderer$draw(c("one", "two", "three")))
    expect_true(renderer$draw(c("ONE", "TWO")))
    expect_identical(writes[[1L]], "\rone\033[K\n\rtwo\033[K\n\rthree\033[K\r")
    expect_identical(
        writes[[2L]],
        "\033[2A\rONE\033[K\n\rTWO\033[K\r\n\r\033[K\033[1A\r"
    )

    renderer$suspend(function() {
        writes <<- c(writes, "notice\n")
        renderer$suspend(function() writes <<- c(writes, "detail\n"))
    })
    expect_true(all(c("notice\n", "detail\n") %in% writes))

    renderer$commit("failed")
    renderer$commit("failed")
    expect_identical(utils::tail(writes, 1L), "\n")
    expect_equal(c(hidden, shown), c(1L, 1L))
    expect_false(renderer$active())
})

test_that("compact renderer, backend detection, and auto UI mode follow terminal capability", {
    created <- 0L
    closed <- 0L
    updates <- character()
    compact_term <- term__adapter(
        is_tty = FALSE,
        is_ansi_tty = FALSE,
        is_dynamic_tty = TRUE,
        progress_open = function(status) {
            created <<- created + 1L
            "compact-id"
        },
        progress_update = function(id, status) {
            updates <<- c(updates, status)
            TRUE
        },
        progress_close = function(id, result) {
            closed <<- closed + 1L
            invisible(NULL)
        },
        env = c(CI = "", TERM = "xterm-256color")
    )
    renderer <- ShiftFrameRenderer$new(
        backend = "compact",
        terminal = compact_term
    )
    renderer$draw(c("full 1", "full 2"), compact = "compact one")
    renderer$draw(c("full 1", "full 2"), compact = "compact two")
    renderer$close()
    expect_equal(c(created, closed), c(1L, 1L))
    expect_identical(updates, c("compact one", "compact two"))

    frame_term <- term__adapter(
        is_tty = TRUE,
        is_ansi_tty = TRUE,
        is_dynamic_tty = TRUE,
        env = c(CI = "", TERM = "xterm-256color")
    )
    expect_identical(
        shift_tui__ui_renderer_backend(terminal = frame_term),
        "frame"
    )
    expect_identical(
        shift_tui__ui_renderer_backend(terminal = compact_term),
        "compact"
    )
    expect_identical(
        shift_ui_render__mode(shift_ui("auto"), terminal = compact_term),
        "dynamic"
    )

    log_term <- term__adapter(
        is_tty = FALSE,
        is_ansi_tty = FALSE,
        is_dynamic_tty = FALSE,
        env = c(CI = "", TERM = "xterm-256color")
    )
    expect_identical(shift_tui__ui_renderer_backend(terminal = log_term), "log")
    expect_identical(
        shift_ui_render__mode(shift_ui("auto"), terminal = log_term),
        "log"
    )

    ci_term <- term__adapter(
        is_dynamic_tty = TRUE,
        env = c(CI = "true", TERM = "xterm-256color")
    )
    expect_identical(
        shift_ui_render__mode(shift_ui("auto"), terminal = ci_term),
        "log"
    )
    dumb_term <- term__adapter(
        is_dynamic_tty = TRUE,
        env = c(CI = "", TERM = "dumb")
    )
    expect_identical(
        shift_ui_render__mode(shift_ui("auto"), terminal = dumb_term),
        "log"
    )
})

test_that("shift_tui__watch_loop drives injected terminal adapters without mocks", {
    writes <- character()
    prints <- character()
    fail_write <- FALSE
    tick <- 0
    term <- term__adapter(
        height = 12L,
        is_tty = TRUE,
        is_ansi_tty = TRUE,
        is_dynamic_tty = TRUE,
        num_colors = 1L,
        write = function(text) {
            if (isTRUE(fail_write)) {
                stop("simulated write error")
            }
            writes <<- c(writes, text)
            invisible(NULL)
        },
        hide_cursor = function() invisible(NULL),
        show_cursor = function() invisible(NULL),
        env = c(CI = "", TERM = "xterm-256color")
    )
    res <- shift_tui__watch_loop(
        poll = function(polls) list(step = polls, done = polls >= 2L),
        is_done = function(snap, polls) isTRUE(snap$done),
        render_view = function(snap, motion, frame) {
            list(
                lines = sprintf("frame %d step %d", frame, snap$step),
                compact = sprintf("compact %d", snap$step)
            )
        },
        print_view = function(snap, final = FALSE) {
            prints <<- c(prints, sprintf("print:%d:%s", snap$step, final))
        },
        ui = shift_ui("auto", motion = "none"),
        interval = 1,
        now_fn = function() {
            tick <<- tick + 2
            as.POSIXct(tick, origin = "1970-01-01", tz = "UTC")
        },
        sleep_fn = function(...) NULL,
        terminal = term
    )
    expect_equal(res$step, 2L)
    expect_true(any(grepl("frame 1 step 1", writes, fixed = TRUE)))
    expect_identical(prints, "print:2:TRUE")

    writes <- character()
    prints <- character()
    fail_write <- TRUE
    tick <- 0
    shift_tui__watch_loop(
        poll = function(polls) list(step = polls, done = polls >= 2L),
        is_done = function(snap, polls) isTRUE(snap$done),
        render_view = function(snap, motion, frame) {
            list(lines = "will fail", compact = "will fail")
        },
        print_view = function(snap, final = FALSE) {
            prints <<- c(prints, sprintf("print:%d:%s", snap$step, final))
        },
        ui = shift_ui("auto", motion = "none"),
        interval = 1,
        now_fn = function() {
            tick <<- tick + 2
            as.POSIXct(tick, origin = "1970-01-01", tz = "UTC")
        },
        sleep_fn = function(...) NULL,
        terminal = term
    )
    expect_identical(prints, c("print:1:FALSE", "print:2:TRUE"))
})

test_that("reporter retains recent milestones without clobbering last completed event", {
    reporter <- shift_reporter__reporter(shift_ui("none"))
    reporter$stage_started("resolve", "Resolving inputs.")
    for (i in seq_len(4L)) {
        reporter$unit_started(sprintf("Node %d", i), i, 4L)
        reporter$unit_completed(
            sprintf("Node %d rejected", i),
            i,
            4L,
            outcome = "rejected"
        )
    }
    reporter$unit_updated("Waiting for the next catalog", 4L, 4L)
    state <- reporter$snapshot()

    expect_length(state$recent_events, 3L)
    expect_false(any(grepl("Node 1", state$recent_events, fixed = TRUE)))
    expect_true(any(grepl("Node 4", state$recent_events, fixed = TRUE)))
    expect_identical(state$unit_label, "Waiting for the next catalog")
    expect_identical(state$last_event, "Node 4 rejected")
})

test_that("node/case tables, error summaries, and persisted events respect detail level", {
    nodes <- data.table::data.table(
        node = c("DKRZ", "CEDA", "ORNL"),
        future = c(38L, NA_integer_, 48L),
        reference = c(12L, NA_integer_, 24L),
        outcome = c("rejected", "rejected", "completed"),
        result = c(
            "coverage: No complete CMIP6 member/grid candidate was found for model BCC-CSM2-MR with a very long diagnostic",
            "HTTP 503 while collecting the reference catalog",
            "selected r1i1p1f1 / gn"
        )
    )
    normal_nodes <- ui_test__plain(shift_ui_view__ui_node_table(
        nodes,
        width = 120L,
        detail = "normal"
    ))
    detail_nodes <- ui_test__plain(shift_ui_view__ui_node_table(
        nodes,
        width = 180L,
        detail = "detail"
    ))
    expect_match(normal_nodes, "ORNL.*48.*24.*selected")
    expect_match(normal_nodes, "incomplete coverage", fixed = TRUE)
    expect_false(grepl("very long diagnostic", normal_nodes, fixed = TRUE))
    expect_true(grepl("very long diagnostic", detail_nodes, fixed = TRUE))

    cases <- data.table::data.table(
        experiment_id = c("ssp126", "ssp585"),
        period = "2060s",
        variant_label = "r1i1p1f1",
        status = c("ready", "missing"),
        missing_reason = c(NA_character_, "future/hurs, future/tas")
    )
    normal_cases <- unname(shift_ui_view__ui_case_table(
        cases,
        width = 60L,
        detail = "normal"
    ))
    detail_cases <- unname(shift_ui_view__ui_case_table(
        cases,
        width = 80L,
        detail = "detail"
    ))
    expect_true(all(nchar(normal_cases, type = "width") <= 60L))
    expect_false(any(grepl("future/hurs", normal_cases, fixed = TRUE)))
    expect_true(any(grepl("future/hurs", detail_cases, fixed = TRUE)))

    expect_identical(
        term__error_summary(
            "No ESGF index node produced a complete input set.\nx DKRZ: missing hurs\ni More detail"
        ),
        "No ESGF index node produced a complete input set."
    )

    event <- data.table::data.table(
        stage = "resolve",
        message = "ORNL · future catalog · 12 files",
        details_json = shift_persist__spec_json(list(
            node = INDEX_NODES[["ORNL"]],
            catalog_role = "future"
        )),
        created_at = as.POSIXct("2026-07-20 00:00:00", tz = "UTC")
    )
    normal_ev <- shift_ui_view__ui_persisted_event_line(
        event,
        detail = "normal"
    )
    debug_ev <- shift_ui_view__ui_persisted_event_line(event, detail = "debug")
    expect_match(normal_ev, "[ORNL][future]", fixed = TRUE)
    expect_false(grepl("https://", normal_ev, fixed = TRUE))
    expect_true(grepl("https://", debug_ev, fixed = TRUE))
})

test_that("persisted watch tables rebuild running state, terminal elapsed time, and failure diagnosis", {
    now <- as.POSIXct("2026-07-20 00:00:00", tz = "UTC")
    spec <- shift_persist__spec_json(list(
        climate = list(model = "BCC-CSM2-MR", scenarios = "ssp585"),
        periods = list(`2060s` = 2055:2065),
        transform = transform__spec_value(monthly_transform("epwshiftr")),
        control = list(download = "auto")
    ))
    row <- data.table::data.table(
        run_id = "run-test",
        status = "running",
        current_stage = "resolve",
        spec_json = spec,
        started_at = now,
        completed_at = as.POSIXct(NA, tz = "UTC")
    )
    items <- list(
        list(
            stage = "resolve",
            phase = "stage",
            current = 1L,
            total = 6L,
            stage_sequence = UI_TEST_STAGES
        ),
        list(
            stage = "resolve",
            phase = "unit",
            unit_type = "index_node",
            current = 3L,
            total = 6L,
            node = INDEX_NODES[["ORNL"]],
            future_files = 48L,
            reference_files = 24L,
            outcome = "completed",
            result = "r1i1p1f1 · Amon=gn · LImon=gr"
        )
    )
    events <- data.table::data.table(
        event_id = c("stage", "node-done"),
        stage = "resolve",
        status = c("running", "completed"),
        message = c("Resolving inputs.", "ORNL · selected"),
        details_json = vapply(items, shift_persist__spec_json, character(1L)),
        created_at = now + 0:1
    )
    cases <- data.table::data.table(
        experiment_id = c("ssp126", "ssp585"),
        period = "2060s",
        variant_label = "r1i1p1f1",
        status = "pending"
    )
    view <- shift_ui_view__ui_table_view(row, cases, events, width = 80L)
    plain <- ui_test__plain(view$lines)
    expect_match(plain, "Future EPW", fixed = TRUE)
    expect_match(plain, "epwshiftr / no reference", fixed = TRUE)
    expect_match(plain, "node 3 of 6", fixed = TRUE)
    expect_match(
        paste(view$nodes, collapse = "\n"),
        "ORNL.*48.*24.*Amon=gn.*LImon=gr"
    )
    expect_match(paste(view$cases, collapse = "\n"), "ssp126")

    failed_row <- data.table::data.table(
        run_id = "run-failed",
        status = "failed",
        current_stage = "resolve",
        spec_json = spec,
        started_at = now,
        updated_at = now + 90,
        completed_at = as.POSIXct(NA, tz = "UTC")
    )
    failure <- list(
        stage = "resolve",
        phase = "unit",
        unit_type = "index_node",
        current = 6L,
        total = 6L,
        summary = "No ESGF index node resolved a complete input set.",
        cause = "Future catalog coverage is incomplete.",
        nodes_checked = 6L,
        coverage_failures = 6L,
        closest = list(model = "BCC-CSM2-MR", member = "r1i1p1f1", grid = "gn")
    )
    failed_events <- data.table::data.table(
        event_id = "failure",
        stage = "resolve",
        status = "failed",
        message = failure$summary,
        details_json = shift_persist__spec_json(failure),
        created_at = now + 90
    )
    failed_view <- shift_ui_view__ui_table_view(
        failed_row,
        data.table::data.table(),
        failed_events,
        width = 80L
    )
    failed_text <- ui_test__plain(failed_view$lines)
    expect_equal(failed_view$state$elapsed_seconds, 90)
    expect_identical(failed_view$state$failure_details$cause, failure$cause)
    expect_match(failed_text, "FAILED", fixed = TRUE)
    expect_match(failed_text, "6 checked.*6 incomplete")
    expect_match(failed_text, "BCC-CSM2-MR/r1i1p1f1/gn", fixed = TRUE)
})

test_that("download metrics and reporter bindings bridge progress and nested fallbacks", {
    callbacks <- new.env(parent = emptyenv())
    seen <- character()
    calls <- character()
    downloader <- list(
        tasks = function(session_id = NULL) {
            data.frame(
                status = c("done", "downloading", "queued"),
                bytes_done = c(1024, 512, 0),
                size = c(1024, 2048, 4096),
                speed_bps = c(NA, 256, NA),
                filename = c("done.nc", "tas.nc", "queued.nc")
            )
        },
        on = function(event, fun) {
            callbacks[[event]] <- fun
            event
        },
        off = function(token) TRUE
    )
    metrics <- shift_run__download_metrics(
        downloader,
        "session",
        variables = 8L
    )
    expect_equal(
        c(
            metrics$current,
            metrics$total,
            metrics$bytes_done,
            metrics$speed_bps
        ),
        c(1, 3, 1536, 256)
    )
    expect_equal(metrics$active_files, "tas.nc")
    expect_match(
        shift_run__download_label("future", metrics),
        "future download.*1/3 files.*1.5 KiB/7.0 KiB.*8 variables"
    )

    reporter <- list(
        ui = function() shift_ui("none"),
        unit_started = function(...) calls <<- c(calls, "started"),
        unit_updated = function(...) calls <<- c(calls, "updated"),
        unit_completed = function(...) calls <<- c(calls, "completed"),
        notice = function(...) invisible(NULL),
        heartbeat = function(message, ...) {
            seen <<- c(seen, message)
            invisible(TRUE)
        }
    )
    event <- list(
        session_id = "session",
        filename = "tas.nc",
        target_path = NA_character_,
        data_node = "example.org"
    )
    cleanup <- shift_run__download_reporter_bind(
        downloader,
        reporter,
        role = "future",
        variables = 8L
    )
    callbacks$task_progress(c(event, event = "task_progress"), downloader)
    cleanup()
    expect_match(
        seen,
        "future download.*1/3 files.*1.5 KiB/7.0 KiB.*8 variables"
    )

    nested_cleanup <- shift_run__download_reporter_bind(
        downloader,
        reporter,
        role = "HTTP fallback",
        variables = 1L,
        nested = TRUE
    )
    callbacks$session_start(c(event, event = "session_start"), downloader)
    callbacks$session_done(c(event, event = "session_done"), downloader)
    nested_cleanup()
    expect_equal(calls, c("updated", "updated"))
})

test_that("dynamic and log terminal receipts retain failures, completions, and debug lines", {
    mock <- shift_test__mock_renderer()

    reporter <- shift_reporter__reporter(shift_ui("dynamic", motion = "none"))
    reporter$stage_started("resolve", "Resolving inputs.", 1L, 6L)
    failure <- list(
        kind = "resolver_exhausted",
        summary = "No ESGF index node resolved a complete CMIP6 input set.",
        nodes_checked = 6L,
        coverage_failures = 5L,
        timeout_failures = 1L,
        closest = list(model = "BCC-CSM2-MR", member = "r1i1p1f1", grid = "gn")
    )
    expect_identical(
        ui_test__msg(reporter$run_failed(
            message = failure$summary,
            details = failure
        )),
        ""
    )
    fail_plain <- ui_test__plain(utils::tail(mock$frames, 1L)[[1L]])
    expect_identical(mock$commits, "failed")
    expect_equal(mock$closes, 0L)
    expect_match(fail_plain, "FAILED", fixed = TRUE)
    expect_match(fail_plain, "6 checked.*5 incomplete.*1 timeout")
    expect_match(fail_plain, "BCC-CSM2-MR/r1i1p1f1/gn", fixed = TRUE)

    output_dir <- tempfile("shift-completed-output-")
    paths <- file.path(
        output_dir,
        c("BCC-CSM2-MR_ssp126_2060s.epw", "BCC-CSM2-MR_ssp585_2060s.epw")
    )
    cases_done <- data.table::data.table(status = c("completed", "completed"))
    run <- shift_test__run_stage(
        "run-complete",
        output_dir = output_dir,
        cases = cases_done
    )
    done_rep <- shift_reporter__reporter(
        shift_ui("dynamic", motion = "none"),
        run_id = "run-complete"
    )
    done_rep$stage_started("write_epw", "Writing final EPWs.")
    done_rep$cases_updated(cases_done)
    done_rep$unit_completed(
        "Exported final EPWs",
        2L,
        2L,
        details = list(unit_type = "epw_export")
    )
    expect_identical(
        ui_test__msg(done_rep$run_completed(
            run,
            data.table::data.table(export_path = paths)
        )),
        ""
    )
    done_plain <- ui_test__plain(utils::tail(mock$frames, 1L)[[1L]])
    expect_identical(mock$commits, c("failed", "done"))
    expect_match(
        done_plain,
        "Summary.*2/2 cases completed.*2 EPW files.*0 warnings"
    )
    expect_true(all(vapply(
        basename(paths),
        grepl,
        logical(1L),
        x = done_plain,
        fixed = TRUE
    )))

    fail_rep <- shift_reporter__reporter(shift_ui("log", detail = "normal"))
    fail_rep$cases_updated(data.table::data.table(
        experiment_id = "ssp585",
        period = "2060s",
        variant_label = "r1i1p1f1",
        status = "missing",
        missing_reason = "future/hurs, future/tas"
    ))
    expect_match(
        ui_test__msg(fail_rep$run_failed()),
        "future/hurs",
        fixed = TRUE
    )

    log_dir <- tempfile("shift-log-output-")
    log_rep <- shift_reporter__reporter(
        shift_ui("log", detail = "normal"),
        run_id = "run-log-complete"
    )
    log_out <- ui_test__msg(log_rep$run_completed(
        shift_test__run_stage("run-log-complete", output_dir = log_dir),
        data.table::data.table(export_path = file.path(log_dir, "a.epw"))
    ))
    expect_match(log_out, "1 output(s)", fixed = TRUE)
    expect_match(log_out, "Output directory", fixed = TRUE)

    withr::local_options(width = 20L)
    debug_rep <- shift_reporter__reporter(shift_ui("log", detail = "debug"))
    debug_rep$stage_started("resolve", "Resolving inputs.")
    long_msg <- strrep("complete-catalog-context ", 8L)
    expect_match(
        ui_test__msg(debug_rep$unit_started(long_msg)),
        long_msg,
        fixed = TRUE
    )
})

test_that("startup plan summaries, persisted context, and dynamic startup frames stay consistent", {
    plan <- ui_test__plan(table = c(snd = "LImon"))

    lines <- unname(shift_ui_view__ui_plan_summary(
        plan,
        "run-test",
        width = 80L
    ))
    expect_true(all(nchar(lines, type = "width") <= 80L))
    expect_match(lines[[1L]], "Future EPW.*run-test.*STARTING")
    expect_match(
        paste(lines, collapse = " "),
        "Enhanced epwshiftr.*no reference.*2 expected.*member r1i1p1f1.*grid gn.*tas=Amon"
    )

    detail_text <- paste(
        shift_ui_view__ui_plan_summary(
            plan,
            "run-test",
            width = 80L,
            detail = "detail"
        ),
        collapse = " "
    )
    expect_match(detail_text, "Options.*transition_hours=72.*snow_depth=auto")

    spec <- shift_persist__plan_spec(plan)
    spec$climate$table <- list(snd = "LImon")
    spec$climate$table_map <- NULL
    row <- data.table::data.table(
        spec_json = shift_persist__spec_json(spec),
        output_dir = tempfile("future-epw-")
    )
    context <- shift_ui_state__ui_plan_context_from_row(row, cases_total = 1L)
    expect_true("epwshiftr / no reference" %in% context$items)
    expect_match(
        context$selection,
        "member r1i1p1f1.*grid gn.*auto by variable.*snd=LImon"
    )

    mock <- shift_test__mock_renderer()
    reporter <- shift_reporter__reporter(shift_ui("dynamic", motion = "none"))
    expect_identical(
        ui_test__msg(reporter$run_started(
            plan,
            "run_534d9b84b235029404b318bd"
        )),
        ""
    )
    expect_length(mock$frames, 1L)
    plain <- cli::ansi_strip(mock$frames[[1L]])
    expect_false(grepl("run 04b318bd", plain[[1L]], fixed = TRUE))
    expect_match(
        paste(plain, collapse = " "),
        "BCC-CSM2-MR.*ssp126.*Enhanced epwshiftr"
    )

    milestone_out <- ui_test__msg({
        reporter$stage_started("resolve", "Resolving inputs.", 1L, 6L)
        reporter$stage_completed("Resolved inputs.")
    })
    reporter$close()
    expect_identical(milestone_out, "")
    expect_equal(mock$closes, 1L)
})

test_that("shift_watch() and generic operation reporters preserve receipts across modes", {
    plan <- ui_test__plan()
    test_local_dependencies(list(shift_job__launch_job = function(...) {
        invisible(0L)
    }))
    run <- shift_run(plan, background = TRUE, ui = shift_ui("none"))
    on.exit(shift_cancel(run), add = TRUE)

    output <- ui_test__msg(
        watched <- shift_watch(run, follow = FALSE, ui = shift_ui("log"))
    )
    expect_s7_class(watched, ShiftRun)
    expect_match(output, "Future EPW", fixed = TRUE)
    expect_match(output, "Workflow", fixed = TRUE)
    expect_match(output, "Activity", fixed = TRUE)
    expect_false(grepl("queued | planned | cases", output, fixed = TRUE))

    log_out <- ui_test__msg({
        rep <- ShiftReporter$new(
            shift_ui("log"),
            run_id = "run-generic-log",
            step_id = "step-generic-log"
        )
        rep$operation_started(
            "collect",
            "Collect CMIP6",
            context = list(items = c("Collect CMIP6", "input request")),
            stage_sequence = c("collect", "extract")
        )
        rep$operation_waiting("12 files collected")
    })
    expect_match(log_out, "Collect CMIP6", fixed = TRUE)
    expect_match(log_out, "ready: 12 files collected", fixed = TRUE)

    expect_identical(
        ui_test__msg({
            rep <- ShiftReporter$new(
                shift_ui("none"),
                run_id = "run-generic-none"
            )
            rep$operation_started("extract", "Extract Climate")
            rep$operation_waiting("3 plans processed")
        }),
        ""
    )

    mock <- shift_test__mock_renderer()
    ops <- c(
        datasets = "operation_completed",
        collect = "operation_waiting",
        collect = "operation_partial",
        download = "operation_detached"
    )
    for (i in seq_along(ops)) {
        rep <- ShiftReporter$new(
            shift_ui("dynamic"),
            run_id = paste0("run-", ops[[i]])
        )
        rep$operation_started(names(ops)[[i]], paste("Stage", i))
        rep[[ops[[i]]]](paste("msg", i))
    }
    expect_identical(mock$commits, rep("done", 4L))
})

test_that("heartbeat details merge live state without unthrottled durable touches", {
    touches <- 0L
    testthat::local_mocked_bindings(
        shift_run_store__job_touch = function(...) {
            touches <<- touches + 1L
            invisible(NULL)
        },
        shift_run_store__job_check_cancel = function(...) invisible(FALSE),
        .package = "epwshiftr"
    )
    reporter <- shift_reporter__reporter(
        shift_ui("none", heartbeat = 10),
        store = list(),
        run_id = "run-test",
        job_id = "job-test"
    )
    reporter$heartbeat(
        details = list(
            unit_type = "catalog",
            catalog_role = "future",
            access_method = "HTTPServer",
            bytes_done = 1024
        )
    )
    reporter$heartbeat(details = list(bytes_done = 2048))

    state <- reporter$snapshot()
    expect_identical(state$current_details$catalog_role, "future")
    expect_identical(state$current_details$access_method, "HTTPServer")
    expect_equal(state$current_details$bytes_done, 2048)
    expect_equal(touches, 1L)
})

test_that("discovery owns one reporter across methods and nested catalog stages", {
    skip_on_cran()
    mock <- shift_test__mock_renderer(strip = TRUE, bind = FALSE)
    reporters <- list()
    withr::local_options(list(cli.width = 112L, cli.num_colors = 1L))
    testthat::local_mocked_bindings(
        shift_tui__ui_renderer = mock$factory,
        shift_resolve__with_query_reporter = function(
            reporter,
            query,
            phase,
            expr
        ) {
            force(expr)
        },
        shift_resolve__as_query = function(x) {
            list(
                index_node = function() "https://example.org",
                collect = function(...) list(count = function() 964L)
            )
        },
        shift_run__task_execute = function(...) {
            stop("unexpected standalone operation")
        },
        shift_resolve__cmip6_coverage_catalog = function(
            request,
            store,
            ui,
            label
        ) {
            reporter <- shift_run__current_reporter()
            reporters[[length(reporters) + 1L]] <<- reporter
            reporter$unit_started(
                "Querying File catalog",
                details = list(unit_type = "catalog", catalog_role = "File")
            )
            rows <- data.table::CJ(
                source_id = request@meta$source,
                experiment_id = request@meta$experiment,
                variable_id = request@meta$variables
            )
            rows[, `:=`(
                variant_label = "r1i1p1f1",
                grid_label = "gn",
                frequency = "mon",
                table_id = "Amon",
                latest = TRUE,
                datetime_start = "1900-01-01T00:00:00Z",
                datetime_end = "2100-12-31T23:59:59Z"
            )]
            reporter$unit_completed(
                sprintf("Indexed %d File catalog records", nrow(rows)),
                details = list(unit_type = "catalog", catalog_role = "File")
            )
            rows
        },
        .package = "epwshiftr"
    )
    test_local_dependencies(list(
        availability = function(...) {
            reporter <- shift_run__current_reporter()
            reporters[[length(reporters) + 1L]] <<- reporter
            shift_datasets(shift_spec__cmip6_scenario(
                source = "Model-A",
                scenario = "ssp585",
                variables = "tas"
            ))
            test_cmip6_availability(...)
        },
        shift_resolve__cmip6_period_coverage = test_dependency_originals$shift_resolve__cmip6_period_coverage
    ))
    transforms <- shift_batch__transforms(c("original_morphing", "bws_btws"))
    transforms$epwshiftr <- monthly_transform("epwshiftr")
    reference <- shift_reference__historical(data.frame(
        period = "reference",
        year = 1973:2005
    ))
    result <- shift_batch__discover_models(
        shift_cmip6(
            model = 3L,
            scenarios = c("ssp126", "ssp245", "ssp370", "ssp585")
        ),
        transforms,
        periods = shift_spec__periods_from_input(list(
            mid = 2041:2060,
            late = 2071:2090
        )),
        references = lapply(transforms, function(x) {
            list(reference = reference)
        }),
        store = tempfile(),
        ui = shift_ui("dynamic"),
        site = "San Francisco"
    )
    expect_equal(nrow(result$identities), 3L)
    expect_equal(mock$opened, 1L)
    expect_equal(length(mock$commits), 1L)
    expect_true(all(vapply(reporters, identical, logical(1L), reporters[[1L]])))
    expect_null(shift_run__current_reporter())
    text <- paste(unlist(mock$frames), collapse = "\n")
    expect_match(text, "San Francisco")
    expect_match(text, "3 GCMs.*4 scenarios.*3 methods")
    expect_match(text, "Future coverage")
    expect_match(text, "Historical coverage")
    expect_match(text, "1973.*2005")
    expect_match(text, "combination 2/2")
    expect_match(text, "specific humidity.*huss.*ps")
    expect_false(grepl("READY|input request|Collect CMIP6|%", text))
    final <- paste(utils::tail(mock$frames, 1L)[[1L]], collapse = "\n")
    expect_match(final, "COMPLETED")
    expect_match(final, "Model-A.*Model-B.*Model-C")
    expect_false(grepl("Now|Cancel|Current search", final))
})

test_that("nested coverage collection persists files and closes its owned store", {
    calls <- shift_test__mock_collect(esgf_test__file_docs("tas_day.nc"))
    testthat::local_mocked_bindings(
        shift_run__task_execute = function(...) {
            stop("unexpected standalone operation")
        },
        .package = "epwshiftr"
    )
    request <- shift_request(
        project = "CMIP6",
        scenarios = "ssp585",
        variables = "tas",
        frequency = "day"
    )
    root <- tempfile("discovery-owned-store-")
    reporter <- shift_reporter__reporter(shift_ui("none"))
    on.exit(reporter$close(), add = TRUE)
    catalog <- shift_run__with_reporter(
        reporter,
        shift_resolve__cmip6_coverage_catalog(
            request,
            root,
            shift_ui("none"),
            "future-coverage"
        )
    )
    expect_equal(nrow(catalog), 1L)
    expect_identical(calls$types, c("Dataset", "File"))
    expect_equal(catalog$variable_id, "tas")
    connection <- ddb_connect(
        file.path(root, "manifest.duckdb"),
        read_only = TRUE
    )
    expect_s4_class(connection, "duckdb_connection")
    ddb_disconnect(connection, shutdown = TRUE)
})

test_that("discovery restores reporter ownership after failures and interrupts", {
    for (interrupted in c(FALSE, TRUE)) {
        reporter <- NULL
        test_local_dependencies(list(availability = function(...) {
            reporter <<- shift_run__current_reporter()
            expect_null(reporter$context()$request_started_at)
            reporter$heartbeat(
                "Waiting for catalog response",
                details = list(
                    request_started_at = as.numeric(Sys.time()),
                    records_received = 12L
                )
            )
            if (interrupted) {
                stop(structure(
                    list(message = "interrupted", call = NULL),
                    class = c("interrupt", "condition")
                ))
            }
            stop("catalog unavailable")
        }))
        transforms <- shift_batch__transforms("original_morphing")
        condition <- tryCatch(
            shift_batch__discover_models(
                shift_cmip6(model = 1L, scenarios = "ssp585"),
                transforms,
                shift_spec__periods_from_input(list(mid = 2041:2060)),
                NULL,
                tempfile(),
                shift_ui("none")
            ),
            error = function(e) e,
            interrupt = function(e) e
        )
        expect_null(shift_run__current_reporter())
        expect_false(is.null(reporter), info = conditionMessage(condition))
        expect_identical(
            reporter$snapshot()$status,
            if (interrupted) "cancelled" else "failed"
        )
    }
})

test_that("catalog callbacks retain truthful request and cache metrics", {
    withr::local_options(epwshiftr.query.timeout = 300)
    reporter <- shift_reporter__reporter(shift_ui("none"))
    on.exit(reporter$close(), add = TRUE)
    reporter$operation_started("collect", "Collect CMIP6")
    query <- EsgQuery$new(index_node = "https://example.org")
    shift_resolve__with_query_reporter(reporter, query, "File", {
        callback <- priv(query)$progress_callback
        callback(list(state = "started"))
        callback(list(state = "completed", downloaded = 128L))
        callback(list(state = "parsed", records = 12L))
        callback(list(state = "cached", records = 3L))
        callback(list(state = "started"))
        callback(list(state = "transfer", download = c(1000, 20)))
    })
    state <- reporter$snapshot()
    expect_equal(state$current_details$bytes_done, 20)
    expect_equal(state$current_details$responses, 1L)
    expect_equal(state$current_details$cache_hits, 1L)
    expect_equal(state$current_details$records_received, 15L)
    state$now_seconds <- state$current_details$request_started_at + 40
    text <- paste(shift_ui_view__ui_query_lines(state, 112L), collapse = " ")
    expect_match(text, "waiting 40s")
    expect_match(text, "timeout 5m 00s")
    expect_match(text, "last response")
    expect_match(
        text,
        "1 responses.*1 cached.*15 File catalog records received"
    )
    expect_false(grepl("%|ETA|downloaded", text))
})

test_that("JSON catalog reads report parsed rows and cache hits separately", {
    cache <- DiskCache$new(tempfile("discovery-cache-"), prune_on_init = FALSE)
    testthat::local_mocked_bindings(
        cache__get = function(...) cache,
        .package = "epwshiftr"
    )
    testthat::local_mocked_bindings(
        curl_fetch_memory = function(...) {
            list(
                content = charToRaw(
                    '{"response":{"numFound":2,"docs":[{"id":"a"},{"id":"b"}]}}'
                ),
                status_code = 200L
            )
        },
        .package = "curl"
    )
    events <- list()
    callback <- function(event) events[[length(events) + 1L]] <<- event
    online <- cache__read_json(
        "https://example.org/catalog",
        cache = TRUE,
        progress_callback = callback
    )
    cached <- cache__read_json(
        "https://example.org/catalog",
        cache = TRUE,
        progress_callback = callback
    )
    expect_equal(online$response, cached$response)
    expect_identical(
        vapply(events, `[[`, character(1L), "state"),
        c("started", "completed", "parsed", "cached")
    )
    expect_equal(events[[3L]]$records, 2L)
    expect_equal(events[[4L]]$records, 2L)
})

test_that("calibration, started cases, and multi-year exports preserve honest units and counts", {
    state <- shift_test__ui_state(
        stage = "morph",
        unit_label = "ERA5 t2m",
        current_details = list(
            unit_type = "reanalysis_variable",
            phase = "unit",
            current = 2L,
            total = 6L
        )
    )
    line <- cli::ansi_strip(shift_ui_view__ui_metric_line(state, 112L))
    expect_match(line, "Variables.*1/6")
    expect_false(grepl("Cases", line))
    expect_match(
        ui_test__plain(shift_ui_view__ui_status_lines(state), " "),
        "Calibration.*ERA5"
    )
    expect_match(
        shift_ui_view__ui_compact_line(state, width = 112L),
        "Calibration.*1/6 variables"
    )

    state$current_details <- list(
        unit_type = "morph_case",
        phase = "unit",
        current = 1L,
        total = 1L
    )
    expect_match(shift_ui_view__ui_metric_line(state), "0/1")
    state$current_details$outcome <- "completed"
    expect_match(shift_ui_view__ui_metric_line(state), "1/1")

    state$stage <- "write_epw"
    state$cases_total <- 1L
    state$outputs_completed <- 2L
    state$current_details <- list(
        unit_type = "epw_export",
        current = 2L,
        total = 20L
    )
    line <- cli::ansi_strip(shift_ui_view__ui_metric_line(state, 112L))
    expect_match(line, "2/20.*exported 2 files")
    expect_false(grepl("exported 2/1", line, fixed = TRUE))

    state$stage <- "resolve"
    state$current_details <- list(phase = "unit", current = 1L, total = 3L)
    expect_match(shift_ui_view__ui_metric_line(state), "node 1 of 3")

    reporter <- shift_reporter__reporter(shift_ui("none"))
    on.exit(reporter$close(), add = TRUE)
    reporter$stage_started("write_epw", "Exporting weather")
    reporter$unit_started(
        "Last file",
        20L,
        20L,
        details = list(unit_type = "epw_export")
    )
    reporter$unit_completed("Exported last file", 20L, 20L)
    reporter$cases_updated(data.table::data.table(status = "completed"))
    expect_equal(reporter$snapshot()$outputs_completed, 20L)

    stamp <- as.POSIXct("2026-09-16 00:00:00", tz = "UTC")
    row <- data.table::data.table(
        run_id = "multi-year",
        status = "completed",
        current_stage = "write_epw",
        started_at = stamp,
        completed_at = stamp + 1
    )
    events <- data.table::data.table(
        stage = "write_epw",
        status = "completed",
        message = "Exported last file",
        created_at = stamp + 1,
        details_json = shift_persist__spec_json(list(
            stage = "write_epw",
            phase = "unit",
            unit_type = "epw_export",
            current = 20L,
            total = 20L,
            outcome = "completed"
        ))
    )
    persisted <- shift_ui_state__ui_table_state(
        row,
        events,
        data.table::data.table(status = "completed")
    )
    expect_equal(persisted$outputs_completed, 20L)
})

test_that("batch viewports cap height, prioritize failures, and outrank warnings with actions", {
    snapshot <- ui_workflows__states()[[1L]]
    ch <- data.table::copy(snapshot$children[rep(seq_len(4L), 8L)])
    n <- nrow(ch)
    ch$child_key <- paste0("child", seq_len(n))
    ch$model <- paste0("Model-", seq_len(n))
    ch$status <- "completed"
    ch$status[31:32] <- c("running", "failed")
    ch$current_stage[31L] <- "download"
    snapshot$children <- ch
    data.table::set(
        snapshot$batch,
        j = c("status", "children", "completed", "active", "failed"),
        value = list("failed", 32L, 30L, 1L, 1L)
    )
    snapshot$activity <- list(
        child31 = list(
            stage = "download",
            unit_label = "Downloading tas",
            elapsed_seconds = 35,
            updated_at = "2026-09-16 00:00:01",
            current_details = list(
                unit_type = "download_session",
                bytes_done = 2048,
                bytes_total = 4096,
                speed_bps = 1024,
                current = 1L,
                total = 2L
            )
        )
    )
    compact_view <- shift_batch_ui__view(snapshot, width = 80L, height = 23L)
    expect_lte(length(compact_view$lines), 23L)
    expect_true(all(cli::ansi_nchar(compact_view$lines, type = "width") <= 79L))
    text <- ui_test__plain(compact_view$lines, " ")
    expect_match(text, "Model-32.*Model-31|Model-31.*Model-32")
    expect_match(text, "Downloading tas")
    expect_match(text, "hidden")
    expect_lte(
        length(shift_batch_ui__view(snapshot, width = 60L, height = 10L)$lines),
        10L
    )

    full <- ui_test__plain(
        shift_batch_ui__view(snapshot, width = 112L, detail = "detail")$lines,
        " "
    )
    expect_match(full, "Model-1.*Model-32")
    expect_match(full, "2026-09-16 00:00:01", fixed = TRUE)
    expect_false(grepl("children hidden", full, fixed = TRUE))

    diag_snap <- ui_workflows__states()[[3L]]
    diag_snap$batch$status <- "failed"
    diag_snap$diagnostics <- data.table::data.table(
        method = "qdm",
        model = "Model-B",
        severity = c(rep("warning", 3L), "error"),
        message = c(paste("Routine", 1:3), "Missing calibration file"),
        action = c(rep(NA_character_, 3L), "Restore calibration and resume")
    )
    view <- ui_test__plain(shift_batch_ui__view(diag_snap, width = 112L)$lines)
    expect_match(view, "Failure.*Missing calibration file")
    expect_match(view, "Action.*Restore calibration and resume")
    expect_match(view, "1 more diagnostics")
    expect_lt(
        regexpr("Missing calibration", view)[[1L]],
        regexpr("Routine", view)[[1L]]
    )
    full_diag <- ui_test__plain(
        shift_batch_ui__view(diag_snap, detail = "detail")$lines,
        " "
    )
    expect_match(full_diag, "Routine 3", fixed = TRUE)
    expect_false(grepl("more diagnostics", full_diag, fixed = TRUE))
})

test_that("compact batch viewport focuses highest-precedence problem and active children", {
    snapshot <- ui_workflows__states()[[1L]]
    ch <- data.table::copy(snapshot$children[rep(seq_len(3L), 2L)])
    n <- nrow(ch)
    ch$child_key <- paste0("child", seq_len(n))
    ch$model <- paste0("Model-", seq_len(n))
    ch$status <- c(
        "completed",
        "planned",
        "queued",
        "blocked",
        "unavailable",
        "stopping"
    )
    ch$current_stage <- "morph"
    snapshot$children <- ch
    data.table::set(
        snapshot$batch,
        j = c("status", "children", "completed", "active", "failed"),
        value = list("unavailable", n, 1L, 2L, 1L)
    )
    snapshot$activity <- list()

    compact_view <- shift_batch_ui__view(snapshot, width = 80L, height = 14L)
    expect_lte(length(compact_view$lines), 14L)
    plain <- ui_test__plain(compact_view$lines, " ")
    expect_match(plain, "UNAVAILABLE", fixed = TRUE)
    expect_match(plain, "Model-5", fixed = TRUE)
    expect_match(plain, "Model-6", fixed = TRUE)
    expect_false(grepl("Model-3", plain, fixed = TRUE))
    expect_false(grepl("Model-4", plain, fixed = TRUE))
    expect_match(plain, "4 children hidden", fixed = TRUE)
})

test_that("batch view renders cancelled counts and calibration activity", {
    batch <- ui_workflows__batch(tempfile("ui-render-snap-"))
    stamp <- as.POSIXct("2026-09-16 00:00:00", tz = "UTC")
    statuses <- c("cancelled", "stopping", "completed")
    ui_state <- list(
        status = "running",
        stage = "morph",
        unit_label = "ERA5 t2m",
        elapsed_seconds = 20,
        current_details = list(
            unit_type = "reanalysis_variable",
            current = 2L,
            total = 6L
        )
    )
    for (i in seq_along(statuses)) {
        plan <- batch@meta$children[[i]]
        batch@meta$children[[i]] <- shift_stage__new(
            ShiftRun,
            "run",
            store_path = plan@store_path,
            ids = list(run_id = paste0("run", i), morph_id = NA_character_),
            meta = list(
                run = data.table::data.table(
                    status = statuses[[i]],
                    task = "future_epw",
                    current_stage = "morph",
                    started_at = stamp,
                    updated_at = stamp + 10
                ),
                jobs = data.table::data.table(heartbeat_at = stamp + 20),
                cases = plan@meta$expected_cases,
                ui_state = ui_state
            )
        )
    }
    snapshot <- shift_batch_ui__snapshot(batch, refresh = FALSE)
    text <- ui_test__plain(
        shift_batch_ui__view(snapshot, width = 112L)$lines,
        " "
    )
    expect_match(text, "1 cancelled")
    expect_match(text, "ERA5 t2m")
    expect_match(text, "Variables.*2/6")

    empty_out <- snapshot
    empty_out$batch$output_dir <- NULL
    expect_no_match(
        ui_test__plain(
            shift_batch_ui__view(empty_out, width = 112L)$lines,
            " "
        ),
        "\\bOutput\\b"
    )
    empty_out$batch$output_dir <- ""
    expect_no_match(
        ui_test__plain(
            shift_batch_ui__view(empty_out, width = 112L)$lines,
            " "
        ),
        "\\bOutput\\b"
    )
})

test_that("frame renderers cap live viewport height and retain full completion receipts", {
    writes <- character()
    mk <- function(height) {
        writes <<- character()
        ShiftFrameRenderer$new(
            backend = "frame",
            terminal = term__adapter(
                height = height,
                num_colors = 1L,
                write = function(text) writes <<- c(writes, text),
                hide_cursor = function() invisible(NULL),
                show_cursor = function() invisible(NULL)
            )
        )
    }

    withr::local_options(list(cli.width = 80L))
    r1 <- mk(8L)
    r1$draw(paste("row", 1:30), compact = "safe compact status")
    r1$suspend(function() writes <<- c(writes, "diagnostic\n"))
    expect_match(utils::tail(writes, 1L), "safe compact status", fixed = TRUE)
    expect_false(grepl("row 30", utils::tail(writes, 1L), fixed = TRUE))
    r1$commit()
    expect_match(utils::tail(writes, 1L), "row 30\n", fixed = TRUE)
    expect_false(r1$active())

    r2 <- mk(24L)
    testthat::local_mocked_bindings(shift_tui__ui_renderer = function(...) r2)
    rep <- shift_reporter__reporter(
        shift_ui("dynamic", detail = "detail", motion = "none"),
        run_id = "multi-year-receipt"
    )
    rep$operation_started("write_epw", "Future EPW")
    paths <- file.path(
        "/exports",
        paste0("Weather_Model-A_ssp585_", 2041:2060, ".epw")
    )
    run <- shift_test__run_stage(
        "multi-year-receipt",
        output_dir = "/exports",
        task = "future_epw",
        cases = data.table::data.table(status = "completed")
    )
    rep$run_completed(run, data.table::data.table(export_path = paths))
    receipt <- cli::ansi_strip(utils::tail(writes, 1L))
    expect_match(receipt, "/exports", fixed = TRUE)
    expect_true(all(vapply(
        basename(paths),
        grepl,
        logical(1L),
        x = receipt,
        fixed = TRUE
    )))
    expect_false(r2$active())
})

test_that("R and CLI batch watch leave a complete final receipt and handle fallback/interrupt", {
    states <- ui_workflows__states()
    run_batch_watch <- function(
        follow = TRUE,
        draw_ok = TRUE,
        interrupt = FALSE
    ) {
        index <- 0L
        mock <- shift_test__mock_renderer(draw_ok = draw_ok, bind = FALSE)
        text <- ui_test__msg(
            testthat::with_mocked_bindings(
                invisible(shift_batch_ui__watch(
                    NULL,
                    follow,
                    interval = 0.1,
                    events = 10L,
                    ui = shift_ui("dynamic", motion = "none")
                )),
                shift_tui__ui_renderer = mock$factory,
                shift_batch__refresh = function(x) x,
                shift_job__watch_sleep = function(...) {
                    if (interrupt) {
                        stop(structure(
                            list(message = "interrupt", call = NULL),
                            class = c("interrupt", "condition")
                        ))
                    }
                    NULL
                },
                shift_job__watch_now = function() {
                    as.POSIXct(index * 10, origin = "1970-01-01")
                },
                shift_batch_ui__snapshot = function(...) {
                    index <<- index + 1L
                    if (follow && index == 1L) states[[1L]] else states[[3L]]
                },
                .package = "epwshiftr"
            ),
            " "
        )
        list(text = text, mock = mock)
    }

    for (follow in c(FALSE, TRUE)) {
        res <- run_batch_watch(follow = follow)
        expect_match(res$text, "Future EPW Batch.*8 EPW files")
        expect_identical("draw" %in% res$mock$calls, follow)
        expect_identical(utils::tail(res$mock$calls, 1L), "close")
    }
    fallback <- run_batch_watch(draw_ok = FALSE)
    expect_equal(fallback$mock$closes, 1L)
    expect_match(fallback$text, "8 EPW files", fixed = TRUE)

    interrupted <- run_batch_watch(interrupt = TRUE)
    expect_equal(interrupted$mock$closes, 1L)
    expect_match(
        interrupted$text,
        "Stopped watching; batch children continue",
        fixed = TRUE
    )

    mock_cli <- shift_test__mock_renderer()
    testthat::local_mocked_bindings(
        shift_get = function(...) NULL,
        shift_batch_get = function(...) NULL,
        shift_batch_ui__snapshot = function(...) states[[1L]]
    )
    cli_text <- ui_test__msg(
        invisible(epwshiftr_cli_shift_watch_follow(
            NULL,
            "batch-test",
            batch_id = "batch-test",
            progress = "dynamic",
            count = 1L
        )),
        " "
    )
    expect_match(cli_text, "Future EPW Batch")
    expect_identical(utils::tail(mock_cli$calls, 1L), "close")
})

test_that("download resume, discovery context, and config templates respect output policy", {
    flags <- epwshiftr_cli_parse_command(character(), flags = "--network")
    expect_identical(
        epwshiftr_cli_task_ui(flags, quiet = TRUE)@progress,
        "none"
    )

    seen <- logical()
    downloader <- list(resume = function(...) {
        seen <<- c(seen, list(...)$progress)
        data.table::data.table()
    })
    testthat::local_mocked_bindings(epwshiftr_cli_downloader = function(...) {
        downloader
    })
    for (mode in c("quiet", "json", "jsonl")) {
        args <- list(
            store = list(sync_downloads = function(...) NULL),
            command = "resume",
            args = c("--session", "test")
        )
        args[[mode]] <- TRUE
        do.call(epwshiftr_cli_download, args)
    }
    expect_identical(seen, rep(FALSE, 3L))

    ui <- shift_ui("log")
    ui@batch_context <- list(
        kind = "discovery",
        current = 2L,
        total = 3L,
        message = "method 2/3: qdm \u00b7 CEDA \u00b7 tas, hurs"
    )
    reporter <- shift_reporter__reporter(ui)
    on.exit(reporter$close(), add = TRUE)
    lines <- capture.output(
        {
            reporter$operation_started("collect", "Collect CMIP6")
            reporter$unit_started("Collecting Dataset catalog", 1L, 2L)
            reporter$heartbeat(force = TRUE)
            reporter$heartbeat(force = TRUE)
        },
        type = "message"
    )
    expect_match(
        ui_test__plain(lines),
        "Discovery.*method 2/3: qdm.*CEDA.*tas, hurs"
    )
    expect_equal(sum(grepl("method 2/3", lines, fixed = TRUE)), 1L)
    expect_match(
        cli::ansi_strip(shift_ui_view__ui_compact_line(
            reporter$snapshot(),
            width = 80L
        )),
        "method 2/3: qdm.*CEDA.*tas, hurs"
    )

    ui@progress <- "none"
    quiet <- shift_reporter__reporter(ui)
    on.exit(quiet$close(), add = TRUE)
    expect_identical(
        ui_test__msg(quiet$operation_started("collect", "Collect CMIP6"), " "),
        ""
    )

    testthat::local_mocked_bindings(esg_store_dir = function(...) {
        stop("Unexpected store init")
    })
    out <- epwshiftr_cli(c(
        "--quiet",
        "shift",
        "config",
        "example",
        "--methods",
        "original_morphing"
    ))
    expect_equal(out$status, 0L, info = out$error)
})

test_that("weather comparison excludes missing codes and weights valid hourly rows", {
    original <- get_cache_epw()
    baseline <- epw_file_read(original)$data()
    paths <- vapply(
        c(2L, 3L),
        function(n) {
            path <- tempfile(fileext = ".epw")
            writeLines(readLines(original, n = 8L), path)
            values <- data.table::copy(baseline[seq_len(n)])
            data.table::set(
                values,
                j = "dry_bulb_temperature",
                value = if (n == 2L) c(10, 99.9) else 20
            )
            data.table::set(
                values,
                j = "relative_humidity",
                value = if (n == 2L) c(50, 999) else 80
            )
            data.table::fwrite(
                values[, EPW_FILE_COLUMNS, with = FALSE],
                path,
                append = TRUE,
                col.names = FALSE,
                quote = FALSE,
                na = ""
            )
            path
        },
        character(1L)
    )
    withr::defer(unlink(paths))
    result <- shift_inspect__weather(c(paths, tempfile("missing-")))
    expect_equal(
        c(
            result$weather_hours,
            result$temperature_hours,
            result$humidity_hours,
            result$unreadable_files
        ),
        c(5L, 4L, 4L, 1L)
    )
    expect_equal(
        c(result$mean_temperature_c, result$mean_relative_humidity_pct),
        c(17.5, 72.5)
    )
    expect_true(nzchar(result$weather_error))
})

test_that("cancellation overrides stale worker frames in R and CLI watch", {
    root <- tempfile("ui-cancel-")
    on.exit(unlink(root, recursive = TRUE), add = TRUE)
    stamp <- as.POSIXct("2026-09-18 01:23:45", tz = "UTC")
    id <- "cancel-test"
    payload <- list(
        run_id = id,
        run = data.table::data.table(
            run_id = id,
            task = "future_epw",
            status = "running",
            current_stage = "morph",
            spec_json = "{}",
            started_at = stamp,
            updated_at = stamp + 10,
            completed_at = as.POSIXct(NA),
            last_error = NA_character_
        ),
        cases = data.table::data.table(),
        events = data.table::data.table(
            event_id = "first",
            stage = "morph",
            status = "running",
            created_at = stamp + 10,
            message = "Morphing",
            details_json = "{}"
        ),
        jobs = data.table::data.table(
            job_id = "cancel-job",
            status = "running"
        ),
        ui_state = list(
            run_id = id,
            task_label = "Future EPW",
            status = "running",
            stage = "morph",
            unit_label = "ssp585",
            elapsed_seconds = 10,
            current_details = list(
                unit_type = "morph_case",
                current = 1L,
                total = 2L
            )
        )
    )
    path <- shift_run_store__live_path(root, id)
    dir.create(dirname(path), recursive = TRUE)
    store_write_json_atomic(
        payload,
        path,
        auto_unbox = TRUE,
        dataframe = "rows",
        null = "null",
        na = "null",
        POSIXt = "ISO8601"
    )
    run <- shift_run_store__live_cancel_mark(root, id, "cancel-job", "stopping")
    expect_identical(
        c(run@meta$run$status, run@meta$ui_state$status, run@meta$jobs$status),
        rep("stopping", 3L)
    )
    expect_false(is.na(run@meta$jobs$cancel_requested_at))

    run@meta$ui_state$status <- "running"
    testthat::local_mocked_bindings(
        shift_outputs = function(...) data.table::data.table(),
        shift_job__watch_now = function() stamp + 60
    )
    view <- shift_ui_view__ui_run_view(run)
    expect_identical(view$state$status, "stopping")
    expect_equal(view$state$elapsed_seconds, 60)
    expect_match(ui_test__plain(view$lines, " "), "STOPPING")
    expect_match(cli::ansi_strip(view$compact), "STOPPING")

    snapshot <- list(
        run = run@meta$run,
        cases = run@meta$cases,
        events = run@meta$events,
        outputs = data.table::data.table(),
        diagnostics = shift_stage__diagnostics_empty()
    )
    attr(snapshot, "shift_ui_state") <- run@meta$ui_state
    mock <- shift_test__mock_renderer()
    testthat::local_mocked_bindings(
        epwshiftr_cli_shift_watch_snapshot = function(...) snapshot
    )
    ui_test__msg(
        invisible(epwshiftr_cli_shift_watch_follow(
            NULL,
            id,
            progress = "dynamic",
            count = 1L
        )),
        " "
    )
    frames <- c(unlist(mock$frames), mock$compacts)
    expect_match(ui_test__plain(frames, " "), "STOPPING")
    expect_false(any(grepl("RUNNING", frames, fixed = TRUE)))

    snapshot$run$status <- "cancelled"
    snapshot$run$completed_at <- stamp + 30
    terminal <- shift_ui_view__ui_table_view(
        snapshot$run,
        snapshot$cases,
        snapshot$events,
        ui_state = attr(snapshot, "shift_ui_state")
    )
    expect_identical(terminal$state$status, "cancelled")
    expect_equal(terminal$state$elapsed_seconds, 30)
})

test_that("R and CLI batch watchers emit late and terminal events once", {
    events <- data.table::data.table(
        event_id = c("a1", "a2", "b1", "a3", "a4"),
        run_id = c("run-a", "run-a", "run-b", "run-a", "run-a"),
        child_key = c("a", "a", "b", "a", "a"),
        method = "qdm",
        model = "Model-A",
        stage = "morph",
        status = c("running", "failed", "running", "running", "completed"),
        message = c(
            "A started",
            "Late failure A2",
            "B started",
            "Final event A3",
            "Final event A4"
        ),
        created_at = as.POSIXct("2026-09-18 01:00:00", tz = "UTC") +
            seq_len(5L),
        details_json = "{}"
    )
    states <- ui_workflows__states()
    ev_slices <- list(events[c(1L, 3L)], events[1:3], events[1:3], events)
    snapshots <- lapply(seq_len(4L), function(i) {
        s <- states[[if (i == 4L) 3L else 1L]]
        s$events <- events[0]
        attr(s, "shift_ui_events") <- ev_slices[[i]]
        s
    })
    index <- 0L
    testthat::local_mocked_bindings(
        shift_get = function(...) NULL,
        shift_batch_get = function(...) NULL,
        shift_batch__refresh = function(x) x,
        shift_job__watch_sleep = function(...) NULL,
        shift_job__watch_now = function() {
            as.POSIXct(index * 10, origin = "1970-01-01")
        },
        shift_batch_ui__snapshot = function(...) {
            index <<- index + 1L
            snapshots[[index]]
        }
    )
    output <- capture.output(invisible(epwshiftr_cli_shift_watch_follow(
        NULL,
        "batch-test",
        batch_id = "batch-test",
        jsonl = TRUE,
        progress = "none",
        interval = 0,
        event_count = 0L
    )))
    records <- lapply(output, jsonlite::fromJSON)
    expect_identical(
        vapply(records, `[[`, character(1L), "type"),
        c("snapshot", "event", "event", "event", "terminal")
    )
    expect_identical(
        vapply(records[2:4], function(x) x$event$event_id, character(1L)),
        c("a2", "a3", "a4")
    )
    for (interface in c("R", "CLI")) {
        index <- 0L
        out <- capture.output(
            if (interface == "R") {
                invisible(shift_batch_ui__watch(
                    NULL,
                    TRUE,
                    0.1,
                    0L,
                    shift_ui("log")
                ))
            } else {
                invisible(epwshiftr_cli_shift_watch_follow(
                    NULL,
                    "batch-test",
                    batch_id = "batch-test",
                    progress = "log",
                    interval = 0,
                    event_count = 0L
                ))
            },
            type = "message"
        )
        for (msg in events$message[c(2L, 4L, 5L)]) {
            expect_equal(
                sum(grepl(msg, out, fixed = TRUE)),
                1L,
                info = interface
            )
        }
    }
})

test_that("single-run show detail retains all rows and long fields without changing JSON", {
    withr::local_options(list(cli.width = 60L, cli.num_colors = 1L))
    long_path <- paste0(
        "/weather/",
        strrep("reference-model/", 8L),
        "25_weather.epw"
    )
    action <- paste0(
        "Recover ",
        strrep("missing historical input ", 8L),
        "ACTION_END"
    )
    raw <- '{"raw_debug_payload":"RAW_PAYLOAD_END"}'
    run <- shift_test__run_stage(
        "show-detail",
        spec_json = raw,
        events = data.table::data.table(
            stage = "morph",
            status = "completed",
            message = paste0("EVENT_", seq_len(25L), "_END"),
            created_at = Sys.time(),
            details_json = raw
        )
    )
    outputs <- data.table::data.table(
        path = c(paste0("/outputs/", seq_len(24L), ".epw"), long_path)
    )
    testthat::local_mocked_bindings(
        cli_shift__target = function(...) run,
        shift_cases = function(...) data.table::data.table(),
        shift_outputs = function(...) outputs,
        shift_diagnostics = function(...) {
            data.table::data.table(
                stage = "morph",
                severity = "error",
                action = action
            )
        },
        shift_explain = function(...) {
            data.table::data.table(stage = "morph", status = "ready")
        }
    )
    snapshots <- lapply(
        list(character(), "--verbose", "--debug"),
        function(flag) {
            epwshiftr_cli_shift_show(NULL, c("--run", "show-detail", flag))
        }
    )
    output <- lapply(snapshots, function(v) {
        ui_test__msg(epwshiftr_cli_render_shift_show(v), "")
    })
    expect_identical(
        vapply(snapshots, attr, character(1L), "shift_ui_detail"),
        c("normal", "detail", "debug")
    )
    expect_false(grepl("EVENT_25_END", output[[1L]], fixed = TRUE))
    for (index in 2:3) {
        text <- gsub("[[:space:]]", "", output[[index]])
        expect_match(text, long_path, fixed = TRUE)
        expect_match(text, gsub("[[:space:]]", "", action), fixed = TRUE)
        expect_match(text, "EVENT_25_END", fixed = TRUE)
    }
    expect_false(grepl("RAW_PAYLOAD_END", output[[2L]], fixed = TRUE))
    expect_match(output[[3L]], "RAW_PAYLOAD_END", fixed = TRUE)
    json <- lapply(
        snapshots,
        jsonlite::toJSON,
        dataframe = "rows",
        POSIXt = "ISO8601"
    )
    expect_identical(json[[1L]], json[[2L]])
    expect_identical(json[[1L]], json[[3L]])
})

# vim: fdm=marker :
