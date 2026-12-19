#' @include utils.R state-primitives.R
NULL

# Zero-workflow terminal layout, ANSI measurement/wrapping/truncation, semantic
# status styling, progress bars, boxed/borderless table rendering, terminal
# capability adapter, and ESGF receipt primitives. Consumed strictly downward by
# R/shift-ui-views.R, R/shift-ui-runtime.R, R/shift-ui-render.R, and
# R/cli-render.R.

# Terminal capability & writer adapter {{{

# Query POSIX TTY row count at most twice a second; redirected output never
# opens /dev/tty.
# term__terminal_height {{{
term__terminal_height <- local({
    checked <- as.POSIXct(NA)
    value <- NULL
    function(output = cli::cli_output_connection()) {
        if (
            .Platform$OS.type == "windows" ||
                !file.exists("/bin/stty") ||
                !isTRUE(tryCatch(
                    base::isatty(output),
                    error = function(e) FALSE
                ))
        ) {
            return(NULL)
        }
        now <- Sys.time()
        if (
            !is.na(checked) &&
                as.numeric(difftime(now, checked, units = "secs")) < 0.5
        ) {
            return(value)
        }
        checked <<- now
        size <- tryCatch(
            suppressWarnings(system2(
                "/bin/stty",
                "size",
                stdin = "/dev/tty",
                stdout = TRUE,
                stderr = FALSE
            )),
            error = function(e) character()
        )
        rows <- if (length(size)) {
            suppressWarnings(as.integer(strsplit(
                trimws(size[[1L]]),
                "[[:space:]]+"
            )[[1L]][1L]))
        } else {
            NA_integer_
        }
        value <<- if (!is.na(rows) && rows >= 2L) rows else NULL
        value
    }
})
# }}}

# Wrap either a scalar capability value or a zero-argument getter into a
# callable getter with a safe fallback.
# term__capability_getter {{{
term__capability_getter <- function(value, default_fn) {
    if (is.null(value)) {
        return(default_fn)
    }
    if (is.function(value)) {
        return(value)
    }
    force(value)
    function() value
}
# }}}

# Build a narrow injectable terminal capability and writer adapter used by
# ShiftFrameRenderer, session capability checks, and watch loops so runtime
# behavior is testable without mocking TTY/stty globals.
# term__adapter {{{
term__adapter <- function(
    output = cli::cli_output_connection(),
    width = NULL,
    height = NULL,
    is_tty = NULL,
    is_ansi_tty = NULL,
    is_dynamic_tty = NULL,
    num_colors = NULL,
    is_utf8 = NULL,
    write = NULL,
    hide_cursor = NULL,
    show_cursor = NULL,
    progress_open = NULL,
    progress_update = NULL,
    progress_close = NULL,
    env = NULL,
    env_get = NULL
) {
    if (!is.null(write) && !is.function(write)) {
        cli::cli_abort("`write` must be a function or `NULL`.")
    }
    if (!is.null(env_get) && !is.function(env_get)) {
        cli::cli_abort("`env_get` must be a function or `NULL`.")
    }
    env_reader <- if (!is.null(env_get)) {
        env_get
    } else if (!is.null(env)) {
        env_map <- stats::setNames(as.character(env), names(env))
        function(name, unset = "") {
            if (name %in% names(env_map) && !is.na(env_map[[name]])) {
                unname(env_map[[name]])
            } else {
                unset
            }
        }
    } else {
        function(name, unset = "") Sys.getenv(name, unset = unset)
    }
    writer_fn <- state__coalesce(write, function(text) {
        cat(text, file = output, sep = "")
        flush.console()
        invisible(NULL)
    })
    structure(
        list(
            output = output,
            explicit_height = !is.null(height),
            width = term__capability_getter(width, function() {
                tryCatch(cli::console_width(), error = function(e) 80L)
            }),
            height = term__capability_getter(height, function() {
                term__terminal_height(output)
            }),
            is_tty = term__capability_getter(is_tty, function() {
                tryCatch(isTRUE(base::isatty(output)), error = function(e) {
                    FALSE
                })
            }),
            is_ansi_tty = term__capability_getter(is_ansi_tty, function() {
                tryCatch(
                    isTRUE(cli::is_ansi_tty(output)),
                    error = function(e) FALSE
                )
            }),
            is_dynamic_tty = term__capability_getter(
                is_dynamic_tty,
                function() {
                    tryCatch(
                        isTRUE(cli::is_dynamic_tty(output)),
                        error = function(e) FALSE
                    )
                }
            ),
            num_colors = term__capability_getter(num_colors, function() {
                tryCatch(cli::num_ansi_colors(), error = function(e) 1L)
            }),
            is_utf8 = term__capability_getter(is_utf8, function() {
                tryCatch(isTRUE(cli::is_utf8_output()), error = function(e) {
                    FALSE
                })
            }),
            write = writer_fn,
            hide_cursor = state__coalesce(hide_cursor, function() {
                try(cli::ansi_hide_cursor(output), silent = TRUE)
                invisible(NULL)
            }),
            show_cursor = state__coalesce(show_cursor, function() {
                try(cli::ansi_show_cursor(output), silent = TRUE)
                invisible(NULL)
            }),
            progress_open = state__coalesce(progress_open, function(status) {
                cli::cli_progress_bar(
                    name = "Future EPW",
                    total = NA,
                    status = status,
                    format = "{cli::pb_status}",
                    current = FALSE,
                    auto_terminate = FALSE,
                    .auto_close = FALSE
                )
            }),
            progress_update = state__coalesce(
                progress_update,
                function(id, status) {
                    cli::cli_progress_update(
                        id = id,
                        inc = 0L,
                        status = status,
                        force = TRUE
                    )
                    TRUE
                }
            ),
            progress_close = state__coalesce(
                progress_close,
                function(id, result = "done") {
                    cli::cli_progress_done(id = id, result = result)
                    invisible(NULL)
                }
            ),
            env_get = env_reader
        ),
        class = "epwshiftr_term_adapter"
    )
}
# }}}

# }}}

# Geometry, width/height & ANSI text layout primitives {{{

# Resolve a positive integer console width with safe fallback to 80 columns.
# term__width {{{
term__width <- function(width = NULL, terminal = NULL) {
    if (is.null(width)) {
        width <- if (!is.null(terminal) && is.function(terminal$width)) {
            terminal$width()
        } else {
            tryCatch(cli::console_width(), error = function(e) 80L)
        }
    }
    w <- suppressWarnings(as.integer(width[[1L]]))
    if (!length(w) || is.na(w) || w < 1L) 80L else w
}
# }}}

# Reserve one trailing column so wrapped terminal frames never auto-scroll on
# exact right-margin writes.
# term__dashboard_width {{{
term__dashboard_width <- function(width = NULL, terminal = NULL) {
    max(1L, term__width(width, terminal = terminal) - 1L)
}
# }}}

# Resolve usable viewport row count (one row reserved below live frame).
# term__height {{{
term__height <- function(height = NULL, terminal = NULL) {
    h <- height
    if (
        is.null(h) &&
            !is.null(terminal) &&
            isTRUE(terminal$explicit_height) &&
            is.function(terminal$height)
    ) {
        h <- terminal$height()
    }
    if (is.null(h)) {
        h <- getOption("epwshiftr.ui.height")
    }
    if (is.null(h)) {
        detected <- if (!is.null(terminal) && is.function(terminal$height)) {
            terminal$height()
        } else {
            term__terminal_height()
        }
        lines_env <- if (!is.null(terminal) && is.function(terminal$env_get)) {
            terminal$env_get("LINES", "24")
        } else {
            Sys.getenv("LINES", "24")
        }
        h <- state__coalesce(detected, lines_env)
    }
    h <- suppressWarnings(as.integer(h[1L]))
    if (!length(h) || is.na(h) || h < 2L) {
        h <- 24L
    }
    max(1L, h - 1L)
}
# }}}

# Compute outer box width, panel toggle, and inner content width for a viewport.
# term__layout {{{
term__layout <- function(width = NULL, terminal = NULL) {
    terminal_w <- term__width(width, terminal = terminal)
    outer <- term__dashboard_width(terminal_w)
    panel <- terminal_w >= 60L
    list(
        terminal = terminal_w,
        width = outer,
        panel = panel,
        content_width = if (panel) max(1L, outer - 4L) else outer
    )
}
# }}}

# Temporarily set console width options for the calling frame.
# term__use_width {{{
term__use_width <- function(width, env = parent.frame()) {
    if (is.null(width)) {
        return(invisible(NULL))
    }
    old <- options(width = width, cli.width = width)
    withr::defer(options(old), envir = env)
    invisible(NULL)
}
# }}}

# Sanitize embedded newlines and trim an ANSI string to fit within width.
# term__fit {{{
term__fit <- function(x, width = term__width()) {
    x <- gsub("[\r\n]+", " ", as.character(state__coalesce(x, "")))
    cli::ansi_strtrim(x, term__width(width))
}
# }}}

# Break an unbroken ANSI string into width-bounded chunks via binary search on
# visible display width.
# term__hard_wrap {{{
term__hard_wrap <- function(x, width) {
    width <- max(1L, term__width(width))
    rem <- as.character(state__coalesce(x, ""))[[1L]]
    parts <- list()
    while (cli::ansi_nchar(rem, type = "width") > width) {
        n <- cli::ansi_nchar(rem, type = "chars")
        lo <- 1L
        hi <- n
        best <- 0L
        while (lo <= hi) {
            mid <- as.integer((lo + hi) %/% 2L)
            if (
                cli::ansi_nchar(
                    cli::ansi_substr(rem, 1L, mid),
                    type = "width"
                ) <=
                    width
            ) {
                best <- mid
                lo <- mid + 1L
            } else {
                hi <- mid - 1L
            }
        }
        best <- max(1L, best)
        parts[[length(parts) + 1L]] <- term__fit(
            cli::ansi_substr(rem, 1L, best),
            width
        )
        rem <- cli::ansi_substr(rem, best + 1L, n)
    }
    parts[[length(parts) + 1L]] <- rem
    unlist(parts, use.names = FALSE)
}
# }}}

# Word-wrap an ANSI string to width, hard-wrapping any oversized tokens.
# term__wrap_lines {{{
term__wrap_lines <- function(value, width) {
    width <- max(1L, term__width(width))
    wrapped <- cli::ansi_strwrap(value, width = width)
    if (!length(wrapped)) {
        return("")
    }
    unlist(
        lapply(wrapped, term__hard_wrap, width = width),
        use.names = FALSE
    )
}
# }}}

# Wrap value with a leading prefix on line 1 and aligned continuation indent on
# subsequent lines.
# term__prefixed_lines {{{
term__prefixed_lines <- function(
    prefix,
    value,
    width,
    continuation = NULL
) {
    width <- max(1L, term__width(width))
    prefix <- as.character(state__coalesce(prefix, ""))[[1L]]
    value <- gsub(
        "[\r\n]+",
        " ",
        as.character(state__coalesce(value, ""))[[1L]]
    )
    pw <- cli::ansi_nchar(prefix, type = "width")
    if (pw >= width) {
        return(c(
            term__fit(prefix, width),
            term__wrap_lines(value, width)
        ))
    }
    wrapped <- term__wrap_lines(value, max(1L, width - pw))
    cont <- state__coalesce(continuation, strrep(" ", min(pw, width)))
    lines <- paste0(
        c(prefix, rep(cont, max(0L, length(wrapped) - 1L))),
        wrapped
    )
    vapply(lines, term__fit, character(1L), width = width)
}
# }}}

# Format one aligned key-value line with semantic label emphasis.
# term__labeled_line {{{
term__labeled_line <- function(label, value) {
    padded <- paste0(
        label,
        strrep(" ", max(1L, 9L - cli::ansi_nchar(label, type = "width")))
    )
    trimmed <- trimws(padded)
    styled <- if (trimmed %in% c("Plan", "Flow", "Status", "Summary")) {
        cli::style_bold(cli::col_blue(padded))
    } else if (trimmed %in% c("Failure", "Stopped")) {
        cli::style_bold(cli::col_red(padded))
    } else {
        cli::style_dim(padded)
    }
    paste0(styled, value)
}
# }}}

# Format a wrapped aligned key-value block constrained to width.
# term__labeled_lines {{{
term__labeled_lines <- function(label, value, width) {
    pfx <- term__labeled_line(label, "")
    cont <- strrep(" ", cli::ansi_nchar(pfx, type = "width"))
    term__prefixed_lines(pfx, value, width, cont)
}
# }}}

# Format a key-value field either as one truncated compact line or wrapped lines.
# term__field {{{
term__field <- function(label, value, width, compact = FALSE) {
    if (isTRUE(compact)) {
        term__fit(term__labeled_line(label, value), width)
    } else {
        term__labeled_lines(label, value, width)
    }
}
# }}}

# Greedily pack separator-delimited items onto lines within width.
# term__pack_items {{{
term__pack_items <- function(items, width, separator = " \u00b7 ") {
    width <- max(1L, as.integer(width))
    items <- state__chr_nonempty(state__coalesce(items, character()))
    if (!length(items)) {
        return("")
    }
    parts <- list()
    cur <- ""
    for (item in items) {
        cand <- if (nzchar(cur)) paste0(cur, separator, item) else item
        if (cli::ansi_nchar(cand, type = "width") <= width) {
            cur <- cand
            next
        }
        if (nzchar(cur)) {
            parts[[length(parts) + 1L]] <- cur
            cur <- ""
        }
        wrapped <- term__wrap_lines(item, width = width)
        if (length(wrapped) > 1L) {
            parts[[length(parts) + 1L]] <- wrapped[-length(wrapped)]
        }
        cur <- wrapped[[length(wrapped)]]
    }
    parts[[length(parts) + 1L]] <- cur
    unlist(parts, use.names = FALSE)
}
# }}}

# Extract a clean single-line summary from an error message string.
# term__error_summary {{{
term__error_summary <- function(message) {
    msg <- cli::ansi_strip(as.character(state__coalesce(
        message,
        "Unknown error."
    )))
    lines <- trimws(unlist(strsplit(msg, "[\r\n]+")))
    lines <- lines[nzchar(lines)]
    if (!length(lines)) {
        return("Unknown error.")
    }
    sub("^[!xX][[:space:]]*", "", lines[[1L]])
}
# }}}

# Print a pre-rendered view object containing lines, nodes, and cases.
# term__print_view {{{
term__print_view <- function(view, include_tables = TRUE) {
    for (line in view$lines) {
        if (nzchar(cli::ansi_strip(line))) cli::cli_verbatim(line)
    }
    if (isTRUE(include_tables)) {
        for (line in c(view$nodes, view$cases)) {
            cli::cli_verbatim(line)
        }
    }
    invisible(view)
}
# }}}

# }}}

# Unified semantic status tokens, colors, glyphs, spinner & progress bars {{{

# Canonical semantic status-to-color mapping shared by CLI tables and TUI views.
TERM_STATUS_STYLES <- list(
    completed = cli::col_green,
    skipped = cli::col_blue,
    reused = cli::col_blue,
    fallback = cli::col_blue,
    waiting = cli::col_blue,
    queued = cli::col_blue,
    planned = cli::col_blue,
    partial = cli::col_yellow,
    stopping = cli::col_yellow,
    rejected = cli::col_yellow,
    failed = cli::col_red,
    blocked = cli::col_red,
    unavailable = cli::col_red,
    cancelled = cli::col_red,
    running = cli::col_cyan,
    active = cli::col_cyan,
    current = cli::col_cyan,
    muted = cli::col_grey
)

# Map CLI/table status strings onto canonical semantic tokens.
TERM_TABLE_STATUS_TOKENS <- local({
    groups <- list(
        failed = c(
            "error",
            "fail",
            "failed",
            "failure",
            "cancelled",
            "missing",
            "retracted",
            "invalid",
            "bad",
            "blocked",
            "size_mismatch",
            "sha256_mismatch",
            "readback_failed",
            "qa_failed",
            "materially_drifted",
            "unusable"
        ),
        partial = c(
            "warn",
            "warning",
            "stale",
            "changed",
            "deprecated",
            "cooldown",
            "retry",
            "retryable",
            "interrupted",
            "usable_with_warnings"
        ),
        completed = c(
            "ok",
            "pass",
            "usable",
            "done",
            "current",
            "success",
            "verified",
            "complete",
            "completed",
            "bit_exact",
            "numerically_equivalent"
        ),
        running = c(
            "queued",
            "downloading",
            "running",
            "enqueue",
            "check",
            "new",
            "skipped"
        ),
        muted = c("none", "unknown", "na")
    )
    unlist(lapply(names(groups), function(tok) {
        keys <- groups[[tok]]
        stats::setNames(rep(tok, length(keys)), keys)
    }))
})

# Canonical single-glyph status indicators for TUI panels and stage rails.
TERM_STATUS_GLYPHS <- c(
    completed = "\u2714",
    skipped = "\u21aa",
    reused = "\u21aa",
    partial = "!",
    fallback = "\u21aa",
    rejected = "\u2716",
    failed = "\u2716",
    blocked = "\u2716",
    unavailable = "\u2716",
    cancelled = "\u25a0",
    stopping = "!",
    waiting = "\u25cb",
    planned = "\u25cb",
    current = "\u25cf",
    queued = "\u25cb",
    pending = "\u25cb"
)

# Map an arbitrary table status label to its canonical semantic color token.
# term__status_token {{{
term__status_token <- function(x) {
    if (is.null(x) || !length(x)) {
        return("none")
    }
    key <- tolower(as.character(x[[1L]]))
    if (is.na(key) || !nzchar(key) || identical(key, "-")) {
        return("none")
    }
    if (key %in% names(TERM_TABLE_STATUS_TOKENS)) {
        unname(TERM_TABLE_STATUS_TOKENS[[key]])
    } else {
        "none"
    }
}
# }}}

# Apply the canonical semantic color function for status to text.
# term__colorize {{{
term__colorize <- function(status, text, default = NULL) {
    if (is.null(status) || !length(status) || identical(status, "none")) {
        return(text)
    }
    key <- as.character(status[[1L]])
    fn <- if (key %in% names(TERM_STATUS_STYLES)) {
        TERM_STATUS_STYLES[[key]]
    } else {
        default
    }
    if (is.function(fn)) fn(text) else text
}
# }}}

# Render a bold colored status badge for panel headers.
# term__status_badge {{{
term__status_badge <- function(status, stage = NULL) {
    st <- tolower(as.character(state__coalesce(status, "running"))[[1L]])
    label <- if (identical(st, "waiting")) {
        if (isTRUE(stage %in% c("collect", "datasets"))) {
            "CATALOG READY"
        } else {
            "STEP COMPLETE"
        }
    } else {
        toupper(st)
    }
    cli::style_bold(term__colorize(st, label, default = cli::col_cyan))
}
# }}}

# Return the active spinner glyph for a motion policy and frame counter.
# term__spinner {{{
term__spinner <- function(
    motion = c("none", "full", "reduced"),
    frame = 0L
) {
    motion <- match.arg(motion)
    if (identical(motion, "none")) {
        return("")
    }
    if (identical(motion, "reduced")) {
        return("\u25cf")
    }
    frames <- c(
        "\u280b",
        "\u2819",
        "\u2839",
        "\u2838",
        "\u283c",
        "\u2834",
        "\u2826",
        "\u2827",
        "\u2807",
        "\u280f"
    )
    frames[[as.integer(frame) %% length(frames) + 1L]]
}
# }}}

# Render a colored or plain status symbol glyph.
# term__state_symbol {{{
term__state_symbol <- function(
    status,
    motion = "none",
    frame = 0L,
    colour = TRUE
) {
    st <- as.character(state__coalesce(status, "pending"))[[1L]]
    sym <- if (st %in% c("running", "active")) {
        term__spinner(motion, frame)
    } else if (st %in% names(TERM_STATUS_GLYPHS)) {
        unname(TERM_STATUS_GLYPHS[[st]])
    } else {
        "\u2022"
    }
    if (!nzchar(sym)) {
        sym <- "\u2022"
    }
    if (!isTRUE(colour) || identical(st, "queued")) {
        return(sym)
    }
    term__colorize(st, sym)
}
# }}}

# Vectorized progress bar shared across boxed CLI tables (`style = "bracket"`)
# and live dashboard views (`style = "line"`).
# term__progress_bar {{{
term__progress_bar <- function(
    done,
    total,
    width = 8L,
    style = c("bracket", "line")
) {
    style <- match.arg(style)
    width <- as.integer(width[[1L]])
    if (identical(style, "line")) {
        width <- max(4L, width)
    }
    done <- suppressWarnings(as.numeric(done))
    total <- suppressWarnings(as.numeric(total))
    n <- max(length(done), length(total))
    if (!n) {
        return(character())
    }
    done <- rep_len(done, n)
    total <- rep_len(total, n)
    empty_val <- if (identical(style, "bracket")) {
        "-"
    } else {
        cli::style_dim(strrep("\u2500", width))
    }
    out <- rep(empty_val, n)
    ok <- !is.na(done) & !is.na(total) & total > 0
    if (!any(ok)) {
        return(out)
    }
    ratio <- pmax(0, pmin(1, done[ok] / total[ok]))
    if (identical(style, "bracket")) {
        filled <- pmin(width, pmax(0L, as.integer(round(ratio * width))))
        out[ok] <- sprintf(
            "[%s%s] %3.0f%%",
            strrep("#", filled),
            strrep("-", width - filled),
            ratio * 100
        )
    } else {
        filled <- pmin(width, pmax(0L, as.integer(floor(ratio * width))))
        out[ok] <- paste0(
            cli::col_cyan(strrep("\u2501", filled)),
            cli::style_dim(strrep("\u2500", width - filled))
        )
    }
    out
}
# }}}

# Render a responsive determinate bar with count and percentage suffix.
# term__determinate {{{
term__determinate <- function(current, total, width) {
    if (is.na(current) || is.na(total) || total <= 0) {
        return(NULL)
    }
    bw <- if (width >= 100L) {
        22L
    } else if (width >= 72L) {
        14L
    } else {
        8L
    }
    pct <- as.integer(round(max(0, min(1, current / total)) * 100))
    sprintf(
        "%s  %d/%d \u00b7 %d%%",
        term__progress_bar(current, total, width = bw, style = "line"),
        as.integer(current),
        as.integer(total),
        pct
    )
}
# }}}

# }}}

# Panel boxes & ESGF receipt primitives {{{

# Render a top, middle, or bottom Unicode box rule with an optional label.
# term__panel_rule {{{
term__panel_rule <- function(
    label = NULL,
    width,
    kind = c("top", "middle", "bottom")
) {
    kind <- match.arg(kind)
    width <- term__width(width)
    g <- switch(
        kind,
        top = c("\u256d", "\u256e"),
        middle = c("\u251c", "\u2524"),
        bottom = c("\u2570", "\u256f")
    )
    inner <- max(1L, width - 2L)
    if (is.null(label) || !length(label) || !nzchar(cli::ansi_strip(label))) {
        return(cli::style_dim(paste0(
            g[[1L]],
            strrep("\u2500", inner),
            g[[2L]]
        )))
    }
    label <- term__fit(label, max(1L, inner - 3L))
    used <- cli::ansi_nchar(label, type = "width") + 3L
    paste0(
        cli::style_dim(paste0(g[[1L]], "\u2500 ")),
        label,
        cli::style_dim(paste0(
            " ",
            strrep("\u2500", max(0L, inner - used)),
            g[[2L]]
        ))
    )
}
# }}}

# Pad and frame one content line inside a Unicode panel border.
# term__panel_line {{{
term__panel_line <- function(value, width) {
    inner <- max(1L, term__width(width) - 4L)
    val <- cli::ansi_align(
        term__fit(value, inner),
        inner,
        align = "left"
    )
    paste0(cli::style_dim("\u2502 "), val, cli::style_dim(" \u2502"))
}
# }}}

# Assemble a multi-section bordered panel box or plain flat stack on narrow TTYs.
# term__panel_box {{{
term__panel_box <- function(
    header,
    sections,
    width,
    panel = TRUE,
    wrap_header = FALSE
) {
    if (!isTRUE(panel)) {
        hd <- if (isTRUE(wrap_header)) {
            term__wrap_lines(header, width)
        } else {
            term__fit(header, width)
        }
        return(c(
            hd,
            unlist(lapply(sections, `[[`, "lines"), use.names = FALSE)
        ))
    }
    parts <- list(term__panel_rule(header, width, "top"))
    for (sec in sections) {
        if (isTRUE(sec$omit_if_empty) && !length(sec$lines)) {
            next
        }
        if (!is.null(sec$title)) {
            parts[[length(parts) + 1L]] <- term__panel_rule(
                cli::style_bold(sec$title),
                width,
                "middle"
            )
        }
        parts[[length(parts) + 1L]] <- vapply(
            sec$lines,
            term__panel_line,
            character(1L),
            width = width
        )
    }
    parts[[length(parts) + 1L]] <- term__panel_rule(
        width = width,
        kind = "bottom"
    )
    unlist(parts, use.names = FALSE)
}
# }}}

# Render the shared double-line heading used by established ESGF object
# receipts. Keeping the rule style here prevents high-level Shift facades from
# drifting away from EsgQuery and EsgResult output.
# esg__print_header {{{
esg__print_header <- function(title) {
    checkmate::assert_string(title, min.chars = 1L)
    div <- cli::cli_div(theme = list(rule = list("line-type" = "double")))
    cli::cli_rule(title)
    cli::cli_end(div)
    invisible(NULL)
}
# }}}

# Render named scalar facts as the bullet summary established by EsgResult.
# Empty facts are removed so incomplete objects do not display fake values.
# esg__print_facts {{{
esg__print_facts <- function(x) {
    if (is.null(x) || !length(x)) {
        return(invisible(NULL))
    }
    checkmate::assert_list(x, names = "named")
    keep <- vapply(
        x,
        function(v) length(state__chr_nonempty(v)) > 0L,
        logical(1L)
    )
    for (name in names(x)[keep]) {
        value <- paste(as.character(x[[name]]), collapse = " \u00b7 ")
        cli::cli_bullets(c("*" = "{name}: {value}"))
    }
    invisible(NULL)
}
# }}}

# Render query parameters through QueryParam's canonical display formatter so
# EsgQuery and ShiftRequest never diverge on names, ordering, or negation.
# esg__print_parameters {{{
esg__print_parameters <- function(
    params,
    title = "Query parameters",
    display = query_param__display
) {
    checkmate::assert_string(title, min.chars = 1L)
    cli::cli_rule(title)
    rendered <- display(params)
    if (!length(rendered)) {
        cli::cli_alert_info("No query constraints.")
        return(invisible(NULL))
    }
    cli::cli_bullets(stats::setNames(rendered, rep("*", length(rendered))))
    invisible(NULL)
}
# }}}

# Compose the high-level Shift request receipt with the canonical QueryParam
# renderer. Callers decide whether an index node is pinned or auto-selected.
# esg__print_query {{{
esg__print_query <- function(index_node, params, title = "ESGF query") {
    esg__print_header(title)
    esg__print_facts(list("Index node" = index_node))
    esg__print_parameters(params)
    invisible(NULL)
}
# }}}

# }}}

# Unified table sizing, truncation, alignment, cell formatting & rendering {{{

# Compute maximum visible display width across a vector, substituting a fallback
# glyph for missing or empty elements.
# term__display_max {{{
term__display_max <- function(x, empty = "\u2014") {
    x <- as.character(x)
    x[is.na(x) | !nzchar(x)] <- empty
    max(cli::ansi_nchar(x, type = "width"))
}
# }}}

# Compute bounded column width from header and cell values.
# term__col_width {{{
term__col_width <- function(header, values, lo = 0L, hi = Inf) {
    min(hi, max(lo, term__display_max(c(header, values))))
}
# }}}

# Compute display width for every column of a data frame given header and types.
# term__column_widths {{{
term__column_widths <- function(body, header, types = NULL) {
    vapply(
        seq_along(body),
        function(i) {
            term__display_max(c(
                header[[i]],
                if (!is.null(types)) types[[i]],
                as.character(body[[i]])
            ))
        },
        integer(1L)
    )
}
# }}}

# Truncate ANSI-styled strings to a maximum display width with configurable
# ellipsis.
# term__truncate {{{
term__truncate <- function(x, width, ellipsis = "...", min_width = 4L) {
    x <- as.character(x)
    width <- as.integer(width[[1L]])
    if (is.na(width) || width < min_width) {
        return(x)
    }
    over <- !is.na(x) & cli::ansi_nchar(x, type = "width") > width
    if (any(over)) {
        x[over] <- if (is.null(ellipsis)) {
            cli::ansi_strtrim(x[over], width)
        } else {
            cli::ansi_strtrim(x[over], width, ellipsis = ellipsis)
        }
    }
    x
}
# }}}

# Format and align one cell value using data.table::fifelse().
# term__cell {{{
term__cell <- function(x, width, align = "left", na = "\u2014") {
    x <- data.table::fifelse(is.na(x), na, as.character(x))
    cli::ansi_align(term__fit(x, width), width, align = align)
}
# }}}

# Align a row of cells against column widths and alignments.
# term__align_cells {{{
term__align_cells <- function(
    values,
    widths,
    align = "left",
    fit = FALSE,
    na = "\u2014"
) {
    align <- rep_len(align, length(widths))
    if (isTRUE(fit)) {
        mapply(
            term__cell,
            values,
            widths,
            align,
            MoreArgs = list(na = na),
            USE.NAMES = FALSE
        )
    } else {
        mapply(
            cli::ansi_align,
            as.character(values),
            widths,
            align,
            USE.NAMES = FALSE
        )
    }
}
# }}}

# Format one borderless two-space-indented dashboard table row constrained to
# viewport width.
# term__table_row {{{
term__table_row <- function(values, sizes, width, align = "left") {
    cells <- term__align_cells(values, sizes, align = align, fit = TRUE)
    term__fit(paste0("  ", paste(cells, collapse = "  ")), width)
}
# }}}

TERM_CLASS_ABBR <- c(
    list = "<list>",
    integer = "<int>",
    numeric = "<num>",
    double = "<num>",
    character = "<char>",
    Date = "<Date>",
    complex = "<cplx>",
    factor = "<fctr>",
    POSIXct = "<POSc>",
    POSIXlt = "<POSt>",
    logical = "<lgcl>",
    IDate = "<IDat>",
    integer64 = "<i64>",
    raw = "<raw>",
    expression = "<expr>",
    ordered = "<ord>"
)

# Map data frame column classes to compact type tags using data.table::fifelse().
# term__table_types {{{
term__table_types <- function(x) {
    if (!length(x)) {
        return(character())
    }
    classes <- vapply(
        x,
        function(col) class(col)[[1L]],
        character(1L),
        USE.NAMES = FALSE
    )
    data.table::fifelse(
        classes %in% names(TERM_CLASS_ABBR),
        unname(TERM_CLASS_ABBR[classes]),
        paste0("<", classes, ">")
    )
}
# }}}

TERM_TABLE_BORDERS <- list(
    single = list(
        top = c(left = "\u250c", mid = "\u252c", right = "\u2510"),
        mid = c(left = "\u251c", mid = "\u253c", right = "\u2524"),
        bottom = c(left = "\u2514", mid = "\u2534", right = "\u2518"),
        horizontal = "\u2500",
        vertical = "\u2502",
        margin = 1L
    ),
    ascii = list(
        top = c(left = "+", mid = "+", right = "+"),
        mid = c(left = "+", mid = "+", right = "+"),
        bottom = c(left = "+", mid = "+", right = "+"),
        horizontal = "-",
        vertical = "|",
        margin = 1L
    ),
    none = list(
        top = c(left = "", mid = "", right = ""),
        mid = c(left = "", mid = "", right = ""),
        bottom = c(left = "", mid = "", right = ""),
        horizontal = "",
        vertical = "  ",
        margin = 0L
    )
)

# Determine whether UTF-8 glyphs should be used for box borders and table icons.
# term__is_utf8 {{{
term__is_utf8 <- function(terminal = NULL) {
    if (!is.null(terminal) && is.function(terminal$is_utf8)) {
        isTRUE(terminal$is_utf8())
    } else {
        isTRUE(cli::is_utf8_output())
    }
}
# }}}

# Select box border glyphs, falling back from Unicode single-line to ASCII when
# UTF-8 output is unavailable.
# term__table_border {{{
term__table_border <- function(border = "single", terminal = NULL) {
    border <- match.arg(border, names(TERM_TABLE_BORDERS))
    if (identical(border, "single") && !term__is_utf8(terminal)) {
        border <- "ascii"
    }
    TERM_TABLE_BORDERS[[border]]
}
# }}}

# Default per-column maximum display width heuristic for boxed tables.
# term__column_max_width {{{
term__column_max_width <- function(name) {
    name <- tolower(name)
    if (grepl("url|path|^epw$|^receipt$|detail|message|error|hint", name)) {
        64L
    } else if (grepl("(^|_)id$|_id$|key", name)) {
        28L
    } else if (grepl("filename|label|title", name)) {
        40L
    } else {
        24L
    }
}
# }}}

# Infer left/center/right alignments from column types and naming conventions.
# term__table_alignments {{{
term__table_alignments <- function(x, terminal = NULL) {
    num_pat <- paste0(
        "bytes|size|count|attempt|priority|latency|rate|total|done|",
        "missing|queued|error|cancelled|skipped"
    )
    utf8 <- term__is_utf8(terminal)
    vapply(
        names(x),
        function(nm) {
            if (
                utf8 &&
                    (is.logical(x[[nm]]) ||
                        grepl("^qa$", nm, ignore.case = TRUE))
            ) {
                "center"
            } else if (
                is.numeric(x[[nm]]) ||
                    (!is.logical(x[[nm]]) &&
                        grepl(num_pat, nm, ignore.case = TRUE))
            ) {
                "right"
            } else {
                "left"
            }
        },
        character(1L)
    )
}
# }}}

# Infer row-level highlight tokens from status/change columns in a table.
# term__table_row_styles {{{
term__table_row_styles <- function(x) {
    if (!nrow(x)) {
        return(character())
    }
    col <- intersect(c("status", "change_type", "check_status"), names(x))
    if (!length(col)) {
        return(rep("none", nrow(x)))
    }
    vapply(
        as.character(x[[col[[1L]]]]),
        function(st) {
            tok <- term__status_token(st)
            if (tok %in% c("failed", "partial")) tok else "none"
        },
        character(1L),
        USE.NAMES = FALSE
    )
}
# }}}

# Render boxed table lines (header, optional type row, rules, and styled body).
# term__table_lines {{{
term__table_lines <- function(
    body,
    header,
    types = NULL,
    widths = term__column_widths(body, header, types),
    chars = term__table_border("single"),
    align = rep("left", ncol(body)),
    row_style = rep("none", nrow(body))
) {
    if (!ncol(body)) {
        return(character())
    }
    rule <- function(pos) {
        p <- chars[[pos]]
        cells <- strrep(chars$horizontal, widths + chars$margin * 2L)
        paste0(p[["left"]], paste(cells, collapse = p[["mid"]]), p[["right"]])
    }
    pad <- strrep(" ", chars$margin)
    row_str <- function(vals, al) {
        cells <- term__align_cells(vals, widths, align = al, fit = FALSE)
        paste0(
            chars$vertical,
            paste0(pad, cells, pad, collapse = chars$vertical),
            chars$vertical
        )
    }
    left_al <- rep("left", length(widths))
    lines <- c(rule("top"), row_str(cli::style_bold(header), left_al))
    if (!is.null(types)) {
        lines <- c(lines, row_str(cli::col_grey(types), left_al))
    }
    lines <- c(lines, rule("mid"))
    body_lines <- vapply(
        seq_len(nrow(body)),
        function(i) {
            vals <- vapply(body, `[[`, character(1L), i)
            term__colorize(row_style[[i]], row_str(vals, align))
        },
        character(1L)
    )
    c(lines, body_lines, rule("bottom"))
}
# }}}

# Format numeric byte counts into human-readable SI/binary size labels.
# term__format_bytes {{{
term__format_bytes <- function(x, binary = FALSE, na = "-") {
    if (is.null(x) || !length(x)) {
        return(na)
    }
    bytes <- suppressWarnings(as.numeric(x))
    out <- rep(na, length(bytes))
    ok <- !is.na(bytes) & is.finite(bytes)
    if (!any(ok)) {
        return(out)
    }
    units <- if (isTRUE(binary)) {
        c("B", "KiB", "MiB", "GiB", "TiB")
    } else {
        c("B", "KB", "MB", "GB", "TB", "PB")
    }
    for (i in which(ok)) {
        v <- bytes[[i]]
        u <- 1L
        if (!isTRUE(binary) || v > 0) {
            while (abs(v) >= 1024 && u < length(units)) {
                v <- v / 1024
                u <- u + 1L
            }
        }
        out[[i]] <- sprintf(
            if (u == 1L) "%.0f %s" else "%.1f %s",
            v,
            units[[u]]
        )
    }
    out
}
# }}}

# Format POSIXt/Date timestamps consistently in UTC with dash fallback.
# term__format_time {{{
term__format_time <- function(x) {
    out <- as.character(x)
    ok <- !is.na(x)
    if (inherits(x, c("POSIXct", "POSIXlt"))) {
        out[ok] <- format(as.POSIXct(x[ok], tz = "UTC"), "%Y-%m-%d %H:%M:%S %Z")
    }
    out[!ok | !nzchar(out)] <- "-"
    out
}
# }}}

# Format scalar or vector values into display cell strings with dash fallback.
# term__format_cell {{{
term__format_cell <- function(x) {
    if (is.null(x) || !length(x)) {
        return("-")
    }
    if (inherits(x, c("POSIXct", "POSIXlt", "Date"))) {
        return(term__format_time(x))
    }
    if (is.list(x) && !is.data.frame(x)) {
        return(vapply(
            x,
            function(v) paste(term__format_cell(v), collapse = ","),
            character(1L)
        ))
    }
    if (is.logical(x)) {
        return(data.table::fcase(
            is.na(x) ,
            "-"      ,
            x        ,
            "yes"    ,
            default = "no"
        ))
    }
    out <- as.character(x)
    out[is.na(out) | !nzchar(out)] <- "-"
    out
}
# }}}

# Colorize formatted boolean cells, rendering compact UTF-8 check/cross glyphs
# when supported and falling back to ASCII yes/no otherwise. Polarity is
# inverted for risk/warning columns.
# term__color_boolean {{{
term__color_boolean <- function(x, name, terminal = NULL) {
    bad <- grepl(
        "incomplete|retryable|would_block|dry_run",
        name,
        ignore.case = TRUE
    )
    utf8 <- term__is_utf8(terminal)
    vapply(
        tolower(as.character(x)),
        function(item) {
            if (item %in% c("yes", "true", "1")) {
                tok <- if (bad) "partial" else "completed"
                lbl <- if (utf8) "\u2714" else item
            } else if (item %in% c("no", "false", "0")) {
                tok <- if (bad) "completed" else "failed"
                lbl <- if (utf8) "\u2716" else item
            } else {
                tok <- "muted"
                lbl <- item
            }
            term__colorize(tok, lbl)
        },
        character(1L),
        USE.NAMES = FALSE
    )
}
# }}}

# Format QA status cells (`pass`, `warn`, `fail`, `-`) using compact UTF-8
# glyphs when supported and colored text fallback otherwise.
# term__format_qa {{{
term__format_qa <- function(x, terminal = NULL) {
    utf8 <- term__is_utf8(terminal)
    vapply(
        term__format_cell(x),
        function(v) {
            key <- tolower(v)
            if (identical(key, "pass")) {
                term__colorize("completed", if (utf8) "\u2714" else v)
            } else if (key %in% c("warn", "warning")) {
                term__colorize("partial", if (utf8) "!" else v)
            } else if (key %in% c("fail", "failed")) {
                term__colorize("failed", if (utf8) "\u2716" else v)
            } else if (identical(key, "-")) {
                term__colorize("muted", "-")
            } else {
                term__colorize(term__status_token(v), v)
            }
        },
        character(1L),
        USE.NAMES = FALSE
    )
}
# }}}

# Format a named column's values with semantic status, boolean, QA, byte, and
# time styling.
# term__format_named_cell {{{
term__format_named_cell <- function(x, name, terminal = NULL) {
    if (grepl("^qa$", name, ignore.case = TRUE)) {
        return(term__format_qa(x, terminal = terminal))
    }
    if (
        grepl(
            "(^status$|change_type|check_status|event$|classification)",
            name,
            ignore.case = TRUE
        )
    ) {
        return(vapply(
            term__format_cell(x),
            function(v) term__colorize(term__status_token(v), v),
            character(1L),
            USE.NAMES = FALSE
        ))
    }
    if (
        is.logical(x) ||
            grepl(
                "(^|_)(ok|exists|tracked|cached|resume|run|execute|dry_run|incomplete|retryable|would_block)$",
                name,
                ignore.case = TRUE
            )
    ) {
        return(term__color_boolean(
            term__format_cell(x),
            name,
            terminal = terminal
        ))
    }
    if (grepl("bytes|size", name, ignore.case = TRUE)) {
        return(term__format_bytes(x, binary = FALSE, na = "-"))
    }
    if (
        grepl("(^|_)at$|time|date|until", name, ignore.case = TRUE) &&
            inherits(x, c("POSIXct", "POSIXlt", "Date"))
    ) {
        return(term__format_time(x))
    }
    term__format_cell(x)
}
# }}}

# Convert snake_case or kebab-case column names into Title Case headings.
# term__title {{{
term__title <- function(x) {
    acronyms <- c(qa = "QA", sha = "SHA")
    x <- gsub("[_-]", " ", as.character(x))
    vapply(
        strsplit(x, " ", fixed = TRUE),
        function(parts) {
            parts <- parts[nzchar(parts)]
            if (!length(parts)) {
                return("")
            }
            low <- tolower(parts)
            formatted <- data.table::fifelse(
                low %in% names(acronyms),
                unname(acronyms[low]),
                paste0(toupper(substring(parts, 1L, 1L)), substring(parts, 2L))
            )
            paste(formatted, collapse = " ")
        },
        character(1L)
    )
}
# }}}

# Test whether an object is a printable atomic scalar or NULL.
# term__is_scalar {{{
term__is_scalar <- function(x) {
    is.null(x) || (!is.data.frame(x) && !is.list(x) && length(x) <= 1L)
}
# }}}

# Compute remaining display width for one flexible column alongside `siblings`
# in a single-bordered `term__render_table()` layout, matching its `< 40L -> 80L`
# fallback and border-width arithmetic, clamped to `[min_width, max_width]`.
# term__flex_column_width {{{
term__flex_column_width <- function(
    siblings,
    width = NULL,
    min_width = 24L,
    max_width = 56L,
    terminal = NULL
) {
    eff_w <- if (
        is.null(width) && !is.null(terminal) && is.function(terminal$width)
    ) {
        term__width(terminal = terminal)
    } else {
        term__width(
            state__coalesce(width, getOption("width", 80L)),
            terminal = terminal
        )
    }
    if (eff_w < 40L) {
        eff_w <- 80L
    }
    chars <- term__table_border("single", terminal = terminal)
    sep_w <- cli::ansi_nchar(chars$vertical, type = "width")
    n_sib <- if (is.null(siblings)) 0L else ncol(siblings)
    n_cols <- n_sib + 1L
    border_w <- (2L * chars$margin + sep_w) * n_cols + sep_w
    sib_w <- if (n_sib > 0L) {
        sib_disp <- lapply(names(siblings), function(nm) {
            term__truncate(
                term__format_named_cell(
                    siblings[[nm]],
                    nm,
                    terminal = terminal
                ),
                term__column_max_width(nm)
            )
        })
        sum(term__column_widths(sib_disp, term__title(names(siblings))))
    } else {
        0L
    }
    avail <- as.integer(eff_w - border_w - sib_w)
    as.integer(min(max_width, max(min_width, avail)))
}
# }}}

# Render a width-adaptive boxed terminal table with optional title, type row,
# synthesized transfer progress bar, row cap, and hidden-column notice.
# term__render_table {{{
term__render_table <- function(
    x,
    title = NULL,
    columns = NULL,
    max_rows = 20L,
    show_types = TRUE,
    more_hint = "use --json for full output.",
    hidden_hint = "Use --json for full output.",
    total_rows = NULL,
    width = NULL,
    terminal = NULL,
    column_max_widths = NULL
) {
    x <- if (is.null(x)) {
        data.frame()
    } else if (is.data.frame(x)) {
        as.data.frame(x)
    } else if (is.list(x) && all(vapply(x, term__is_scalar, logical(1L)))) {
        as.data.frame(x, stringsAsFactors = FALSE)
    } else {
        data.frame(
            value = term__format_cell(x),
            stringsAsFactors = FALSE
        )
    }
    if (is.null(total_rows)) {
        total_rows <- nrow(x)
    } else {
        checkmate::assert_count(total_rows)
        total_rows <- max(as.integer(total_rows), nrow(x))
    }
    if (
        all(c("bytes_done", "size") %in% names(x)) && !"progress" %in% names(x)
    ) {
        x$progress <- term__progress_bar(
            x$bytes_done,
            x$size,
            width = 8L,
            style = "bracket"
        )
        if (
            !is.null(columns) &&
                all(c("bytes_done", "size") %in% columns) &&
                !"progress" %in% columns
        ) {
            columns <- append(
                columns,
                "progress",
                after = match("size", columns)
            )
        }
    }
    if (!is.null(title) && nzchar(title)) {
        cli::cli_h2(title)
    }
    if (!nrow(x)) {
        cli::cli_alert_info("No rows.")
        return(invisible(NULL))
    }
    available <- names(x)
    picked <- if (is.null(columns)) available else intersect(columns, available)
    columns <- if (length(picked)) picked else available
    if (!length(columns)) {
        cli::cli_alert_info("No printable columns.")
        return(invisible(NULL))
    }
    shown <- x[seq_len(min(nrow(x), max_rows)), columns, drop = FALSE]
    display <- as.data.frame(
        stats::setNames(
            lapply(names(shown), function(name) {
                col_max_w <- if (
                    !is.null(column_max_widths) &&
                        name %in% names(column_max_widths)
                ) {
                    as.integer(column_max_widths[[name]])
                } else {
                    term__column_max_width(name)
                }
                term__truncate(
                    term__format_named_cell(
                        shown[[name]],
                        name,
                        terminal = terminal
                    ),
                    col_max_w
                )
            }),
            names(shown)
        ),
        stringsAsFactors = FALSE
    )

    chars <- term__table_border("single", terminal = terminal)
    header <- term__title(names(display))
    types <- if (isTRUE(show_types)) term__table_types(shown)
    widths <- term__column_widths(display, header, types)
    max_width <- term__width(
        state__coalesce(width, getOption("width", 80L)),
        terminal = terminal
    )
    if (max_width < 40L) {
        max_width <- 80L
    }
    sep_w <- cli::ansi_nchar(chars$vertical, type = "width")
    totals <- cumsum(widths) +
        (2L * chars$margin + sep_w) * seq_along(widths) +
        sep_w
    min_cols <- max(1L, min(2L, ncol(display)))
    keep <- ncol(display)
    while (keep > min_cols && totals[[keep]] > max_width) {
        keep <- keep - 1L
    }
    dropped <- if (keep < ncol(display)) {
        names(display)[seq.int(keep + 1L, ncol(display))]
    } else {
        character()
    }
    display <- display[seq_len(keep)]
    shown <- shown[seq_len(keep)]
    header <- header[seq_len(keep)]
    if (!is.null(types)) {
        types <- types[seq_len(keep)]
    }
    widths <- widths[seq_len(keep)]

    lines <- term__table_lines(
        display,
        header = header,
        types = types,
        widths = widths,
        chars = chars,
        align = term__table_alignments(shown, terminal = terminal),
        row_style = term__table_row_styles(shown)
    )
    cli::cli_verbatim(lines)
    extra <- total_rows - nrow(shown)
    if (extra > 0L) {
        # cli_bullets wraps long continuation hints to the active console
        # width, whereas cli_alert_info intentionally keeps one physical line.
        cli::cli_bullets(c("i" = "{extra} more rows; {more_hint}"))
    }
    if (length(dropped)) {
        message <- paste0(
            "Hidden columns for console width: ",
            paste(dropped, collapse = ", "),
            ". ",
            hidden_hint
        )
        cli::cli_bullets(stats::setNames(message, "i"))
    }
    invisible(NULL)
}
# }}}

# }}}

# vim: fdm=marker :
