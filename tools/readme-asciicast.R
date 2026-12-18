# Coalesce split PTY bursts and thin redundant identical-height in-place TUI
# redraws so V8 renders smooth, compact SVGs without running out of memory.
# readme__compact_cast {{{
readme__compact_cast <- function(
    cast,
    max_redraw_frames = 80L,
    target_duration = 28
) {
    out <- cast$output
    if (!nrow(out)) {
        return(cast)
    }
    # 1. Merge PTY writes arriving within 50 ms into atomic terminal bursts.
    n <- nrow(out)
    grp <- cumsum(c(
        TRUE,
        diff(out$time) > 0.05 | out$type[-1L] != out$type[-n]
    ))
    burst_time <- tapply(out$time, grp, `[`, 1L)
    burst_type <- tapply(out$type, grp, `[`, 1L)
    burst_data <- tapply(out$data, grp, paste0, collapse = "")
    b <- data.frame(
        time = as.numeric(burst_time),
        type = as.character(burst_type),
        data = as.character(burst_data),
        stringsAsFactors = FALSE
    )

    # 2. Identify self-contained in-place dashboard redraws (`\033[0m\033[<N>A\r`)
    #    with identical height; dropping intermediate frames of the same height
    #    preserves exact cursor geometry while eliminating redundant timer ticks.
    m <- regexec("^\033\\[0m\033\\[([0-9]+)A\r", b$data)
    hits <- regmatches(b$data, m)
    redraw_h <- vapply(
        hits,
        function(h) if (length(h) >= 2L) as.integer(h[[2L]]) else NA_integer_,
        integer(1L)
    )
    nb <- nrow(b)
    keep <- rep(TRUE, nb)
    redraw_idx <- which(!is.na(redraw_h))
    if (length(redraw_idx) > max_redraw_frames) {
        # Thin interior runs of identical-height redraws evenly while always
        # keeping run boundaries and all non-redraw output bursts.
        stride <- ceiling(length(redraw_idx) / max_redraw_frames)
        run_pos <- 0L
        for (i in seq_len(nb)) {
            if (is.na(redraw_h[[i]])) {
                run_pos <- 0L
                next
            }
            same_prev <- i > 1L && identical(redraw_h[[i]], redraw_h[[i - 1L]])
            same_next <- i < nb && identical(redraw_h[[i]], redraw_h[[i + 1L]])
            if (!same_prev || !same_next) {
                run_pos <- 0L
                next
            }
            run_pos <- run_pos + 1L
            if ((run_pos %% stride) != 0L) {
                keep[[i]] <- FALSE
            }
        }
    }
    b <- b[keep, , drop = FALSE]

    # 3. Retime gaps into a brisk, readable README loop (~target_duration s),
    #    preserving a longer pause on the final completed screen.
    dt <- c(0, diff(b$time))
    dt_capped <- pmin(dt, 4)
    total <- sum(dt_capped)
    if (total > target_duration) {
        scale <- (target_duration - 4) / max(1, total)
        dt_capped <- dt_capped * scale
    }
    if (nrow(b) >= 2L) {
        dt_capped[nrow(b)] <- max(dt_capped[nrow(b)], 4)
    }
    b$time <- cumsum(dt_capped)
    cast$output <- b
    cast$config$duration <- max(b$time)
    cast
}
# }}}

# Execute the displayed README example in a real terminal and retain its cast
# outside the repository. Only playback timing changes in the rendered SVGs.
# readme__terminal {{{
readme__terminal <- function(options) {
    options$engine <- "r"
    if (!isTRUE(options$eval)) {
        return(knitr::engine_output(options, options$code, ""))
    }
    root <- normalizePath(
        getOption("epwshiftr.readme_root", "."),
        winslash = "/"
    )
    cache <- file.path(tools::R_user_dir("epwshiftr", "cache"), "readme")
    inputs <- c(
        file.path(root, "DESCRIPTION"),
        file.path(root, "tools/readme-asciicast.R"),
        list.files(file.path(root, "R"), pattern = "[.]R$", full.names = TRUE),
        file.path(cache, c("Singapore.epw", "SanFrancisco.epw"))
    )
    key <- digest::digest(
        list(
            code = options$code,
            inputs = unname(tools::md5sum(inputs)),
            cache = cache
        ),
        algo = "sha256"
    )
    recording <- file.path(cache, "terminal", key)
    dir.create(recording, recursive = TRUE, showWarnings = FALSE)
    cast_path <- file.path(recording, "session.cast")
    result_path <- file.path(recording, "results.rds")

    if (!file.exists(result_path) || !file.exists(cast_path)) {
        if (!nzchar(Sys.which("asciinema"))) {
            stop(
                "Install asciinema to record a changed README example.",
                call. = FALSE
            )
        }
        code_path <- file.path(recording, "example.R")
        runner <- file.path(recording, "run.R")
        writeLines(options$code, code_path)
        # The child uses this R and its libraries; no shell startup or user
        # profile is needed. The displayed example is the only workflow call.
        literal <- function(x) paste(capture.output(dput(x)), collapse = "\n")
        use_installed <- nzchar(system.file(
            "Meta",
            "package.rds",
            package = "epwshiftr"
        ))
        load_line <- if (use_installed) {
            "library(epwshiftr)"
        } else {
            paste0(
                "pkgload::load_all(",
                literal(root),
                ", quiet = TRUE, export_all = FALSE)"
            )
        }
        writeLines(
            c(
                paste0(".libPaths(", literal(.libPaths()), ")"),
                load_line,
                paste0("cache_dir <- ", literal(cache)),
                "work_dir <- file.path(tempdir(), 'epwshiftr-readme')",
                "unlink(work_dir, recursive = TRUE)",
                "dir.create(work_dir, recursive = TRUE, showWarnings = FALSE)",
                "file.copy(file.path(cache_dir, c('Singapore.epw', 'SanFrancisco.epw')), work_dir, overwrite = TRUE)",
                "setwd(work_dir)",
                # Match an ordinary colour-capable terminal.
                "options(width = 110, cli.width = 110, cli.num_colors = 256, epwshiftr.ui_height = 30)",
                "stopifnot(isatty(stdout()), isatty(stderr()))",
                "cat('\\033[2J\\033[H')",
                paste0(
                    "expressions <- parse(",
                    literal(code_path),
                    ", keep.source = TRUE)"
                ),
                # Execute each original top-level expression with a brief reading
                # pause. Both command echo and output come from R's own source().
                "for (reference in attr(expressions, 'srcref')) {",
                "    source(textConnection(as.character(reference)), local = .GlobalEnv,",
                "        echo = TRUE, keep.source = TRUE, max.deparse.length = Inf)",
                "    Sys.sleep(8)",
                "}",
                "stopifnot(identical(shift_status(batch), 'completed'))",
                paste0(
                    "saveRDS(list(batch_id = shift_id(batch)), ",
                    literal(result_path),
                    ")"
                ),
                "Sys.sleep(8)",
                "unlink(file.path(cache_dir, c('future-epw-batch', 'store')), recursive = TRUE)",
                "invisible(file.copy('future-epw-batch', cache_dir, recursive = TRUE))",
                "invisible(file.copy('store', cache_dir, recursive = TRUE))"
            ),
            runner
        )
        command <- paste(
            shQuote(file.path(R.home("bin"), "Rscript")),
            "--vanilla",
            shQuote(runner)
        )
        rec_env <- c(
            "TERM=xterm-256color",
            "R_PROFILE_USER=",
            "R_ENVIRON_USER="
        )
        r_libs <- Sys.getenv("R_LIBS", unset = "")
        if (nzchar(r_libs)) {
            rec_env <- c(rec_env, paste0("R_LIBS=", r_libs))
        }
        status <- system2(
            "asciinema",
            c(
                "record",
                "--headless",
                "--return",
                "--quiet",
                "--output-format",
                "asciicast-v2",
                "--window-size",
                "110x34",
                "--overwrite",
                "--command",
                shQuote(command),
                shQuote(cast_path)
            ),
            env = rec_env
        )
        if (status != 0L || !file.exists(result_path)) {
            stop("README recording failed; inspect ", recording, call. = FALSE)
        }
    }

    # Keep every meaningful output event; coalesce PTY bursts and thin redundant
    # identical-height redraws so SVG rendering stays fast and lightweight while
    # the unmodified full recording remains in the locally cached cast.
    cast <- readme__compact_cast(asciicast::read_cast(cast_path))
    rel_files <- file.path(
        "man/figures/README",
        c("example.svg", "example-dark.svg")
    )
    files <- file.path(root, rel_files)
    dir.create(dirname(files[1L]), recursive = TRUE, showWarnings = FALSE)
    for (index in seq_along(files)) {
        asciicast::write_svg(
            cast,
            files[index],
            at = "all",
            rows = 34,
            cols = 110,
            theme = c("github-light", "github-dark")[index],
            window = TRUE,
            cursor = FALSE,
            omit_last_line = FALSE,
            show = FALSE
        )
    }
    # Leave a machine-readable pointer for local verification without adding
    # raw recordings, EPWs, or cache receipts to the published package.
    writeLines(recording, file.path(cache, "terminal", "latest"))
    picture <- paste0(
        '<picture>\n<source media="(prefers-color-scheme: dark)" srcset="',
        rel_files[2L],
        '">\n',
        '<img src="',
        rel_files[1L],
        '" width="100%" alt="Actual terminal recording of ',
        'two-city future EPW generation.">\n</picture>'
    )
    knitr::engine_output(options, options$code, "", knitr::asis_output(picture))
}
# }}}

# vim: fdm=marker :
