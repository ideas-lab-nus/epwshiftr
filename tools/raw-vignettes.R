# Manage locally rendered raw vignettes through one explicit check/render
# command without executing expensive vignette code in CI.

# Verify that relative raw-vignette paths are resolved from the package root.
# vignette__assert_package_root {{{
vignette__assert_package_root <- function() {
    if (!file.exists("DESCRIPTION")) {
        stop("Run this script from the package root.", call. = FALSE)
    }
    invisible(NULL)
}
# }}}

# Return the deterministic source-to-output inventory shared by rendering and
# the checksum-only CI freshness check.
# vignette__checksum_manifest {{{
vignette__checksum_manifest <- function() {
    source_paths <- sort(list.files(
        "vignettes-raw",
        pattern = "[.]Rmd$",
        recursive = TRUE,
        full.names = TRUE
    ))
    output_paths <- sub("^vignettes-raw/", "vignettes/", source_paths)

    if (!length(source_paths)) {
        stop("No raw vignettes were found.", call. = FALSE)
    }

    missing_outputs <- output_paths[!file.exists(output_paths)]
    if (length(missing_outputs)) {
        stop(
            "Precompiled vignette output is missing:\n",
            paste(missing_outputs, collapse = "\n"),
            call. = FALSE
        )
    }

    data.frame(
        source = source_paths,
        output = output_paths,
        source_md5 = unname(tools::md5sum(source_paths)),
        output_md5 = unname(tools::md5sum(output_paths)),
        stringsAsFactors = FALSE
    )
}
# }}}

# Resolve requested raw-vignette target names against discovered raw sources
# under `vignettes-raw/` so typos or missing inputs abort cleanly.
# vignette__resolve_targets {{{
vignette__resolve_targets <- function(sources, names = NULL) {
    if (is.null(names)) {
        return(sources)
    }
    if (!is.character(names) || !length(names) || anyNA(names)) {
        stop(
            "Target vignette names must be a non-empty character vector.",
            call. = FALSE
        )
    }
    norm_one <- function(x) {
        x <- sub("^vignettes-raw/", "", gsub("\\\\", "/", trimws(x)))
        x <- sub("[.]Rmd$", "", x)
        file.path("vignettes-raw", paste0(x, ".Rmd"))
    }
    targets <- unique(vapply(names, norm_one, character(1L)))
    unknown <- setdiff(targets, sources)
    if (length(unknown)) {
        stop(
            "Unknown raw vignette target(s):\n",
            paste0("- ", unknown, collapse = "\n"),
            call. = FALSE
        )
    }
    targets
}
# }}}

# Ensure partial rendering never certifies unselected articles unless every
# unselected source already has an existing checksum baseline in `path`.
# vignette__assert_partial_baselines {{{
vignette__assert_partial_baselines <- function(
    sources,
    targets,
    path = "vignettes-raw/precompiled-checksums.csv"
) {
    unselected <- setdiff(sources, targets)
    if (!length(unselected)) {
        return(invisible(NULL))
    }
    if (!file.exists(path)) {
        stop(
            "Partial render requires an existing checksum manifest; run a full render first.",
            call. = FALSE
        )
    }
    recorded <- utils::read.csv(
        path,
        colClasses = "character",
        check.names = FALSE,
        stringsAsFactors = FALSE
    )
    if (!all(c("source", "source_md5", "output_md5") %in% names(recorded))) {
        stop(
            "Checksum manifest is missing required columns (`source`, `source_md5`, `output_md5`); run a full render first.",
            call. = FALSE
        )
    }
    pos <- match(unselected, recorded$source)
    missing <- is.na(pos)
    if (!all(missing)) {
        idx <- pos[!missing]
        src_md5 <- recorded$source_md5[idx]
        out_md5 <- recorded$output_md5[idx]
        missing[!missing] <- is.na(src_md5) |
            !nzchar(src_md5) |
            is.na(out_md5) |
            !nzchar(out_md5)
    }
    if (any(missing)) {
        stop(
            "Partial render cannot certify unselected vignette(s) without an existing checksum baseline (run a full render first):\n",
            paste0("- ", unselected[missing], collapse = "\n"),
            call. = FALSE
        )
    }
    invisible(recorded)
}
# }}}

# Write checksums only after local rendering and output validation succeed.
# When rendering a subset of targets, preserve existing checksums for unselected
# articles so unrendered edits cannot be certified silently.
# vignette__write_checksum_manifest {{{
vignette__write_checksum_manifest <- function(
    path = "vignettes-raw/precompiled-checksums.csv",
    targets = NULL
) {
    manifest <- vignette__checksum_manifest()
    if (!is.null(targets)) {
        recorded <- vignette__assert_partial_baselines(
            manifest$source,
            targets,
            path = path
        )
        keep_idx <- !manifest$source %in% targets
        if (any(keep_idx) && !is.null(recorded)) {
            pos <- match(manifest$source[keep_idx], recorded$source)
            manifest$source_md5[keep_idx] <- recorded$source_md5[pos]
            manifest$output_md5[keep_idx] <- recorded$output_md5[pos]
        }
    }
    utils::write.csv(
        manifest,
        path,
        row.names = FALSE,
        quote = TRUE,
        na = ""
    )
    invisible(manifest)
}
# }}}

# Compare committed raw sources and generated outputs with the last successful
# local-render manifest without executing any vignette code.
# vignette__check_checksum_manifest {{{
vignette__check_checksum_manifest <- function(
    path = "vignettes-raw/precompiled-checksums.csv"
) {
    if (!file.exists(path)) {
        stop(
            "Raw-vignette checksum manifest is missing: ",
            path,
            "\nRun locally: Rscript tools/raw-vignettes.R render",
            call. = FALSE
        )
    }

    expected_columns <- c("source", "output", "source_md5", "output_md5")
    recorded <- utils::read.csv(
        path,
        colClasses = "character",
        check.names = FALSE,
        stringsAsFactors = FALSE
    )

    if (!identical(names(recorded), expected_columns)) {
        stop(
            "Raw-vignette checksum manifest has an invalid schema.",
            call. = FALSE
        )
    }

    if (
        anyNA(recorded) ||
            any(!nzchar(as.matrix(recorded))) ||
            anyDuplicated(recorded$source) ||
            anyDuplicated(recorded$output)
    ) {
        stop(
            "Raw-vignette checksum manifest contains missing or duplicate entries.",
            call. = FALSE
        )
    }

    current <- vignette__checksum_manifest()
    recorded <- recorded[order(recorded$source), , drop = FALSE]

    inventory_changed <- !identical(recorded$source, current$source) ||
        !identical(recorded$output, current$output)
    details <- character()

    if (inventory_changed) {
        added_sources <- setdiff(current$source, recorded$source)
        removed_sources <- setdiff(recorded$source, current$source)
        details <- c(
            "vignette inventory or source-to-output mapping changed",
            paste0("raw source added: ", added_sources),
            paste0("raw source removed: ", removed_sources)
        )
    } else {
        source_changed <- recorded$source_md5 != current$source_md5
        output_changed <- recorded$output_md5 != current$output_md5

        if (any(source_changed)) {
            details <- c(
                details,
                paste0("raw source changed: ", current$source[source_changed])
            )
        }
        if (any(output_changed)) {
            details <- c(
                details,
                paste0(
                    "precompiled output changed: ",
                    current$output[output_changed]
                )
            )
        }
    }

    if (length(details)) {
        stop(
            "Precompiled vignettes are not fresh:\n",
            paste0("- ", details, collapse = "\n"),
            "\nRun locally: Rscript tools/raw-vignettes.R render",
            call. = FALSE
        )
    }

    invisible(current)
}
# }}}

# Check committed source/output checksums and static output invariants through
# the lightweight CI path.
# vignette__check {{{
vignette__check <- function() {
    vignette__assert_package_root()
    manifest <- vignette__check_checksum_manifest()
    vignette__assert_output_hygiene(manifest$output)
    message("Precompiled raw vignettes are fresh.")
    invisible(NULL)
}
# }}}

# Require the packages used only by the expensive local rendering path.
# vignette__require_render_dependencies {{{
vignette__require_render_dependencies <- function() {
    if (!requireNamespace("rawvignette", quietly = TRUE)) {
        stop(
            "Install rawvignette before rendering raw vignettes:\n",
            "  pak::pak(\"matthewkling/rawvignette\")",
            call. = FALSE
        )
    }
    invisible(NULL)
}
# }}}

# Normalize generated articles so committed output is stable across local
# rendering environments.
# vignette__trim_trailing_whitespace {{{
vignette__trim_trailing_whitespace <- function(path) {
    lines <- readLines(path, warn = FALSE)
    trimmed <- sub("[ \t]+$", "", lines)
    if (!identical(lines, trimmed)) {
        writeLines(trimmed, path, useBytes = TRUE)
    }
    invisible(path)
}
# }}}

# Find embedded rendering failures before a new checksum manifest is trusted.
# vignette__render_errors {{{
vignette__render_errors <- function(article_paths) {
    errors <- lapply(article_paths, function(path) {
        lines <- readLines(path, warn = FALSE)
        index <- grep("^#> Error", lines)
        if (!length(index)) {
            return(NULL)
        }
        data.frame(
            file = path,
            line = index,
            text = lines[index],
            stringsAsFactors = FALSE
        )
    })
    errors <- errors[lengths(errors) > 0L]
    if (!length(errors)) {
        return(NULL)
    }
    do.call(rbind, errors)
}
# }}}

# Install the current package source into an isolated temporary library so both
# in-process knitr evaluation and spawned mirai worker processes load the
# up-to-date package metadata.
# vignette__install_temp {{{
vignette__install_temp <- function(root = ".") {
    lib_dir <- tempfile("raw-vignettes-lib-")
    dir.create(lib_dir, recursive = TRUE, showWarnings = FALSE)
    lib_dir <- normalizePath(lib_dir, winslash = "/", mustWork = TRUE)
    status <- system2(
        file.path(R.home("bin"), "R"),
        c(
            "CMD",
            "INSTALL",
            "--no-multiarch",
            "--no-docs",
            "--no-help",
            "--no-byte-compile",
            "--no-demo",
            "--no-staged-install",
            "--no-test-load",
            "-l",
            shQuote(lib_dir),
            shQuote(normalizePath(root, winslash = "/", mustWork = TRUE))
        )
    )
    if (!identical(as.integer(status), 0L)) {
        unlink(lib_dir, recursive = TRUE, force = TRUE)
        stop(
            "Failed to install epwshiftr into temporary library.",
            call. = FALSE
        )
    }
    lib_dir
}
# }}}

# Find personal/home directory leaks in rendered vignette outputs.
# vignette__path_leaks {{{
vignette__path_leaks <- function(article_paths) {
    pattern <- "(/Users/[^/[:space:]\"'<>]+/|/home/[^/[:space:]\"'<>]+/|[A-Za-z]:[/\\\\]Users[/\\\\][^/\\\\[:space:]\"'<>]+[/\\\\])"
    leaks <- lapply(article_paths, function(path) {
        lines <- readLines(path, warn = FALSE)
        index <- grep(pattern, lines, perl = TRUE)
        if (!length(index)) {
            return(NULL)
        }
        data.frame(
            file = path,
            line = index,
            text = trimws(lines[index]),
            stringsAsFactors = FALSE
        )
    })
    leaks <- leaks[lengths(leaks) > 0L]
    if (!length(leaks)) {
        return(NULL)
    }
    do.call(rbind, leaks)
}
# }}}

# Verify every relative `../reference/figures/...` image asset referenced by
# precompiled articles exists under `man/figures/...` for pkgdown builds.
# vignette__missing_figures {{{
vignette__missing_figures <- function(article_paths) {
    pattern <- "\\.\\./reference/figures/([^\"'<>()[:space:]]+)"
    missing <- lapply(article_paths, function(path) {
        lines <- readLines(path, warn = FALSE)
        rows <- list()
        for (i in seq_along(lines)) {
            m <- gregexpr(pattern, lines[[i]], perl = TRUE)[[1L]]
            if (length(m) == 1L && identical(m[[1L]], -1L)) {
                next
            }
            hits <- regmatches(lines[[i]], list(m))[[1L]]
            rels <- sub("^\\.\\./reference/figures/", "", hits)
            for (rel in unique(rels)) {
                target <- file.path("man", "figures", rel)
                if (!file.exists(target)) {
                    rows[[length(rows) + 1L]] <- data.frame(
                        file = path,
                        line = i,
                        target = target,
                        stringsAsFactors = FALSE
                    )
                }
            }
        }
        if (!length(rows)) {
            return(NULL)
        }
        do.call(rbind, rows)
    })
    missing <- missing[lengths(missing) > 0L]
    if (!length(missing)) {
        return(NULL)
    }
    do.call(rbind, missing)
}
# }}}

# Run lightweight static hygiene checks shared by `check` and `render`.
# vignette__assert_output_hygiene {{{
vignette__assert_output_hygiene <- function(article_paths) {
    leaks <- vignette__path_leaks(article_paths)
    if (!is.null(leaks) && nrow(leaks)) {
        details <- sprintf(
            "%s:%d: %s",
            leaks$file,
            leaks$line,
            leaks$text
        )
        stop(
            "Precompiled vignette output contains personal path leak(s):\n",
            paste(details, collapse = "\n"),
            call. = FALSE
        )
    }

    missing_figs <- vignette__missing_figures(article_paths)
    if (!is.null(missing_figs) && nrow(missing_figs)) {
        details <- sprintf(
            "%s:%d: missing figure asset %s",
            missing_figs$file,
            missing_figs$line,
            missing_figs$target
        )
        stop(
            "Precompiled vignette references missing pkgdown figure(s):\n",
            paste(details, collapse = "\n"),
            call. = FALSE
        )
    }

    invisible(NULL)
}
# }}}

# Render raw vignettes locally, validate generated output, and record the exact
# committed source/output checksums consumed later by CI.
# vignette__render {{{
vignette__render <- function(names = NULL, cold_cache = FALSE) {
    vignette__assert_package_root()
    vignette__require_render_dependencies()

    all_sources <- sort(list.files(
        "vignettes-raw",
        pattern = "[.]Rmd$",
        recursive = TRUE,
        full.names = TRUE
    ))
    target_sources <- vignette__resolve_targets(all_sources, names = names)
    if (!is.null(names)) {
        vignette__assert_partial_baselines(all_sources, target_sources)
    }
    expected_outputs <- sub("^vignettes-raw/", "vignettes/", target_sources)

    lib_dir <- vignette__install_temp(".")
    cache_dir <- NULL
    old_cache_dir <- Sys.getenv("R_USER_CACHE_DIR", unset = NA_character_)
    if (isTRUE(cold_cache)) {
        cache_dir <- tempfile("raw-vignettes-cache-")
        dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
        cache_dir <- normalizePath(cache_dir, winslash = "/", mustWork = TRUE)
        Sys.setenv(R_USER_CACHE_DIR = cache_dir)
    }
    old_libs <- .libPaths()
    old_r_libs <- Sys.getenv("R_LIBS", unset = NA_character_)
    old_r_libs_user <- Sys.getenv("R_LIBS_USER", unset = NA_character_)
    old_render_flag <- Sys.getenv("EPWSHIFTR_RAW_RENDER", unset = NA_character_)
    libs <- unique(c(lib_dir, old_libs))
    .libPaths(libs)
    lib_env <- paste(libs, collapse = .Platform$path.sep)
    Sys.setenv(
        R_LIBS = lib_env,
        R_LIBS_USER = lib_env,
        EPWSHIFTR_RAW_RENDER = "true"
    )
    on.exit(
        {
            .libPaths(old_libs)
            if (is.na(old_r_libs)) {
                Sys.unsetenv("R_LIBS")
            } else {
                Sys.setenv(R_LIBS = old_r_libs)
            }
            if (is.na(old_r_libs_user)) {
                Sys.unsetenv("R_LIBS_USER")
            } else {
                Sys.setenv(R_LIBS_USER = old_r_libs_user)
            }
            if (is.na(old_render_flag)) {
                Sys.unsetenv("EPWSHIFTR_RAW_RENDER")
            } else {
                Sys.setenv(EPWSHIFTR_RAW_RENDER = old_render_flag)
            }
            if (isTRUE(cold_cache)) {
                if (is.na(old_cache_dir)) {
                    Sys.unsetenv("R_USER_CACHE_DIR")
                } else {
                    Sys.setenv(R_USER_CACHE_DIR = old_cache_dir)
                }
                if (!is.null(cache_dir)) {
                    unlink(
                        cache_dir,
                        recursive = TRUE,
                        force = TRUE,
                        expand = FALSE
                    )
                }
            }
            unlink(lib_dir, recursive = TRUE, force = TRUE, expand = FALSE)
        },
        add = TRUE
    )

    render_names <- if (is.null(names)) {
        NULL
    } else {
        sub("[.]Rmd$", "", sub("^vignettes-raw/", "", target_sources))
    }
    outputs <- rawvignette::precompile_raw_vignettes(names = render_names)

    article_paths <- gsub("\\\\", "/", outputs[grepl("[.]Rmd$", outputs)])
    missing_outputs <- setdiff(expected_outputs, article_paths)
    if (length(missing_outputs) || any(!file.exists(expected_outputs))) {
        stop(
            "Requested vignette render did not produce expected output(s):\n",
            paste0(
                "- ",
                expected_outputs[
                    !file.exists(expected_outputs) |
                        expected_outputs %in% missing_outputs
                ],
                collapse = "\n"
            ),
            call. = FALSE
        )
    }
    invisible(lapply(article_paths, vignette__trim_trailing_whitespace))

    freshness <- rawvignette::check_raw_vignettes()
    if (is.data.frame(freshness) && any(freshness$status != "fresh")) {
        stale <- freshness$name[freshness$status != "fresh"]
        stop(
            "Raw vignette output is stale: ",
            paste(stale, collapse = ", "),
            call. = FALSE
        )
    }

    render_errors <- vignette__render_errors(article_paths)
    if (!is.null(render_errors) && nrow(render_errors)) {
        details <- sprintf(
            "%s:%d: %s",
            render_errors$file,
            render_errors$line,
            render_errors$text
        )
        stop(
            "Rendered raw vignette output contains errors:\n",
            paste(details, collapse = "\n"),
            call. = FALSE
        )
    }

    vignette__assert_output_hygiene(article_paths)

    vignette__write_checksum_manifest(
        targets = if (is.null(names)) NULL else target_sources
    )
    vignette__check_checksum_manifest()
    message("Rendered raw vignettes and updated their checksum manifest.")
    invisible(NULL)
}
# }}}

# Dispatch the single repository tool to an explicit lightweight check or
# expensive local render operation.
# vignette__main {{{
vignette__main <- function(args = commandArgs(trailingOnly = TRUE)) {
    usage <- "Usage: Rscript tools/raw-vignettes.R <check|render> [--cold-cache] [vignette ...]"
    choices <- c("check", "render")
    if (!length(args) || !args[[1L]] %in% choices) {
        stop(usage, call. = FALSE)
    }
    cmd <- args[[1L]]
    if (identical(cmd, "check") && length(args) != 1L) {
        stop(usage, call. = FALSE)
    }
    rest <- if (length(args) > 1L) args[-1L] else character()
    cold_cache <- "--cold-cache" %in% rest
    rest <- setdiff(rest, "--cold-cache")
    bad_flags <- rest[startsWith(rest, "-")]
    if (length(bad_flags)) {
        stop(
            sprintf(
                "Unknown option(s): %s\n%s",
                paste(bad_flags, collapse = ", "),
                usage
            ),
            call. = FALSE
        )
    }
    targets <- if (length(rest)) rest else NULL

    switch(
        cmd,
        check = vignette__check(),
        render = vignette__render(names = targets, cold_cache = cold_cache)
    )
}
# }}}

# Run the command dispatcher only when this file is invoked as a script, which
# also keeps its helpers reusable for focused local maintenance.
if (sys.nframe() == 0L) {
    vignette__main()
}

# vim: fdm=marker :
