# Copy non-ignored repository files into an isolated staging directory when
# running inside a Git working tree so local excluded files are not bundled by
# R CMD build. Falls back to `root` when `root` is not inside a Git repository.
local_check__stage_source <- function(root, output) {
    git_bin <- Sys.which("git")
    if (!nzchar(git_bin)) {
        return(root)
    }

    inside <- processx::run(
        git_bin,
        c("-C", root, "rev-parse", "--is-inside-work-tree"),
        error_on_status = FALSE
    )
    if (
        !identical(inside$status, 0L) ||
            !identical(trimws(inside$stdout), "true")
    ) {
        return(root)
    }

    stage_dir <- file.path(output, "src")
    # Remove any pre-existing staged copy so deleted files cannot linger.
    if (
        file.exists(stage_dir) ||
            dir.exists(stage_dir) ||
            !is.na(Sys.readlink(stage_dir))
    ) {
        unlink(stage_dir, recursive = TRUE, force = TRUE)
    }

    list_file <- file.path(output, "git-files.bin")
    on.exit(unlink(list_file), add = TRUE)
    ls_res <- processx::run(
        git_bin,
        c(
            "-C",
            root,
            "ls-files",
            "--cached",
            "--others",
            "--exclude-standard",
            "-z"
        ),
        stdout = list_file,
        error_on_status = FALSE
    )
    if (!identical(ls_res$status, 0L)) {
        stop(
            "Failed to enumerate non-ignored files with git ls-files: ",
            ls_res$stderr,
            call. = FALSE
        )
    }

    buf <- readBin(list_file, what = "raw", n = file.info(list_file)$size)
    splits <- which(buf == as.raw(0L))
    if (!length(splits)) {
        stop("git ls-files returned no files to check.", call. = FALSE)
    }

    starts <- c(1L, splits[-length(splits)] + 1L)
    ends <- splits - 1L
    rel_paths <- vapply(
        seq_along(splits),
        function(i) {
            if (ends[[i]] >= starts[[i]]) {
                rawToChar(buf[starts[[i]]:ends[[i]]])
            } else {
                ""
            }
        },
        character(1L)
    )
    rel_paths <- rel_paths[nzchar(rel_paths)]

    # Exclude output directory if it lives inside an unignored path under root.
    root_prefix <- if (endsWith(root, "/")) root else paste0(root, "/")
    if (startsWith(output, root_prefix)) {
        rel_output <- substr(output, nchar(root_prefix) + 1L, nchar(output))
        rel_paths <- rel_paths[
            rel_paths != rel_output &
                !startsWith(rel_paths, paste0(rel_output, "/"))
        ]
    }

    dir.create(stage_dir, recursive = TRUE, showWarnings = FALSE)
    src_paths <- file.path(root, rel_paths)
    dst_paths <- file.path(stage_dir, rel_paths)

    link_targets <- Sys.readlink(src_paths)
    is_missing <- is.na(link_targets)
    is_symlink <- !is_missing & nzchar(link_targets)
    is_regular <- !is_missing & !is_symlink & !dir.exists(src_paths)

    active <- is_symlink | is_regular
    if (any(active)) {
        for (parent_dir in unique(dirname(dst_paths[active]))) {
            dir.create(parent_dir, recursive = TRUE, showWarnings = FALSE)
        }
    }

    if (any(is_regular)) {
        copied <- file.copy(
            src_paths[is_regular],
            dst_paths[is_regular],
            overwrite = TRUE,
            copy.mode = TRUE,
            copy.date = TRUE
        )
        if (!all(copied)) {
            stop(
                "Failed to stage files: ",
                paste(rel_paths[is_regular][!copied], collapse = ", "),
                call. = FALSE
            )
        }
    }

    if (any(is_symlink)) {
        for (idx in which(is_symlink)) {
            if (!file.symlink(link_targets[[idx]], dst_paths[[idx]])) {
                stop(
                    "Failed to stage symlink: ",
                    rel_paths[[idx]],
                    call. = FALSE
                )
            }
        }
    }

    normalizePath(stage_dir, mustWork = TRUE)
}

# Run the complete package check with the active R libraries and supervise it from
# a separate process: native socket waits cannot be interrupted by R time limits.
local_check__main <- function() {
    args <- commandArgs(trailingOnly = TRUE)
    cran_mode <- "--cran" %in% args
    args <- setdiff(args, "--cran")
    env_not_cran <- Sys.getenv("NOT_CRAN", unset = "")
    # Default to NOT_CRAN=true so local checks match Linux/macOS CI coverage.
    not_cran <- if (cran_mode) {
        "false"
    } else if (nzchar(env_not_cran)) {
        env_not_cran
    } else {
        "true"
    }
    timeout <- if (length(args)) as.numeric(args[[1L]]) else 1800
    stopifnot(length(timeout) == 1L, is.finite(timeout), timeout > 0)
    root <- normalizePath(".", mustWork = TRUE)
    stopifnot(file.exists(file.path(root, "DESCRIPTION")))
    output <- if (length(args) > 1L) {
        args[[2L]]
    } else {
        file.path(
            root,
            "reports",
            paste0("local-check-", format(Sys.time(), "%Y%m%d-%H%M%S"))
        )
    }
    dir.create(output, recursive = TRUE, showWarnings = FALSE)
    output <- normalizePath(output, mustWork = TRUE)
    libraries <- .libPaths()
    # Propagate the active libraries to R CMD check and mirai daemons;
    # setting .libPaths() only in this parent leaves child R sessions divergent.
    Sys.setenv(R_LIBS_USER = paste(libraries, collapse = .Platform$path.sep))
    required <- c(mirai = "2.7.3", nanonext = "1.10.3")
    for (package in names(required)) {
        if (
            !requireNamespace(package, quietly = TRUE) ||
                utils::packageVersion(package) <
                    package_version(required[[package]])
        ) {
            stop(
                "Install the required runtime in the active R library: ",
                package,
                " >= ",
                required[[package]],
                call. = FALSE
            )
        }
    }
    writeLines(
        c(
            paste0("NOT_CRAN=", not_cran),
            "",
            capture.output(sessionInfo()),
            "",
            libraries,
            capture.output(nanonext::nng_version())
        ),
        file.path(output, "runtime.txt")
    )
    check_path <- local_check__stage_source(root, output)
    message("Check artifacts: ", output)
    process <- callr::r_bg(
        function(check_path, output, libraries, not_cran) {
            .libPaths(libraries)
            Sys.setenv(
                R_LIBS_USER = paste(libraries, collapse = .Platform$path.sep),
                NOT_CRAN = not_cran
            )
            if (!nzchar(Sys.getenv("R_PROFILE_USER", unset = ""))) {
                Sys.setenv(R_PROFILE_USER = base::nullfile())
            }
            result <- rcmdcheck::rcmdcheck(
                check_path,
                args = "--no-manual",
                check_dir = file.path(output, "check"),
                error_on = "never"
            )
            saveRDS(result, file.path(output, "result.rds"))
            list(
                errors = result$errors,
                warnings = result$warnings,
                notes = result$notes
            )
        },
        args = list(check_path, output, libraries, not_cran),
        libpath = libraries,
        stdout = file.path(output, "stdout.log"),
        stderr = file.path(output, "stderr.log"),
        supervise = TRUE
    )
    on.exit(if (process$is_alive()) process$kill_tree(), add = TRUE)
    start <- proc.time()[["elapsed"]]
    while (process$is_alive()) {
        if (proc.time()[["elapsed"]] - start >= timeout) {
            # Sample only descendants owned by this check. Never kill unrelated
            # R sessions or retry the same stalled command without diagnosis.
            if (identical(Sys.info()[["sysname"]], "Darwin")) {
                children <- tryCatch(
                    ps::ps_children(
                        ps::ps_handle(process$get_pid()),
                        recursive = TRUE
                    ),
                    error = function(error) list()
                )
                for (child in children) {
                    try(
                        {
                            if (identical(ps::ps_name(child), "R")) {
                                pid <- ps::ps_pid(child)
                                processx::run(
                                    "sample",
                                    c(
                                        as.character(pid),
                                        "1",
                                        "-file",
                                        file.path(
                                            output,
                                            paste0("sample-", pid, ".txt")
                                        )
                                    ),
                                    timeout = 5000,
                                    error_on_status = FALSE
                                )
                            }
                        },
                        silent = TRUE
                    )
                }
            }
            process$kill_tree()
            stop(
                "Package check exceeded ",
                timeout,
                " seconds. Logs retained at ",
                output,
                "; this is an incomplete check, not a pass.",
                call. = FALSE
            )
        }
        process$poll_io(1000)
    }
    result <- process$get_result()
    print(result)
    if (
        length(result$errors) || length(result$warnings) || length(result$notes)
    ) {
        stop("Package check reported findings; inspect ", output, call. = FALSE)
    }
    invisible(result)
}

local_check__main()

# vim: fdm=marker :
