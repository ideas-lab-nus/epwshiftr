# EsgDataset
ESG_GRID_METHOD_CHOICES <- c("nearest", "idw", "bilinear", "mean")
DATASET_WORKER_HANDLE_OPTION <- "epwshiftr._worker_nc_handles"
DATASET_WORKER_HANDLE_CACHE_LIMIT <- 32L
# DatasetAsyncTask
# dataset__async_condition {{{
dataset__async_condition <- function(class, message) {
    structure(
        list(message = message, call = NULL),
        class = c(class, "error", "condition")
    )
}
# }}}

# Describe infrastructure failures separately from errors raised by the
# NetCDF operation itself, so callers may safely fall back to synchronous I/O.
# dataset__async_unavailable {{{
dataset__async_unavailable <- function(operation, condition) {
    dataset__async_condition(
        "epwshiftr_async_unavailable",
        sprintf(
            "Could not start the worker used to %s: %s",
            operation,
            conditionMessage(condition)
        )
    )
}
# }}}

# dataset__async_error {{{
dataset__async_error <- function(operation, result, timeout_ms = NULL) {
    if (inherits(result, "miraiError")) {
        return(dataset__async_condition(
            "epwshiftr_async_failure",
            sprintf(
                "Failed to %s: %s",
                operation,
                mirai_runtime__error_message(result)
            )
        ))
    }

    code <- mirai_runtime__error_code(result)
    if (is.null(code)) {
        return(NULL)
    }

    if (identical(code, 5L)) {
        suffix <- if (is.null(timeout_ms)) {
            ""
        } else {
            sprintf(" after %d ms", timeout_ms)
        }
        return(dataset__async_condition(
            "epwshiftr_async_timeout",
            sprintf(
                "Failed to %s: async operation timed out%s.",
                operation,
                suffix
            )
        ))
    }

    if (identical(code, 20L)) {
        return(dataset__async_condition(
            "epwshiftr_async_cancelled",
            sprintf(
                "Failed to %s: async operation was cancelled (best-effort).",
                operation
            )
        ))
    }

    dataset__async_condition(
        "epwshiftr_async_failure",
        sprintf(
            "Failed to %s: async operation failed with mirai error code %s.",
            operation,
            code
        )
    )
}
# }}}

# DatasetAsyncTask {{{
DatasetAsyncTask <- R6::R6Class(
    "DatasetAsyncTask",
    lock_class = TRUE,
    public = list(
        operation = NULL,
        status = "pending",
        timeout_ms = NULL,
        mirai_obj = NULL,
        compute_profile = NULL,
        worker_process = NULL,
        runtime_pool = NULL,
        owns_pool = TRUE,
        started_at = NULL,
        completed_at = NULL,
        result = NULL,
        error = NULL,
        cancellation_requested = FALSE,
        backend_released = FALSE,

        # initialize {{{
        initialize = function(
            operation,
            mirai_obj,
            compute_profile,
            timeout_ms = NULL,
            worker_process = NULL,
            runtime_pool = NULL,
            owns_pool = TRUE
        ) {
            checkmate::assert_flag(owns_pool)
            self$worker_process <- worker_process
            self$runtime_pool <- runtime_pool
            self$owns_pool <- owns_pool
            self$operation <- operation
            self$mirai_obj <- mirai_obj
            self$compute_profile <- compute_profile
            self$timeout_ms <- timeout_ms
            self$status <- "running"
            self$started_at <- Sys.time()
        },
        # }}}

        # release_backend {{{
        release_backend = function() {
            if (!isTRUE(self$backend_released)) {
                if (isTRUE(self$owns_pool)) {
                    force <- self$status %in% c("cancelled", "timed_out")
                    if (!is.null(self$runtime_pool)) {
                        mirai_runtime__close_pool(
                            self$runtime_pool,
                            force = force,
                            quiet = TRUE
                        )
                    } else if (!is.null(self$compute_profile)) {
                        mirai_runtime__retire_workers(
                            if (is.null(self$worker_process)) {
                                list()
                            } else {
                                list(self$worker_process)
                            },
                            self$compute_profile,
                            force = force,
                            quiet = TRUE
                        )
                    }
                }
                self$backend_released <- TRUE
            }
            invisible(self)
        },
        # }}}

        # mark_terminal {{{
        mark_terminal = function(status, result = NULL, error = NULL) {
            self$status <- status
            self$result <- result
            self$error <- error
            self$completed_at <- Sys.time()
            invisible(self)
        },
        # }}}

        # Poll a one-shot worker so workflow reporters can keep a synchronous
        # caller visibly alive and respond to cooperative cancellation while
        # RNetCDF performs the blocking read in another process.
        # collect {{{
        collect = function(
            progress_callback = NULL,
            poll_interval = 0.25
        ) {
            if (identical(self$status, "completed")) {
                return(self$result)
            }

            if (
                identical(self$status, "cancelled") ||
                    identical(self$status, "failed") ||
                    identical(self$status, "timed_out")
            ) {
                stop(self$error)
            }

            if (
                !is.null(progress_callback) && !is.function(progress_callback)
            ) {
                stop("`progress_callback` must be a function or NULL.")
            }
            checkmate::assert_number(poll_interval, lower = 0.05, finite = TRUE)

            # Cancel unresolved tasks or release resolved-but-uncollected pools
            # on interrupts or reporter errors so a foreground unwind cannot
            # leave an owned worker or compute profile behind.
            collected <- FALSE
            on.exit(
                {
                    if (!isTRUE(collected) && !isTRUE(self$backend_released)) {
                        if (
                            !is.null(self$mirai_obj) &&
                                isTRUE(mirai::unresolved(self$mirai_obj))
                        ) {
                            try(self$cancel(), silent = TRUE)
                        } else {
                            try(self$release_backend(), silent = TRUE)
                        }
                    }
                },
                add = TRUE
            )
            while (isTRUE(mirai::unresolved(self$mirai_obj))) {
                if (!is.null(progress_callback)) {
                    progress_callback(list(
                        operation = self$operation,
                        state = "waiting",
                        elapsed_seconds = as.numeric(difftime(
                            Sys.time(),
                            self$started_at,
                            units = "secs"
                        ))
                    ))
                }
                Sys.sleep(poll_interval)
            }

            result <- mirai::collect_mirai(self$mirai_obj)
            collected <- TRUE
            error <- dataset__async_error(
                self$operation,
                result,
                self$timeout_ms
            )
            if (!is.null(error)) {
                status <- if (inherits(error, "epwshiftr_async_timeout")) {
                    "timed_out"
                } else if (inherits(error, "epwshiftr_async_cancelled")) {
                    "cancelled"
                } else {
                    "failed"
                }
                self$mark_terminal(status, error = error)
                self$release_backend()
                stop(error)
            }

            self$mark_terminal("completed", result = result)
            self$release_backend()
            result
        },
        # }}}

        # cancel {{{
        cancel = function() {
            self$cancellation_requested <- TRUE

            if (is.null(self$mirai_obj)) {
                self$mark_terminal(
                    "cancelled",
                    error = dataset__async_condition(
                        "epwshiftr_async_cancelled",
                        sprintf(
                            "Failed to %s: async operation was cancelled (best-effort).",
                            self$operation
                        )
                    )
                )
                self$release_backend()
                return(FALSE)
            }

            if (!mirai::unresolved(self$mirai_obj)) {
                result <- self$mirai_obj$data
                error <- dataset__async_error(
                    self$operation,
                    result,
                    self$timeout_ms
                )
                if (is.null(error)) {
                    self$mark_terminal("completed", result = result)
                } else {
                    status <- if (inherits(error, "epwshiftr_async_timeout")) {
                        "timed_out"
                    } else if (inherits(error, "epwshiftr_async_cancelled")) {
                        "cancelled"
                    } else {
                        "failed"
                    }
                    self$mark_terminal(status, error = error)
                }
                self$release_backend()
                return(FALSE)
            }

            requested <- isTRUE(mirai::stop_mirai(self$mirai_obj))
            self$mark_terminal(
                "cancelled",
                error = dataset__async_condition(
                    "epwshiftr_async_cancelled",
                    sprintf(
                        "Failed to %s: async operation was cancelled (best-effort).",
                        self$operation
                    )
                )
            )
            self$release_backend()
            requested
        }
        # }}}
    )
)
# }}}
# Build the narrow callback reader that bridges one open EsgDataset file handle
# to the pure CF time/bounds semantics in R/cf-dataset-time.R.
# dataset__cf_time_reader {{{
dataset__cf_time_reader <- function(dataset, index = 1L) {
    cf_dataset_time__reader(
        att_get = function(variable, attribute) {
            dataset$att_get(variable, attribute, index)
        },
        att_names = function(variable) {
            dataset__var_att_names(dataset, variable, index)
        },
        var_inq = function(variable) {
            dataset$var_inq(variable, index)
        },
        dim_inq = function(dim) {
            dataset$dim_inq(dim, index)
        },
        var_get = function(
            variable,
            start = NULL,
            count = NULL,
            collapse = FALSE
        ) {
            dataset$var_get(
                variable,
                start = start,
                count = count,
                index = index,
                collapse = collapse
            )
        },
        var_dim_meta = function(variable) {
            dataset__var_dim_meta(dataset, variable, index)
        }
    )
}
# }}}

# Read an optional CF attribute on a dataset file while propagating I/O or
# representation failures for declared attributes.
# dataset__optional_attribute {{{
dataset__optional_attribute <- function(dataset, variable, attribute, index) {
    cf_dataset_time__optional_attribute(
        dataset__cf_time_reader(dataset, index),
        variable,
        attribute
    )
}
# }}}

# Classify and cache a file's CF time axis kind ("ordinary" or "climatology").
# dataset__time_kind {{{
dataset__time_kind <- function(dataset, index) {
    private <- dataset__private(dataset)
    key <- sprintf("time_kind_%d", index)
    cached <- private$metadata_cache[[key]]
    if (!is.null(cached)) {
        return(cached)
    }
    kind <- cf_dataset_time__time_kind(dataset__cf_time_reader(dataset, index))
    private$metadata_cache[[key]] <- kind
    kind
}
# }}}

# Delegate CF time cell_methods clause extraction to R/cf-dataset-time.R.
# dataset__time_method_clauses {{{
dataset__time_method_clauses <- function(method) {
    cf_dataset_time__method_clauses(method)
}
# }}}

# Delegate CF temporal cell_methods statistics parsing to R/cf-dataset-time.R.
# dataset__parse_time_statistics {{{
dataset__parse_time_statistics <- function(
    method,
    kind = "ordinary",
    has_bounds = FALSE
) {
    cf_dataset_time__parse_statistics(
        method,
        kind = kind,
        has_bounds = has_bounds
    )
}
# }}}

# Read, validate, and cache variable-specific temporal cell_methods statistics.
# dataset__time_statistics {{{
dataset__time_statistics <- function(dataset, index, variable, axis) {
    private <- dataset__private(dataset)
    key <- sprintf("time_statistics_%d_%s", index, variable)
    cached <- private$metadata_cache[[key]]
    if (!is.null(cached)) {
        return(cached$value)
    }
    value <- cf_dataset_time__statistics(
        dataset__cf_time_reader(dataset, index),
        variable,
        kind = if (identical(axis$kind, "climatology")) {
            "climatology"
        } else {
            "ordinary"
        }
    )
    private$metadata_cache[[key]] <- list(value = value)
    value
}
# }}}

# Delegate climatology endpoint interpretation to R/cf-dataset-time.R.
# dataset__climatology_interpretation {{{
dataset__climatology_interpretation <- function(bounds, statistics) {
    cf_dataset_time__climatology_interpretation(bounds, statistics)
}
# }}}

# Reject climatological axes in ordinary weather series operations.
# dataset__require_ordinary_time {{{
dataset__require_ordinary_time <- function(axis) {
    cf_dataset_time__require_ordinary(axis)
}
# }}}

# Decorate a reader-owned clock table with climatological metadata.
# dataset__climatology_clock {{{
dataset__climatology_clock <- function(
    clock,
    statistics,
    bounds,
    positions,
    variable = NULL
) {
    cf_dataset_time__climatology_clock(
        clock,
        statistics,
        bounds,
        positions,
        variable = variable
    )
}
# }}}

# Normalize CF boundary calendar synonyms for attribute comparison.
# dataset__boundary_calendar {{{
dataset__boundary_calendar <- function(calendar) {
    cf_dataset_time__boundary_calendar(calendar)
}
# }}}

# Read and validate CF time or climatology bounds for full or selected indices.
# dataset__time_bounds {{{
dataset__time_bounds <- function(
    dataset,
    index,
    units,
    calendar,
    time_length,
    indices = NULL
) {
    kind <- dataset__time_kind(dataset, index)
    cf_dataset_time__bounds(
        reader = dataset__cf_time_reader(dataset, index),
        units = units,
        calendar = calendar,
        time_length = time_length,
        indices = indices,
        kind = kind
    )
}
# }}}

# Read a 1D native coordinate in bounded contiguous chunks.
# dataset__coordinate_values {{{
dataset__coordinate_values <- function(dataset, variable, index = 1L) {
    cf_dataset_time__coordinate_values(
        dataset__cf_time_reader(dataset, index),
        variable
    )
}
# }}}

# Cache the complete native time coordinates independently of interval bounds.
# dataset__time_axis {{{
dataset__time_axis <- function(dataset, index = 1L) {
    private <- dataset__private(dataset)
    private$check_open()
    private$check_index(index)
    full <- private$metadata_cache[[sprintf("time_axis_%d", index)]]
    if (!is.null(full)) {
        return(full)
    }
    key <- sprintf("time_coordinates_%d", index)
    cached <- private$metadata_cache[[key]]
    if (!is.null(cached)) {
        return(cached)
    }
    kind <- dataset__time_kind(dataset, index)
    result <- cf_dataset_time__axis(
        dataset__cf_time_reader(dataset, index),
        kind = kind
    )
    private$metadata_cache[[key]] <- result
    result
}
# }}}

# Validate zero-width ordinary CF time bounds against variable cell_methods.
# dataset__validate_time_intervals {{{
dataset__validate_time_intervals <- function(
    dataset,
    index,
    variable,
    native,
    name,
    coordinate
) {
    cf_dataset_time__validate_intervals(
        dataset__cf_time_reader(dataset, index),
        variable,
        native,
        name,
        coordinate
    )
}
# }}}

# Resolve parsed start/end bounds for selected native time indices with per-file
# cache reuse inside an open EsgDataset.
# dataset__selected_bounds {{{
dataset__selected_bounds <- function(
    dataset,
    index,
    axis,
    indices,
    variable = NULL
) {
    if (!length(indices)) {
        return(NULL)
    }
    private <- dataset__private(dataset)
    key <- sprintf("time_bounds_%d", index)
    cached <- private$metadata_cache[[key]]
    full <- if (identical(axis$kind, "climatology")) {
        axis$climatology
    } else {
        axis$bounds
    }
    position <- match(indices, cached$indices)
    kind <- if (is.null(full) && (is.null(cached) || anyNA(position))) {
        dataset__time_kind(dataset, index)
    } else {
        axis$kind
    }
    cf_dataset_time__selected_bounds(
        reader = dataset__cf_time_reader(dataset, index),
        axis = axis,
        indices = indices,
        variable = variable,
        cached = cached,
        on_cache = function(entry) {
            private$metadata_cache[[key]] <- entry
        },
        validate_statistics = if (!is.null(variable)) {
            function() {
                dataset__time_statistics(dataset, index, variable, axis)
            }
        },
        kind = kind
    )
}
# }}}

#' Remote NetCDF Dataset Access via OPeNDAP
#'
#' @description
#'
#' `EsgDataset` provides a unified interface for accessing NetCDF data
#' remotely via OPeNDAP protocol. It wraps RNetCDF functions and provides
#' convenient methods for subsetting, slicing, and reading data without
#' downloading entire files.
#'
#' The class supports three levels of interfaces:
#'
#' - **Basic layer**: Direct wrappers around RNetCDF functions
#' - **Middle layer**: Convenient methods for subsetting by time/space
#' - **High layer**: Data manipulation and format conversion
#'
#' It also supports aggregating multiple files into a single logical dataset,
#' automatically handling time dimension concatenation.
#'
#' @author Hongyuan Jia
#' @name EsgDataset
#' @keywords internal
# EsgDataset {{{
EsgDataset <- R6::R6Class(
    "EsgDataset",
    lock_class = TRUE,
    public = list(
        # initialize
        #' @description
        #' Create a new EsgDataset object
        #'
        #' @param urls A character vector of OPeNDAP URLs. Can be a single URL
        #'        or multiple URLs for a multi-file dataset.
        #' @return An `EsgDataset` object.
        #'
        #' @examples
        #' \dontrun{
        #' # Single file
        #' ds <- EsgDataset$new("https://example.com/data.nc")
        #'
        #' # Multiple files
        #' ds <- EsgDataset$new(c("url1.nc", "url2.nc"))
        #' }
        # initialize {{{
        initialize = function(urls) {
            checkmate::assert_character(urls, any.missing = FALSE, min.len = 1L)

            private$urls <- urls
            private$metadata_cache <- list()
            private$opened <- FALSE
            private$nc_handles <- vector("list", length(urls))
            private$context <- list()

            self
        },
        # }}}
        # open
        #' @description
        #' Open OPeNDAP connection(s)
        #'
        #' @param async If `TRUE`, first validates opening in a one-shot worker,
        #'        then re-opens caller-owned handles before returning so the
        #'        dataset remains opened after `open()` returns. The caller still
        #'        receives the final `EsgDataset` object itself rather than a
        #'        `Mirai`/`Future`-like handle. Default: `FALSE`.
        #' @param timeout Optional positive number of seconds for the async
        #'        worker pre-open phase. Only supported when `async = TRUE`.
        #'        It does not limit the final caller-owned reopen that makes the
        #'        returned dataset stay opened.
        #' @param progress Whether to show a progress bar while opening
        #'        NetCDF/OPeNDAP handles. By default the package option
        #'        `epwshiftr.ui.progress` is used, falling back to [base::interactive()].
        #'
        #' @return The `EsgDataset` object itself, invisibly.
        #'
        #' @examples
        #' \dontrun{
        #' ds$open()
        #' # Returns the opened dataset directly; no Mirai/Future to collect.
        #' ds$open(async = TRUE, timeout = 10)
        #' }
        # open {{{
        open = function(
            async = FALSE,
            timeout = NULL,
            progress = getOption("epwshiftr.ui.progress", interactive())
        ) {
            private$validate_async_request(async, timeout)
            checkmate::assert_flag(progress)

            if (private$opened) {
                warning("Dataset is already open.")
                return(invisible(self))
            }

            if (!isTRUE(async)) {
                private$open_handles(progress = progress)
                return(invisible(self))
            }

            task <- private$start_async_operation(
                operation = "open OPeNDAP connection",
                spec = list(kind = "open"),
                urls = private$urls,
                timeout = timeout
            )
            private$collect_async_task(task)

            # NOTE: Worker-owned handles cannot be transferred back to the
            # caller, so a successful async check must be followed by a local
            # handoff reopen to preserve the public `open()` post-condition.
            # The async timeout only applies to the worker check above; the
            # caller-owned reopen below intentionally runs outside that timeout.
            private$open_handles(progress = progress)

            invisible(self)
        },
        # }}}
        # close
        #' @description
        #' Close OPeNDAP connection(s)
        #'
        #' @return The `EsgDataset` object itself, invisibly.
        #'
        #' @examples
        #' \dontrun{
        #' ds$close()
        #' }
        # close {{{
        close = function() {
            cancelled <- private$cancel_async_task()
            dataset__close_owned_async_pool(
                self,
                force = isTRUE(cancelled) ||
                    private$async_state %in% c("cancelled", "timed_out")
            )
            private$close_handles()
            invisible(self)
        },
        # }}}
        # slice
        #' @description
        #' Select files from this dataset by file position.
        #'
        #' `$slice()` creates a new `EsgDataset` with a subset of the current
        #' dataset URLs. This is a file/URL-level operation; NetCDF variable,
        #' dimension, time, and spatial slicing is still performed by
        #' `$var_get()`, `$read_array()`, `$read_data_table()`, and
        #' `$read_region()`.
        #'
        #' @param i A positive or negative integer vector, or a logical vector
        #'        with one value per file.
        #' @param reopen Whether to open the returned dataset when the current
        #'        dataset is already open. If `FALSE` (default), slicing an
        #'        open dataset raises an error because RNetCDF handles cannot
        #'        be safely shared between dataset objects.
        #'
        #' @return A new `EsgDataset` object.
        # slice {{{
        slice = function(i, reopen = FALSE) {
            if (missing(i)) {
                cli::cli_abort("`i` must be supplied.")
            }
            checkmate::assert_flag(reopen)
            index <- private$normalize_slice_index(i)
            if (!length(index)) {
                cli::cli_abort("`i` must select at least one file.")
            }
            if (private$opened && !isTRUE(reopen)) {
                cli::cli_abort(
                    "Cannot slice an open dataset unless `reopen = TRUE`."
                )
            }

            out <- EsgDataset$new(private$urls[index])
            dataset__set_context(out, private$update_selection_context(index))
            if (private$opened) {
                out$open()
            }

            out
        },
        # }}}
        # reachable
        #' @description
        #' Check whether this dataset's current files or URLs are reachable.
        #'
        #' `$reachable()` checks the actual URLs or local paths stored in the
        #' dataset. It does not reuse reachability checks from an `EsgResult`;
        #' opened datasets, fallback downloads, and manually created datasets
        #' are always evaluated from their current `url` values.
        #'
        #' @param level Check level. `"data_node"` checks the root URL of each
        #'        remote data node; `"url"` checks the actual dataset URL.
        #'        Default: `"data_node"`.
        #' @param check Optional named list of check settings. Supported fields
        #'        are `timeout`, `concurrency`, `network_policy`,
        #'        `cache_seconds`, and `cache_failures_seconds`.
        #'
        #' @return A [data.table][data.table::data.table()] with columns
        #'        `file_index`, `source_index`, `data_node`, `service`, `url`,
        #'        `reachable`, `latency_ms`, `error`, `check_level`,
        #'        `check_url`, and `check_cached`.
        # reachable {{{
        reachable = function(level = c("data_node", "url"), check = NULL) {
            level <- match.arg(level)
            check <- query_result__reach_config(check)
            urls <- private$urls
            data_node <- query_result__url_host(urls)
            checks <- query_result__reach_targets(
                urls,
                data_node = data_node,
                level = level,
                timeout = check$timeout,
                network_policy = check$network_policy,
                check_concurrency = check$concurrency,
                cache_seconds = check$cache_seconds,
                cache_failures_seconds = check$cache_failures_seconds
            )
            selection <- private$get_selection_context()
            source_index <- rep(NA_integer_, length(urls))
            if (length(selection$source_indices) == length(urls)) {
                source_index <- selection$source_indices
            }

            data.table::data.table(
                file_index = seq_along(urls),
                source_index = source_index,
                data_node = data_node,
                service = data.table::fifelse(
                    query_result__url_local(urls),
                    "local",
                    NA_character_
                ),
                url = urls,
                reachable = checks$reachable,
                latency_ms = checks$latency_ms,
                error = checks$error,
                check_level = checks$check_level,
                check_url = checks$check_url,
                check_cached = checks$check_cached
            )
        },
        # }}}
        # file_inq
        #' @description
        #' Get file information
        #'
        #' @param index File index for multi-file datasets. Default: `1L`.
        #'
        #' @return A list with file information.
        #'
        #' @examples
        #' \dontrun{
        #' info <- ds$file_inq()
        #' }
        # file_inq {{{
        file_inq = function(index = 1L) {
            private$check_open()
            private$check_index(index)
            RNetCDF::file.inq.nc(private$nc_handles[[index]])
        },
        # }}}
        # var_inq
        #' @description
        #' Get variable information
        #'
        #' @param var Variable name or ID.
        #' @param index File index for multi-file datasets. Default: `1L`.
        #'
        #' @return A list with variable information.
        #'
        #' @examples
        #' \dontrun{
        #' var_info <- ds$var_inq("tas")
        #' }
        # var_inq {{{
        var_inq = function(var, index = 1L) {
            private$check_open()
            private$check_index(index)
            RNetCDF::var.inq.nc(private$nc_handles[[index]], var)
        },
        # }}}
        # dim_inq
        #' @description
        #' Get dimension information
        #'
        #' @param dim Dimension name or ID.
        #' @param index File index for multi-file datasets. Default: `1L`.
        #'
        #' @return A list with dimension information.
        #'
        #' @examples
        #' \dontrun{
        #' dim_info <- ds$dim_inq("time")
        #' }
        # dim_inq {{{
        dim_inq = function(dim, index = 1L) {
            private$check_open()
            private$check_index(index)
            RNetCDF::dim.inq.nc(private$nc_handles[[index]], dim)
        },
        # }}}
        # att_get
        #' @description
        #' Get attribute value
        #'
        #' @param var Variable name or ID, or "NC_GLOBAL" for global attributes.
        #' @param att Attribute name.
        #' @param index File index for multi-file datasets. Default: `1L`.
        #'
        #' @return The attribute value.
        #'
        #' @examples
        #' \dontrun{
        #' units <- ds$att_get("tas", "units")
        #' }
        # att_get {{{
        att_get = function(var, att, index = 1L) {
            private$check_open()
            private$check_index(index)
            RNetCDF::att.get.nc(private$nc_handles[[index]], var, att)
        },
        # }}}
        # var_get
        #' @description
        #' Read variable data
        #'
        #' @param var Variable name or ID.
        #' @param start Starting indices (1-based). If `NULL`, starts from beginning.
        #' @param count Number of values to read. If `NULL`, reads all.
        #' @param index File index for multi-file datasets. Default: `1L`.
        #' @param collapse Whether to collapse result. Default: `FALSE`.
        #' @param async If `TRUE`, perform the variable read in a one-shot
        #'        worker and return the final array directly once complete.
        #'        No `Mirai`/`Future` object is exposed. Default: `FALSE`.
        #' @param timeout Optional positive number of seconds for the async
        #'        worker phase. Only supported when `async = TRUE`.
        #'
        #' @return An array with variable data.
        #'
        #' @examples
        #' \dontrun{
        #' data <- ds$var_get("tas")
        #' data_subset <- ds$var_get("tas", start = c(1, 1, 1), count = c(10, 10, 1))
        #' # Returns the final array directly; no Mirai/Future handling required.
        #' data_async <- ds$var_get("tas", async = TRUE, timeout = 10)
        #' }
        # var_get {{{
        var_get = function(
            var,
            start = NULL,
            count = NULL,
            index = 1L,
            collapse = FALSE,
            async = FALSE,
            timeout = NULL
        ) {
            private$validate_async_request(async, timeout)
            private$check_open()
            private$check_index(index)

            if (isTRUE(async)) {
                return(private$async_var_get(
                    var = var,
                    start = start,
                    count = count,
                    index = index,
                    collapse = collapse,
                    timeout = timeout
                ))
            }

            if (is.null(start) && is.null(count)) {
                RNetCDF::var.get.nc(
                    private$nc_handles[[index]],
                    var,
                    collapse = collapse
                )
            } else {
                RNetCDF::var.get.nc(
                    private$nc_handles[[index]],
                    var,
                    start = start,
                    count = count,
                    collapse = collapse
                )
            }
        },
        # }}}
        # get_variables
        #' @description
        #' List all variables in the dataset
        #'
        #' @param index File index for multi-file datasets. Default: `1L`.
        #'
        #' @return A character vector of variable names.
        #'
        #' @examples
        #' \dontrun{
        #' vars <- ds$get_variables()
        #' }
        # get_variables {{{
        get_variables = function(index = 1L) {
            private$check_open()
            private$check_index(index)

            # Share declarations between readers on this open handle. Publish
            # only after the entire inquiry succeeds, so failures stay retryable.
            cache_key <- sprintf("variable_names_%d", index)
            cached <- private$metadata_cache[[cache_key]]
            if (!is.null(cached)) {
                return(cached)
            }

            info <- self$file_inq(index)
            declared <- private$inquiry_names(
                private$nc_handles[[index]],
                info$nvars,
                RNetCDF::var.inq.nc
            )
            private$metadata_cache[[cache_key]] <- declared
            declared
        },
        # }}}
        # get_dimensions
        #' @description
        #' List all dimensions in the dataset
        #'
        #' @param index File index for multi-file datasets. Default: `1L`.
        #'
        #' @return A character vector of dimension names.
        #'
        #' @examples
        #' \dontrun{
        #' dims <- ds$get_dimensions()
        #' }
        # get_dimensions {{{
        get_dimensions = function(index = 1L) {
            private$check_open()
            private$check_index(index)

            info <- self$file_inq(index)
            private$inquiry_names(
                private$nc_handles[[index]],
                info$ndims,
                RNetCDF::dim.inq.nc
            )
        },
        # }}}
        # get_time_axis
        #' @description
        #' Get time axis information
        #'
        #' @param index File index for multi-file datasets. Default: `1L`.
        #'
        #' @param variable Optional data-variable name whose ordered temporal
        #'        `cell_methods` should be parsed and validated. Default: `NULL`.
        #'
        #' @return A list containing time values, units, calendar, canonical CF
        #' coordinates, optional CF interval bounds, and axis length.
        #' `raw_values` retains the original numeric time coordinates;
        #' `bounds$raw_values` retains bounds in their declared dimension order.
        #' Reference time zones are normalized to UTC without changing raw units.
        #' `standard` and `gregorian` use the Julian/Gregorian reform; their
        #' native dates before 1582-10-15 differ from proleptic Gregorian POSIX
        #' labels. Julian and fixed-calendar POSIX values are surrogate timestamps;
        #' canonical CF fields remain authoritative for calendar dates.
        #' Units `month` and `year` are fixed UDUNITS durations, not calendar
        #' increments. Fractional seconds retain available numeric precision.
        #' `kind` distinguishes ordinary axes from `"climatology"`. The latter
        #' has a separate `climatology` descriptor with original boundary values,
        #' dimension order and native endpoints, while `bounds` remains `NULL`.
        #' `climatology$dimensions` records the RNetCDF array dimension names;
        #' `climatology$time_dimension` gives the native time position.
        #' Supplying `variable` returns its original `statistics$raw` cell methods
        #' and ordered `statistics$operations`; the climatology interpretation
        #' identifies annual or midnight wrapping and full-day daily intervals.
        #' These are source-computed statistical values over possibly disjoint
        #' subintervals, not observations spanning the enclosing endpoint range.
        #' No climatology is recalculated or expanded into ordinary samples.
        #' CMIP6 monthly extrema can instead use ordered `within days` and
        #' `over days` methods on ordinary interval bounds. Their statistics are
        #' retained without adding a climatology descriptor or inferring daily
        #' observations from the monthly summaries.
        #' Leap-second calendars and explicitly defined calendars are unsupported.
        #' Ordinary equal bounds are retained as native metadata. Weather reads accept
        #' them only for explicit `time: point` values at that same native time;
        #' interval-valued variables require positive native durations.
        #'
        #' @examples
        #' \dontrun{
        #' time_info <- ds$get_time_axis()
        #' }
        # get_time_axis {{{
        get_time_axis = function(index = 1L, variable = NULL) {
            private$check_open()
            private$check_index(index)

            cache_key <- sprintf("time_axis_%d", index)
            result <- private$metadata_cache[[cache_key]]
            if (is.null(result)) {
                result <- dataset__time_axis(self, index)
                boundary <- dataset__time_bounds(
                    self,
                    index,
                    result$units,
                    result$calendar,
                    result$length
                )
                if (identical(result$kind, "climatology")) {
                    result$climatology <- boundary
                } else {
                    result$bounds <- boundary
                }
                private$metadata_cache[[cache_key]] <- result
            }
            if (!is.null(variable)) {
                checkmate::assert_string(variable)
                result$statistics <- dataset__time_statistics(
                    self,
                    index,
                    variable,
                    result
                )
                if (identical(result$kind, "climatology")) {
                    result$climatology$interpretation <- dataset__climatology_interpretation(
                        result$climatology,
                        result$statistics
                    )
                }
            }
            result
        },
        # }}}
        # get_spatial_grid
        #' @description
        #' Get spatial grid information (latitude and longitude)
        #'
        #' @param index File index for multi-file datasets. Default: `1L`.
        #'
        #' @return A list containing latitude and longitude values.
        #'
        #' @examples
        #' \dontrun{
        #' grid <- ds$get_spatial_grid()
        #' }
        # get_spatial_grid {{{
        get_spatial_grid = function(index = 1L) {
            private$check_open()
            private$check_index(index)

            # Check if already cached
            cache_key <- sprintf("spatial_grid_%d", index)
            if (!is.null(private$metadata_cache[[cache_key]])) {
                return(private$metadata_cache[[cache_key]])
            }

            # A coordinate counts as absent only when the file does not declare
            # it. A declared coordinate that fails to read is a transport or
            # parsing failure: it propagates to the caller and is never cached,
            # otherwise one transient error would permanently mislabel the file
            # as lacking lat/lon.
            declared <- self$get_variables(index = index)
            read_coordinate <- function(name) {
                if (!name %in% declared) {
                    return(NULL)
                }
                self$var_get(name, index = index)
            }
            lat <- read_coordinate("lat")
            lon <- read_coordinate("lon")

            result <- list(
                lat = lat,
                lon = lon
            )

            # Cache the result
            private$metadata_cache[[cache_key]] <- result
            result
        },
        # }}}
        # read_array
        #' @description
        #' Read variable data as a list of arrays (one per file)
        #'
        #' @param variable Variable name.
        #' @param start Starting indices. If `NULL`, starts from beginning.
        #' @param count Number of values to read. If `NULL`, reads all.
        #' @param collapse Whether to collapse result. Default: `FALSE`.
        #' @param async If `TRUE`, read array values in a one-shot worker and
        #'        return the final list directly once complete. No
        #'        `Mirai`/`Future` object is exposed. Default: `FALSE`.
        #' @param timeout Optional positive number of seconds for the async
        #'        worker phase. Only supported when `async = TRUE`.
        #'
        #' @return A list of arrays with variable data. Each element
        #' corresponds to a file in the dataset.
        #'
        #' @examples
        #' \dontrun{
        #' data_list <- ds$read_array("tas")
        #' data <- data_list[[1]]
        #' # Returns the final list directly; no Mirai/Future handling required.
        #' data_list_async <- ds$read_array("tas", async = TRUE, timeout = 10)
        #' }
        # read_array {{{
        read_array = function(
            variable,
            start = NULL,
            count = NULL,
            collapse = FALSE,
            async = FALSE,
            timeout = NULL
        ) {
            private$validate_async_request(async, timeout)
            private$check_open()

            if (isTRUE(async)) {
                return(private$async_read_array(
                    variable = variable,
                    start = start,
                    count = count,
                    collapse = collapse,
                    timeout = timeout
                ))
            }

            lapply(seq_along(private$urls), function(i) {
                self$var_get(
                    variable,
                    start = start,
                    count = count,
                    index = i,
                    collapse = collapse
                )
            })
        },
        # }}}
        # read_data_table
        #' @description
        #' Read variable data as a list of data.table (one per file)
        #'
        #' @param variable Variable name.
        #' @param start Starting indices. If `NULL`, starts from beginning.
        #' @param count Number of values to read. If `NULL`, reads all.
        #' @param rbind If `TRUE`, return a single data.table by row-binding
        #' the per-file results with `data.table::rbindlist(..., idcol = "file_index")`.
        #' Default: `FALSE`.
        #' @param async If `TRUE`, offload the array read phase to a one-shot
        #'        worker and still return the final data.table result directly.
        #'        No `Mirai`/`Future` object is exposed. Default: `FALSE`.
        #' @param timeout Optional positive number of seconds for the async
        #'        worker phase. Only supported when `async = TRUE`.
        #'
        #' @return If `rbind = FALSE`, a list of data.table (one per file).
        #' If `rbind = TRUE`, a single data.table with an extra `file_index` column.
        #'
        #' @details Climatological variables retain `time_kind = "climatology"`,
        #' original `time_value` offsets and `climatology_bound_*` columns, native
        #' endpoints, ordered cell methods and cycle interpretation. No temporal
        #' averaging is performed by this reader. A source value name that
        #' conflicts with coordinate/statistical columns receives `_value`
        #' suffixes until unique, with a warning; source values are retained.
        #'
        #' @examples
        #' \dontrun{
        #' dt_list <- ds$read_data_table("tas")
        #' dt <- dt_list[[1]]
        #' dt_all <- ds$read_data_table("tas", rbind = TRUE)
        #' # Returns the final data.table directly; no Mirai/Future handling required.
        #' dt_async <- ds$read_data_table("tas", async = TRUE, timeout = 10)
        #' }
        # read_data_table {{{
        read_data_table = function(
            variable,
            start = NULL,
            count = NULL,
            rbind = FALSE,
            async = FALSE,
            timeout = NULL
        ) {
            checkmate::assert_flag(rbind)
            private$validate_async_request(async, timeout)
            private$check_open()

            # Validate variable-specific statistical meaning before weather I/O.
            for (index in seq_len(self$file_count)) {
                meta <- private$get_var_dim_meta(variable, index)
                if ("time" %in% meta$names) {
                    axis <- dataset__time_axis(self, index)
                    dataset__time_statistics(self, index, variable, axis)
                }
            }
            # Always keep dimensions for table output
            arr_list <- self$read_array(
                variable,
                start = start,
                count = count,
                collapse = FALSE,
                async = async,
                timeout = timeout
            )
            dt_list <- lapply(seq_along(arr_list), function(i) {
                private$array_to_data_table(
                    arr_list[[i]],
                    variable,
                    start = start,
                    count = count,
                    index = i
                )
            })

            if (!isTRUE(rbind)) {
                return(dt_list)
            }

            dt <- data.table::rbindlist(
                dt_list,
                use.names = TRUE,
                fill = TRUE,
                idcol = "file_index"
            )
            if (
                "file_index" %in% names(dt) && is.character(dt[["file_index"]])
            ) {
                dt[["file_index"]] <- as.integer(dt[["file_index"]])
            }
            dt
        },
        # }}}
        # read_region
        #' @description
        #' Read variable values near a target coordinate and optional time range.
        #' Variables absent from a file are skipped. Metadata lookup failures
        #' are reported to the caller so a partial read cannot appear successful.
        #'
        #' @param variable Character vector of variable names.
        #' @param lon Target longitude.
        #' @param lat Target latitude.
        #' @param time Time range to read. Use `"auto"` to reuse the time
        #'        range recorded by `EsgResultFile$filter_time()` or
        #'        `EsgResultAggregation$filter_time()` when available; if no
        #'        recorded range exists, all times are read. Use `NULL` to
        #'        always read the full time axis. A length-2 character,
        #'        `Date`, or `POSIXt` range is parsed in UTC and used
        #'        explicitly. Default: `"auto"`.
        #' @param method Grid extraction method. One of `"nearest"`, `"idw"`,
        #'        `"bilinear"`, or `"mean"`. Default: `"nearest"`.
        #' @param rbind If `TRUE`, return one data.table. If `FALSE`, return a
        #'        list of per-file, per-variable data.tables. Default: `TRUE`.
        #' @param async If `TRUE`, offload each NetCDF variable read to a
        #'        one-shot worker. Default: `FALSE`.
        #' @param timeout Optional positive number of seconds for each async
        #'        read. Only supported when `async = TRUE`.
        #'
        #' @return A data.table or list of data.tables with columns including
        #' `file_index`, `variable`, `time`, optional `time_bound_start` and
        #' `time_bound_end`, canonical `cf_*` calendar coordinates including
        #' `cf_second_of_day` (seconds since native-calendar midnight),
        #' `annual_phase`, `lon`, `lat`, `method`, and `value`.
        #' Climatological statistics require the raw readers and are rejected
        #' here instead of being treated as ordinary weather observations.
        #' The `"grid_sources"` attribute records contributing grid coordinates
        #' and weights.
        #'
        #' @examples
        #' \dontrun{
        #' dt <- ds$read_region(
        #'     variable = c("tas", "hurs"),
        #'     lon = 103.98,
        #'     lat = 1.37,
        #'     time = c("2050-01-01", "2050-12-31")
        #' )
        #' }
        # read_region {{{
        read_region = function(
            variable,
            lon,
            lat,
            time = "auto",
            method = "nearest",
            rbind = TRUE,
            async = FALSE,
            timeout = NULL
        ) {
            checkmate::assert_character(
                variable,
                any.missing = FALSE,
                min.len = 1L,
                unique = TRUE
            )
            checkmate::assert_number(
                lon,
                lower = -180,
                upper = 360,
                finite = TRUE
            )
            checkmate::assert_number(
                lat,
                lower = -90,
                upper = 90,
                finite = TRUE
            )
            method <- match.arg(method, ESG_GRID_METHOD_CHOICES)
            checkmate::assert_flag(rbind)
            private$validate_async_request(async, timeout)
            private$check_open()

            time <- private$normalize_region_time(time)

            file_vars <- lapply(seq_along(private$urls), function(i) {
                # Skip only variables the file does not declare. An inquiry
                # error for a declared variable must reach the caller.
                intersect(variable, self$get_variables(i))
            })
            total_reads <- sum(lengths(file_vars))
            run_reads <- function() {
                pieces <- vector("list", total_reads)
                n_pieces <- 0L
                found <- stats::setNames(
                    rep(FALSE, length(variable)),
                    variable
                )
                for (i in seq_along(private$urls)) {
                    for (var in file_vars[[i]]) {
                        chunk <- private$read_region_one(
                            variable = var,
                            lon = lon,
                            lat = lat,
                            time = time,
                            method = method,
                            index = i,
                            async = async,
                            timeout = timeout
                        )
                        found[[var]] <- TRUE
                        n_pieces <- n_pieces + 1L
                        pieces[[n_pieces]] <- chunk
                    }
                }
                list(pieces = pieces[seq_len(n_pieces)], found = found)
            }
            read_result <- if (
                isTRUE(async) &&
                    is.null(private$runtime_pool) &&
                    total_reads > 1L
            ) {
                dataset__with_session_async_pool(
                    self,
                    run_reads(),
                    operation = "read variable data"
                )
            } else {
                run_reads()
            }
            pieces <- read_result$pieces
            found <- read_result$found

            missing <- names(found)[!found]
            if (length(missing) == length(found)) {
                stop(
                    sprintf(
                        "None of the requested variable(s) were found in the dataset: [%s].",
                        paste(sprintf("'%s'", missing), collapse = ", ")
                    ),
                    call. = FALSE
                )
            }
            if (length(missing)) {
                warning(
                    sprintf(
                        "The following variable(s) were not found in any file and were skipped: [%s].",
                        paste(sprintf("'%s'", missing), collapse = ", ")
                    ),
                    call. = FALSE
                )
            }

            if (!isTRUE(rbind)) {
                return(pieces)
            }

            out <- data.table::rbindlist(pieces, use.names = TRUE, fill = TRUE)
            sources <- data.table::rbindlist(
                lapply(pieces, function(piece) {
                    attr(piece, "grid_sources", exact = TRUE)
                }),
                use.names = TRUE,
                fill = TRUE
            )
            attr(out, "grid_sources") <- sources
            out
        },
        # }}}
        # read_neighborhood
        #' @description
        #' Read the four enclosing native grid corners for multiple sites,
        #' without applying spatial weights or aggregating their climate values.
        #' For remote use, open a URL ending in `#noprefetch&nocache` to disable
        #' netCDF-C automatic small-variable prefetch before selecting data.
        #' The high-level File acquisition method applies these options itself.
        #' @param variable Character vector of climate variables to read.
        #' @param time A native-calendar range, or a list of disjoint ranges.
        #' @param sites A data.frame with unique site_id, lon and lat columns.
        #' @param on_chunk Optional function receiving each bounded raw block.
        #'   With a callback, values are delivered rather than accumulated.
        #' @return For read_neighborhood(), a list of values, neighborhoods,
        #'   native CF time coordinates and actual read_slices. A list of time
        #'   ranges selects their union without fetching intervening dates.
        #'   Climatological axes retain original offsets, climatology boundaries,
        #'   ordered per-variable cell methods and explicit statistical-kind
        #'   markers. Ranges select representative time labels, not every date
        #'   enclosed by climatology bounds. No source statistic is recalculated.
        # The shared reader keeps this additive interface independent of the
        # existing aggregated read_region() return contract.
        read_neighborhood = function(
            variable,
            sites,
            time = "auto",
            on_chunk = NULL
        ) {
            dataset__read_neighborhood(self, variable, sites, time, on_chunk)
        },

        # selection
        #' @description
        #' Return file selection provenance for this dataset.
        #'
        #' `$selection()` maps the current dataset file positions back to the
        #' result rows that produced the dataset when that information is
        #' available. It does not record intermediate filter steps.
        #'
        #' @return A list with `source_count`, `source_num_found`, and
        #'        `source_indices`.
        # selection {{{
        selection = function() {
            private$get_selection_context()
        },
        # }}}
        # print
        #' @description
        #' Print dataset summary
        #'
        #' @return The `EsgDataset` object itself, invisibly.
        # print {{{
        print = function() {
            cli::cli_h1("ESGF Dataset")
            cli::cli_li("URLs: {length(private$urls)}")
            cli::cli_li("Status: {if (private$opened) 'Open' else 'Closed'}")
            cli::cli_li("Multiple: {length(private$urls) > 1L}")

            if (private$opened) {
                vars <- tryCatch(self$get_variables(1L), error = function(e) {
                    character()
                })
                dims <- tryCatch(self$get_dimensions(1L), error = function(e) {
                    character()
                })

                cli::cli_h2("Dimensions")
                cli::cli_li("{paste(dims, collapse = ', ')}")

                cli::cli_h2("Variables")
                cli::cli_li("{paste(vars, collapse = ', ')}")
            }

            invisible(self)
        }
        # }}}
    ),

    active = list(
        # url
        #' @field url The OPeNDAP URL(s)
        # url {{{
        url = function() {
            private$urls
        },
        # }}}
        # is_open
        #' @field is_open Whether the connection is open
        # is_open {{{
        is_open = function() {
            private$opened
        },
        # }}}
        # is_aggregated
        #' @field is_aggregated Whether the dataset contains multiple files
        # is_aggregated {{{
        is_aggregated = function() {
            length(private$urls) > 1L
        },
        # }}}
        # file_count
        #' @field file_count Number of files in the dataset
        # file_count {{{
        file_count = function() {
            length(private$urls)
        },
        # }}}
        # time_filter
        #' @field time_filter A result-level time filter recorded by
        #'        `EsgResultFile$filter_time()` or
        #'        `EsgResultAggregation$filter_time()`, or `NULL`.
        # time_filter {{{
        time_filter = function() {
            ctx <- private$context$time_filter
            if (!length(ctx)) {
                return(NULL)
            }

            ctx
        }
        # }}}
    ),

    private = list(
        progress_callback = NULL,
        urls = NULL,
        nc_handles = NULL,
        opened = FALSE,
        metadata_cache = NULL,
        context = list(),
        async_task = NULL,
        async_state = "idle",
        runtime_pool = NULL,
        owned_runtime_pool = NULL,

        # get_selection_context
        # get_selection_context {{{
        get_selection_context = function() {
            ctx <- private$context$selection
            if (!is.null(ctx) && length(ctx)) {
                return(query_result__selection(ctx))
            }

            n <- length(private$urls)
            list(
                source_count = as.integer(n),
                source_num_found = as.integer(n),
                source_indices = seq_len(n)
            )
        },
        # }}}
        # update_selection_context
        # update_selection_context {{{
        update_selection_context = function(index, context = private$context) {
            context__update_selection(
                context,
                private$get_selection_context(),
                index
            )
        },
        # }}}
        # normalize_slice_index
        # normalize_slice_index {{{
        normalize_slice_index = function(i) {
            n <- length(private$urls)
            if (is.null(i)) {
                cli::cli_abort("`i` must not be `NULL`.")
            }
            if (is.logical(i)) {
                checkmate::assert_logical(
                    i,
                    len = n,
                    any.missing = FALSE,
                    .var.name = "i"
                )
                return(which(i))
            }

            checkmate::assert_integerish(
                i,
                any.missing = FALSE,
                .var.name = "i"
            )
            i <- as.integer(i)
            if (!length(i)) {
                return(integer())
            }
            if (any(i == 0L)) {
                cli::cli_abort("`i` cannot contain zero.")
            }

            has_positive <- any(i > 0L)
            has_negative <- any(i < 0L)
            if (has_positive && has_negative) {
                cli::cli_abort(
                    "`i` cannot mix positive and negative positions."
                )
            }

            abs_i <- abs(i)
            if (anyDuplicated(abs_i)) {
                cli::cli_abort("`i` cannot contain duplicate file positions.")
            }
            if (any(abs_i > n)) {
                cli::cli_abort(
                    "`i` contains file positions outside the dataset."
                )
            }

            if (has_negative) {
                setdiff(seq_len(n), abs_i)
            } else {
                i
            }
        },
        # }}}
        # normalize_region_time {{
        # normalize_region_time {{{
        normalize_region_time = function(time) {
            context <- private$context$time_filter
            context_range <- NULL
            if (
                !is.null(context) &&
                    length(context$start) &&
                    length(context$stop)
            ) {
                context_range <- solrdate__parse(
                    c(context$start, context$stop),
                    tz = "UTC"
                )
                if (
                    anyNA(context_range) ||
                        context_range[[2L]] < context_range[[1L]]
                ) {
                    context_range <- NULL
                }
            }

            if (identical(time, "auto")) {
                return(context_range)
            }
            if (is.null(time)) {
                return(NULL)
            }
            if (
                is.character(time) &&
                    length(time) == 1L &&
                    identical(tolower(time), "auto")
            ) {
                return(context_range)
            }

            if (length(time) != 2L) {
                stop(
                    "`time` must be 'auto', `NULL`, or a length-2 range.",
                    call. = FALSE
                )
            }
            time <- solrdate__parse(time, tz = "UTC")
            if (anyNA(time)) {
                stop(
                    "`time` contains values that cannot be parsed as datetimes.",
                    call. = FALSE
                )
            }
            if (time[[2L]] < time[[1L]]) {
                stop(
                    "`time` end must be greater than or equal to `time` start.",
                    call. = FALSE
                )
            }

            if (
                !is.null(context_range) &&
                    (time[[1L]] < context_range[[1L]] ||
                        time[[2L]] > context_range[[2L]])
            ) {
                warning(
                    "The explicit `time` range extends outside the result-level time filter recorded on this dataset; the explicit range is still used.",
                    call. = FALSE
                )
            }

            time
        },
        # }}}
        # get_var_dim_meta {{
        # NOTE: `start`/`count` are in NetCDF dimension order.
        # get_var_dim_meta {{{
        get_var_dim_meta = function(variable, index = 1L) {
            cache_key <- sprintf("var_dim_meta_%s_%d", variable, index)
            if (!is.null(private$metadata_cache[[cache_key]])) {
                return(private$metadata_cache[[cache_key]])
            }

            vinfo <- self$var_inq(variable, index = index)
            dimids <- vinfo$dimids
            dim_info <- lapply(dimids, self$dim_inq, index = index)
            dnames <- vapply(dim_info, `[[`, character(1L), "name")
            dlens <- vapply(
                dim_info,
                function(d) as.integer(d$length),
                integer(1L)
            )

            res <- list(ids = dimids, names = dnames, lengths = dlens)
            private$metadata_cache[[cache_key]] <- res
            res
        },
        # }}}
        # infer_dim_perm {{
        # Infer how NetCDF dimension order maps to the returned R array order.
        # Returns an index vector `perm` such that:
        #   dim_names_in_array_order <- dim_names_in_netcdf_order[perm]
        # infer_dim_perm {{{
        infer_dim_perm = function(arr_dim, count = NULL, nc_lengths = NULL) {
            nd <- length(arr_dim)
            ref <- NULL
            if (!is.null(count)) {
                ref <- as.integer(count)
            } else if (!is.null(nc_lengths)) {
                ref <- as.integer(nc_lengths)
            }

            if (!is.null(ref) && length(ref) == nd) {
                arr_dim <- as.integer(arr_dim)
                if (identical(arr_dim, ref)) {
                    return(seq_len(nd))
                }
                if (identical(arr_dim, rev(ref))) {
                    return(rev(seq_len(nd)))
                }
            }

            warning(
                "Cannot infer dimension order between NetCDF metadata and returned R array; ",
                "assuming they match NetCDF order."
            )
            seq_len(nd)
        },
        # }}}
        # finalize
        # finalize {{{
        finalize = function() {
            self$close()
        },
        # }}}
        # validate_async_request
        # validate_async_request {{{
        validate_async_request = function(async, timeout) {
            checkmate::assert_flag(async)
            if (!isTRUE(async) && !is.null(timeout)) {
                stop("`timeout` is only supported when `async = TRUE`.")
            }
            invisible(async)
        },
        # }}}
        # open_handles
        # open_handles {{{
        open_handles = function(
            progress = FALSE,
            progress_label = "Opening dataset files"
        ) {
            progress_id <- dataset__progress_bar(
                progress,
                progress_label,
                length(private$urls)
            )
            progress_ok <- FALSE
            on.exit(
                dataset__progress_done(progress_id, progress_ok),
                add = TRUE
            )

            tryCatch(
                {
                    for (i in seq_along(private$urls)) {
                        if (!is.null(private$nc_handles[[i]])) {
                            dataset__progress_update(progress_id, i)
                            next
                        }
                        private$nc_handles[[
                            i
                        ]] <- RNetCDF::open.nc(private$urls[[i]])
                        dataset__progress_update(progress_id, i)
                    }
                    private$opened <- TRUE
                    progress_ok <- TRUE
                },
                error = function(e) {
                    private$close_handles()
                    stop(sprintf(
                        "Failed to open OPeNDAP connection: %s",
                        conditionMessage(e)
                    ))
                }
            )

            invisible(NULL)
        },
        # }}}
        # close_handles
        # close_handles {{{
        close_handles = function() {
            for (i in seq_along(private$nc_handles)) {
                if (!is.null(private$nc_handles[[i]])) {
                    tryCatch(
                        RNetCDF::close.nc(private$nc_handles[[i]]),
                        error = function(e) NULL
                    )
                    # NOTE: Use single-bracket assignment to avoid shrinking the list.
                    private$nc_handles[i] <- list(NULL)
                }
            }
            # Metadata belongs to these handles; reopening may expose a changed
            # source, even when its endpoint or local path stays the same.
            private$metadata_cache <- list()
            private$opened <- FALSE
            invisible(NULL)
        },
        # }}}
        # normalize_async_timeout
        # normalize_async_timeout {{{
        normalize_async_timeout = function(timeout) {
            if (is.null(timeout)) {
                return(NULL)
            }

            timeout <- as.numeric(timeout)
            if (length(timeout) != 1L || is.na(timeout) || timeout <= 0) {
                stop("`timeout` must be a single positive number of seconds.")
            }

            as.integer(ceiling(timeout * 1000))
        },
        # }}}
        # start_async_operation
        # start_async_operation {{{
        start_async_operation = function(
            operation,
            handler = NULL,
            handler_args = list(),
            timeout = NULL,
            urls = private$urls,
            spec = NULL,
            runtime_pool = private$runtime_pool
        ) {
            if (
                !is.null(private$async_task) &&
                    identical(private$async_state, "running")
            ) {
                stop("An async task is already running for this dataset.")
            }

            timeout_ms <- private$normalize_async_timeout(timeout)
            if (!is.null(runtime_pool)) {
                dataset__validate_runtime_pool(runtime_pool)
            }
            worker_urls <- as.character(urls)
            owns_pool <- is.null(runtime_pool)
            # Worker setup is an optional liveness enhancement for workflow
            # callers. Classify launch failures distinctly so a caller can
            # continue synchronously without hiding an actual NetCDF error.
            mirai_obj <- tryCatch(
                {
                    if (owns_pool) {
                        runtime_pool <- mirai_runtime__open_pool(
                            n = 1L,
                            dispatcher = TRUE,
                            prefix = "epwshiftr.esgdataset",
                            bootstrap = FALSE,
                            output = FALSE
                        )
                    }
                    compute_profile <- runtime_pool$profile
                    reuse_handles <- !owns_pool
                    max_handles <- DATASET_WORKER_HANDLE_CACHE_LIMIT
                    cache_option <- DATASET_WORKER_HANDLE_OPTION
                    mirai::mirai(
                        {
                            close_safe <- function(handle) {
                                if (!is.null(handle)) {
                                    try(
                                        RNetCDF::close.nc(handle),
                                        silent = TRUE
                                    )
                                }
                                invisible(NULL)
                            }
                            run_operation <- function(handles) {
                                if (!is.null(spec)) {
                                    if (identical(spec$kind, "open")) {
                                        return(TRUE)
                                    }
                                    if (identical(spec$kind, "var_get")) {
                                        if (
                                            is.null(spec$start) &&
                                                is.null(spec$count)
                                        ) {
                                            return(RNetCDF::var.get.nc(
                                                handles[[1L]],
                                                spec$var,
                                                collapse = spec$collapse
                                            ))
                                        }
                                        return(RNetCDF::var.get.nc(
                                            handles[[1L]],
                                            spec$var,
                                            start = spec$start,
                                            count = spec$count,
                                            collapse = spec$collapse
                                        ))
                                    }
                                    if (identical(spec$kind, "read_array")) {
                                        return(lapply(
                                            seq_along(handles),
                                            function(i) {
                                                if (
                                                    is.null(spec$start) &&
                                                        is.null(spec$count)
                                                ) {
                                                    return(RNetCDF::var.get.nc(
                                                        handles[[i]],
                                                        spec$variable,
                                                        collapse = spec$collapse
                                                    ))
                                                }
                                                RNetCDF::var.get.nc(
                                                    handles[[i]],
                                                    spec$variable,
                                                    start = spec$start,
                                                    count = spec$count,
                                                    collapse = spec$collapse
                                                )
                                            }
                                        ))
                                    }
                                    stop(sprintf(
                                        "Unknown async dataset operation: %s",
                                        spec$kind
                                    ))
                                }
                                do.call(
                                    handler,
                                    c(
                                        list(
                                            urls = urls,
                                            nc_handles = handles
                                        ),
                                        handler_args
                                    )
                                )
                            }

                            if (!isTRUE(reuse_handles)) {
                                handles <- vector("list", length(urls))
                                on.exit(
                                    {
                                        for (i in seq_along(handles)) {
                                            close_safe(handles[[i]])
                                        }
                                    },
                                    add = TRUE
                                )
                                for (i in seq_along(urls)) {
                                    handles[[i]] <- RNetCDF::open.nc(urls[[i]])
                                }
                                run_operation(handles)
                            } else {
                                cache <- getOption(cache_option)
                                if (
                                    !is.environment(cache) ||
                                        !is.environment(cache$handles)
                                ) {
                                    cache <- new.env(
                                        hash = TRUE,
                                        parent = emptyenv()
                                    )
                                    cache$handles <- new.env(
                                        hash = TRUE,
                                        parent = emptyenv()
                                    )
                                    cache$order <- character()
                                    reg.finalizer(
                                        cache,
                                        function(env) {
                                            if (is.environment(env$handles)) {
                                                for (k in ls(
                                                    env$handles,
                                                    all.names = TRUE
                                                )) {
                                                    h <- get(
                                                        k,
                                                        envir = env$handles,
                                                        inherits = FALSE
                                                    )
                                                    rm(
                                                        list = k,
                                                        envir = env$handles
                                                    )
                                                    if (!is.null(h)) {
                                                        try(
                                                            RNetCDF::close.nc(
                                                                h
                                                            ),
                                                            silent = TRUE
                                                        )
                                                    }
                                                }
                                                env$order <- character()
                                            }
                                        },
                                        onexit = TRUE
                                    )
                                    opts <- list(cache)
                                    names(opts) <- cache_option
                                    options(opts)
                                }

                                evict_url <- function(url) {
                                    if (
                                        nzchar(url) &&
                                            exists(
                                                url,
                                                envir = cache$handles,
                                                inherits = FALSE
                                            )
                                    ) {
                                        h <- get(
                                            url,
                                            envir = cache$handles,
                                            inherits = FALSE
                                        )
                                        rm(list = url, envir = cache$handles)
                                        cache$order <- cache$order[
                                            cache$order != url
                                        ]
                                        close_safe(h)
                                    }
                                    invisible(NULL)
                                }

                                acquire_url <- function(url, keep_urls) {
                                    if (
                                        nzchar(url) &&
                                            exists(
                                                url,
                                                envir = cache$handles,
                                                inherits = FALSE
                                            )
                                    ) {
                                        cache$order <- c(
                                            cache$order[cache$order != url],
                                            url
                                        )
                                        return(get(
                                            url,
                                            envir = cache$handles,
                                            inherits = FALSE
                                        ))
                                    }
                                    evict_candidates <- setdiff(
                                        cache$order,
                                        keep_urls
                                    )
                                    while (
                                        length(cache$order) >= max_handles &&
                                            length(evict_candidates)
                                    ) {
                                        evict_url(evict_candidates[[1L]])
                                        evict_candidates <- evict_candidates[
                                            -1L
                                        ]
                                    }
                                    h <- RNetCDF::open.nc(url)
                                    if (nzchar(url)) {
                                        assign(url, h, envir = cache$handles)
                                        cache$order <- c(
                                            cache$order[cache$order != url],
                                            url
                                        )
                                    }
                                    h
                                }

                                from_cache <- vapply(
                                    urls,
                                    function(u) {
                                        nzchar(u) &&
                                            exists(
                                                u,
                                                envir = cache$handles,
                                                inherits = FALSE
                                            )
                                    },
                                    logical(1L)
                                )
                                handles <- vector("list", length(urls))
                                opened_now <- character(length(urls))
                                n_opened <- 0L
                                acquired_ok <- FALSE
                                on.exit(
                                    {
                                        if (
                                            !isTRUE(acquired_ok) &&
                                                n_opened > 0L
                                        ) {
                                            for (u in unique(opened_now[seq_len(
                                                n_opened
                                            )])) {
                                                evict_url(u)
                                            }
                                        }
                                    },
                                    add = TRUE
                                )
                                for (i in seq_along(urls)) {
                                    was_present <- nzchar(urls[[i]]) &&
                                        exists(
                                            urls[[i]],
                                            envir = cache$handles,
                                            inherits = FALSE
                                        )
                                    handles[[i]] <- acquire_url(
                                        urls[[i]],
                                        urls
                                    )
                                    if (!was_present && nzchar(urls[[i]])) {
                                        n_opened <- n_opened + 1L
                                        opened_now[[n_opened]] <- urls[[i]]
                                    }
                                }
                                acquired_ok <- TRUE

                                tryCatch(
                                    run_operation(handles),
                                    error = function(e) {
                                        if (!is.null(spec) && any(from_cache)) {
                                            stale_urls <- unique(urls[
                                                from_cache
                                            ])
                                            for (u in stale_urls) {
                                                evict_url(u)
                                            }
                                            retry_ok <- FALSE
                                            on.exit(
                                                {
                                                    if (!isTRUE(retry_ok)) {
                                                        for (u in unique(
                                                            urls
                                                        )) {
                                                            evict_url(u)
                                                        }
                                                    }
                                                },
                                                add = TRUE
                                            )
                                            for (u in stale_urls) {
                                                acquire_url(u, urls)
                                            }
                                            retry_handles <- handles
                                            for (i in which(from_cache)) {
                                                retry_handles[[i]] <- get(
                                                    urls[[i]],
                                                    envir = cache$handles,
                                                    inherits = FALSE
                                                )
                                            }
                                            res <- run_operation(retry_handles)
                                            retry_ok <- TRUE
                                            return(res)
                                        }
                                        for (u in unique(urls)) {
                                            evict_url(u)
                                        }
                                        stop(e)
                                    }
                                )
                            }
                        },
                        urls = worker_urls,
                        spec = spec,
                        handler = handler,
                        handler_args = handler_args,
                        reuse_handles = reuse_handles,
                        max_handles = max_handles,
                        cache_option = cache_option,
                        .timeout = timeout_ms,
                        .compute = compute_profile
                    )
                },
                error = function(e) {
                    # Bootstrap cleanup retains the original launch error and
                    # touches only an owned worker/profile opened in this frame.
                    if (owns_pool) {
                        try(
                            mirai_runtime__close_pool(
                                runtime_pool,
                                force = TRUE,
                                quiet = TRUE
                            ),
                            silent = TRUE
                        )
                    }
                    stop(dataset__async_unavailable(operation, e))
                }
            )

            worker_process <- if (length(runtime_pool$workers)) {
                runtime_pool$workers[[1L]]
            } else {
                NULL
            }
            task <- DatasetAsyncTask$new(
                operation = operation,
                mirai_obj = mirai_obj,
                compute_profile = runtime_pool$profile,
                timeout_ms = timeout_ms,
                worker_process = worker_process,
                runtime_pool = runtime_pool,
                owns_pool = owns_pool
            )
            private$async_task <- task
            private$async_state <- "running"
            task
        },
        # }}}
        # Collect a task created by start_async_operation and clear its slot.
        # collect_async_task {{{
        collect_async_task = function(task) {
            on.exit(
                {
                    private$async_state <- task$status
                    if (identical(private$async_task, task)) {
                        private$async_task <- NULL
                    }
                },
                add = TRUE
            )

            task$collect(progress_callback = private$progress_callback)
        },
        # }}}
        # Closing a dataset cancels and clears its current task, when present.
        # cancel_async_task {{{
        cancel_async_task = function() {
            task <- private$async_task
            if (is.null(task)) {
                return(FALSE)
            }

            requested <- task$cancel()
            private$async_state <- task$status
            if (identical(private$async_task, task)) {
                private$async_task <- NULL
            }
            requested
        },
        # }}}
        # async_var_get
        # async_var_get {{{
        async_var_get = function(
            var,
            start = NULL,
            count = NULL,
            index = 1L,
            collapse = FALSE,
            timeout = NULL
        ) {
            task <- private$start_async_operation(
                operation = "read variable data",
                spec = list(
                    kind = "var_get",
                    var = var,
                    start = start,
                    count = count,
                    collapse = collapse
                ),
                urls = private$urls[[index]],
                timeout = timeout
            )

            private$collect_async_task(task)
        },
        # }}}
        # async_read_array
        # async_read_array {{{
        async_read_array = function(
            variable,
            start = NULL,
            count = NULL,
            collapse = FALSE,
            timeout = NULL
        ) {
            task <- private$start_async_operation(
                operation = "read variable data",
                spec = list(
                    kind = "read_array",
                    variable = variable,
                    start = start,
                    count = count,
                    collapse = collapse
                ),
                urls = private$urls,
                timeout = timeout
            )

            private$collect_async_task(task)
        },
        # }}}
        # inquiry_names
        # Collect ordered NetCDF names for a validated handle. Public variable
        # and dimension methods retain ownership of state and index checks and
        # select the corresponding metadata count and inquiry function.
        # inquiry_names {{{
        inquiry_names = function(handle, count, inquiry) {
            names <- character(count)
            for (i in seq_len(count)) {
                # RNetCDF metadata identifiers are zero-based even though the
                # returned R character vector uses ordinary one-based indices.
                item_info <- inquiry(handle, i - 1L)
                names[i] <- item_info$name
            }
            names
        },
        # }}}
        # check_open
        # check_open {{{
        check_open = function() {
            if (!private$opened) {
                stop("Dataset is not open. Call $open() first.")
            }
        },
        # }}}
        # check_index
        # check_index {{{
        check_index = function(index) {
            if (index < 1L || index > length(private$urls)) {
                stop(sprintf(
                    "Invalid index %d. Must be between 1 and %d.",
                    index,
                    length(private$urls)
                ))
            }
        },
        # }}}
        # empty_region_data_table
        # empty_region_data_table {{{
        empty_region_data_table = function() {
            data.table::data.table(
                file_index = integer(),
                variable = character(),
                time = as.POSIXct(character(), tz = "UTC"),
                time_bound_start = as.POSIXct(character(), tz = "UTC"),
                time_bound_end = as.POSIXct(character(), tz = "UTC"),
                cf_calendar = character(),
                cf_year = integer(),
                cf_month = integer(),
                cf_day = integer(),
                cf_day_of_year = integer(),
                cf_year_days = integer(),
                cf_second_of_day = numeric(),
                annual_phase = numeric(),
                lon = numeric(),
                lat = numeric(),
                method = character(),
                value = numeric()
            )
        },
        # }}}
        # empty_grid_sources_data_table
        # Describes the grid cells that contributed to an extracted station value.
        # empty_grid_sources_data_table {{{
        empty_grid_sources_data_table = function() {
            data.table::data.table(
                file_index = integer(),
                variable = character(),
                method = character(),
                source_index = integer(),
                role = character(),
                grid_lon = numeric(),
                grid_lat = numeric(),
                grid_dist_km = numeric(),
                weight = numeric()
            )
        },
        # }}}
        # normalize_lon_for_grid
        # normalize_lon_for_grid {{{
        normalize_lon_for_grid = function(lon, grid_lon) {
            dataset__normalize_lon_for_grid(lon, grid_lon)
        },
        # }}}
        # read_region_one
        # read_region_one {{{
        read_region_one = function(
            variable,
            lon,
            lat,
            time,
            method,
            index,
            async = FALSE,
            timeout = NULL
        ) {
            slice <- dataset__validate_region_slice(
                self,
                variable,
                index,
                time
            )
            meta <- slice$meta
            extra_dims <- slice$extra_dims
            time_info <- slice$time_info
            time_axis <- time_info$values
            time_coordinates <- time_info$coordinates
            time_idx <- slice$time_idx
            if (!length(time_idx)) {
                empty <- private$empty_region_data_table()
                attr(
                    empty,
                    "grid_sources"
                ) <- private$empty_grid_sources_data_table()
                return(empty)
            }

            grid <- self$get_spatial_grid(index = index)
            if (is.null(grid$lat) || is.null(grid$lon)) {
                stop(
                    sprintf(
                        "File index %d does not expose both 'lat' and 'lon' coordinate variables.",
                        index
                    ),
                    call. = FALSE
                )
            }
            if (
                method %in%
                    c("bilinear", "mean") &&
                    (length(dim(grid$lat)) > 1L || length(dim(grid$lon)) > 1L)
            ) {
                # Cell-corner methods assume separable 1D coordinate axes.
                stop(
                    "Bilinear and mean grid methods only support rectilinear 1D 'lat'/'lon' grids.",
                    call. = FALSE
                )
            }
            grid_lat <- as.vector(grid$lat)
            grid_lon <- as.vector(grid$lon)
            target_lon <- private$normalize_lon_for_grid(lon, grid_lon)

            sources <- spatial__region_grid_sources(
                method,
                grid_lat,
                grid_lon,
                lat,
                target_lon
            )

            dim_index <- function(name) match(name, meta$names)
            selected <- list(
                time = time_idx,
                lat = sources$ind_lat,
                lon = sources$ind_lon
            )

            start <- rep(1L, length(meta$names))
            count <- meta$lengths
            for (name in names(selected)) {
                k <- dim_index(name)
                idx <- selected[[name]]
                start[[k]] <- min(idx)
                count[[k]] <- max(idx) - min(idx) + 1L
            }
            for (name in extra_dims) {
                k <- dim_index(name)
                start[[k]] <- 1L
                count[[k]] <- 1L
            }

            arr <- self$var_get(
                variable,
                start = start,
                count = count,
                index = index,
                collapse = FALSE,
                async = async,
                timeout = timeout
            )
            dt <- private$array_to_data_table(
                arr,
                variable,
                start = start,
                count = count,
                index = index
            )

            if (!nrow(dt)) {
                empty <- private$empty_region_data_table()
                attr(
                    empty,
                    "grid_sources"
                ) <- private$empty_grid_sources_data_table()
                return(empty)
            }

            coords_keep <- sources[, .(
                lat = grid_lat,
                lon = grid_lon,
                source_index,
                role,
                grid_dist_km,
                weight
            )]
            dt <- collapse::join(
                dt,
                coords_keep,
                on = c("lat", "lon"),
                how = "inner",
                overid = 2L,
                verbose = 0L,
                multiple = TRUE,
                sort = FALSE
            )
            time_keep <- dt$time %iin% time_axis[time_idx]
            if (!length(time_keep)) {
                empty <- private$empty_region_data_table()
                attr(
                    empty,
                    "grid_sources"
                ) <- private$empty_grid_sources_data_table()
                return(empty)
            }
            dt <- collapse::ss(dt, time_keep, check = FALSE)

            value_col <- if (variable %in% names(dt)) {
                variable
            } else {
                paste0(variable, "_value")
            }
            if (!value_col %in% names(dt)) {
                stop(
                    sprintf(
                        "Cannot identify value column for variable '%s'.",
                        variable
                    ),
                    call. = FALSE
                )
            }
            # Preserve NA propagation across each time step via na.rm = FALSE.
            t_grp <- collapse::GRP(dt$time, sort = FALSE, return.order = FALSE)
            agg_val <- collapse::fsum(
                as.numeric(dt[[value_col]]) * as.numeric(dt$weight),
                g = t_grp,
                na.rm = FALSE,
                use.g.names = FALSE
            )
            out <- data.table::data.table(
                time = t_grp$groups[[1L]],
                value = agg_val,
                file_index = index,
                variable = variable,
                lon = lon,
                lat = lat,
                method = method
            )
            coordinate_idx <- match(as.numeric(out$time), as.numeric(time_axis))
            if (anyNA(coordinate_idx)) {
                stop(
                    "Extracted timestamps could not be matched to the CF time axis.",
                    call. = FALSE
                )
            }
            coordinate_rows <- time_coordinates[
                coordinate_idx,
                CF_TIME_COORDINATE_COLUMNS,
                drop = FALSE
            ]
            bounds <- dataset__selected_bounds(
                self,
                index,
                time_info,
                coordinate_idx,
                variable
            )
            if (!is.null(bounds)) {
                data.table::set(
                    out,
                    j = "time_bound_start",
                    value = bounds$start
                )
                data.table::set(out, j = "time_bound_end", value = bounds$end)
            }
            for (name in CF_TIME_COORDINATE_COLUMNS) {
                data.table::set(out, j = name, value = coordinate_rows[[name]])
            }
            data.table::setcolorder(
                out,
                c(
                    "file_index",
                    "variable",
                    "time",
                    intersect(
                        c("time_bound_start", "time_bound_end"),
                        names(out)
                    ),
                    CF_TIME_COORDINATE_COLUMNS,
                    "lon",
                    "lat",
                    "method",
                    "value"
                )
            )

            grid_sources <- sources[, .(
                file_index = index,
                variable = variable,
                method = method,
                source_index,
                role,
                grid_lon,
                grid_lat,
                grid_dist_km,
                weight
            )]
            attr(out, "grid_sources") <- grid_sources
            out[]
        },
        # }}}
        # array_to_data_table
        # array_to_data_table {{{
        array_to_data_table = function(
            arr,
            variable,
            start = NULL,
            count = NULL,
            index = 1L
        ) {
            meta <- private$get_var_dim_meta(variable, index = index)
            if (length(meta$names) == 0L) {
                dt <- data.table::data.table(val = as.vector(arr))
                data.table::setnames(dt, "val", variable)
                return(dt)
            }
            dim_names_nc <- make.unique(meta$names, sep = "_")

            # Ensure `arr` is treated as an array
            arr_dim <- dim(arr)
            if (is.null(arr_dim)) {
                arr_dim <- length(arr)
                dim(arr) <- arr_dim
            }

            nd <- length(arr_dim)
            if (length(meta$names) != nd) {
                stop(
                    "Dimension mismatch between NetCDF metadata and returned R array. Try using `collapse = FALSE`."
                )
            }

            perm <- private$infer_dim_perm(
                arr_dim,
                count = count,
                nc_lengths = meta$lengths
            )
            dim_names_arr <- dim_names_nc[perm]

            starts_nc <- if (is.null(start)) {
                rep(1L, length(meta$names))
            } else {
                as.integer(start)
            }
            if (length(starts_nc) != length(meta$names)) {
                stop(
                    "`start` must have the same length as the variable's number of dimensions."
                )
            }
            starts_arr <- starts_nc[perm]
            count_nc <- if (is.null(count)) NULL else as.integer(count)
            if (!is.null(count_nc) && length(count_nc) != length(meta$names)) {
                stop(
                    "`count` must have the same length as the variable's number of dimensions."
                )
            }

            time_axis <- NULL
            if ("time" %in% meta$names) {
                axis <- dataset__time_axis(self, index)
                statistics <- dataset__time_statistics(
                    self,
                    index,
                    variable,
                    axis
                )
                time_axis <- axis$values
            }

            # Build coordinates from linear index without assuming dimension count
            idx_mat <- arrayInd(seq_len(length(arr)), .dim = arr_dim)
            dt <- data.table::as.data.table(idx_mat)
            data.table::setnames(dt, dim_names_arr)

            # Replace indices with actual coordinate values when possible.
            # For each dimension name `dname`, try to read coordinate variable `self$var_get(dname, ...)`.
            for (j in seq_along(dim_names_arr)) {
                col <- dim_names_arr[[j]]
                k <- perm[[j]]
                dname_nc <- meta$names[[k]]

                start_k <- starts_nc[[k]]
                len_k <- as.integer(arr_dim[[j]])
                coord <- NULL

                if (identical(dname_nc, "time") && !is.null(time_axis)) {
                    coord_idx <- seq.int(from = start_k, length.out = len_k)
                    coord <- time_axis[coord_idx]
                } else {
                    coord <- tryCatch(
                        self$var_get(
                            dname_nc,
                            start = start_k,
                            count = len_k,
                            index = index,
                            collapse = TRUE
                        ),
                        error = function(e) NULL
                    )
                    if (!is.null(coord)) {
                        coord <- as.vector(coord)
                    }
                }

                if (
                    !is.null(coord) && length(coord) == as.integer(arr_dim[[j]])
                ) {
                    data.table::set(dt, j = col, value = coord[idx_mat[, j]])
                } else {
                    # Fallback to 1-based indices in original NetCDF space
                    data.table::set(
                        dt,
                        j = col,
                        value = as.integer(dt[[col]]) + starts_arr[[j]] - 1L
                    )
                }
            }

            if (!is.null(time_axis) && identical(axis$kind, "climatology")) {
                # Keep each native representative coordinate alongside the
                # already-computed statistic and its discontinuous cell metadata.
                dimension <- match("time", dim_names_arr)
                indices <- as.integer(idx_mat[, dimension]) +
                    starts_arr[[dimension]] -
                    1L
                dataset__selected_bounds(
                    self,
                    index,
                    axis,
                    sort(unique(indices)),
                    variable
                )
                cached <- private$metadata_cache[[sprintf(
                    "time_bounds_%d",
                    index
                )]]
                full <- axis$climatology
                bounds <- if (!is.null(full)) full else cached$bounds
                positions <- if (!is.null(full)) {
                    indices
                } else {
                    match(indices, cached$indices)
                }
                data.table::set(dt, j = "time_index", value = indices)
                data.table::set(
                    dt,
                    j = "time_value",
                    value = axis$raw_values[indices]
                )
                data.table::set(dt, j = "time_units", value = axis$units)
                for (field in CF_TIME_COORDINATE_COLUMNS) {
                    data.table::set(
                        dt,
                        j = field,
                        value = axis$coordinates[[field]][indices]
                    )
                }
                dt <- dataset__climatology_clock(
                    dt,
                    statistics,
                    bounds,
                    positions,
                    variable
                )
            }

            # Attach values after all coordinate/statistical columns exist. A
            # finite name set may require multiple suffixes; never overwrite a
            # raw source value or an original climatology boundary silently.
            value_name <- variable
            while (value_name %in% names(dt)) {
                value_name <- paste0(value_name, "_value")
            }
            if (!identical(value_name, variable)) {
                warning(sprintf(
                    "Value column name '%s' conflicts with a coordinate or metadata column; using '%s'.",
                    variable,
                    value_name
                ))
            }
            data.table::set(dt, j = value_name, value = as.vector(arr))
            keep_dims <- intersect(dim_names_nc, names(dt))
            data.table::setcolorder(
                dt,
                c(
                    keep_dims,
                    value_name,
                    setdiff(names(dt), c(keep_dims, value_name))
                )
            )

            dt
        }
        # }}}
    )
)
# }}}
# dataset__progress_bar
# dataset__progress_bar {{{
dataset__progress_bar <- function(progress, label, total) {
    checkmate::assert_flag(progress)
    if (!isTRUE(progress)) {
        return(NULL)
    }

    cli::cli_progress_bar(label, total = total, .auto_close = FALSE)
}
# }}}
# dataset__progress_update
# dataset__progress_update {{{
dataset__progress_update <- function(id, current) {
    if (!is.null(id)) {
        cli::cli_progress_update(id = id, set = current)
    }
    invisible(NULL)
}
# }}}
# dataset__progress_done
# dataset__progress_done {{{
dataset__progress_done <- function(id, ok = TRUE) {
    if (!is.null(id)) {
        cli::cli_progress_done(
            id = id,
            result = if (isTRUE(ok)) "done" else "failed"
        )
    }
    invisible(NULL)
}
# }}}
# dataset__private
# dataset__private {{{
dataset__private <- function(dataset) {
    private <- tryCatch(dataset$.__enclos_env__$private, error = function(e) {
        NULL
    })
    if (is.null(private) || !is.environment(private)) {
        stop("`dataset` must be an EsgDataset-like object.", call. = FALSE)
    }
    missing <- setdiff(c("nc_handles", "opened"), names(private))
    if (length(missing)) {
        stop(
            sprintf(
                "`dataset` is missing required internal field(s): %s.",
                paste(sprintf("`%s`", missing), collapse = ", ")
            ),
            call. = FALSE
        )
    }
    if (!is.list(private$nc_handles)) {
        stop(
            "`dataset` internal `nc_handles` field must be a list.",
            call. = FALSE
        )
    }

    private
}
# }}}
# dataset__detach_handles
# dataset__detach_handles {{{
dataset__detach_handles <- function(dataset) {
    private <- dataset__private(dataset)
    handles <- private$nc_handles
    private$nc_handles <- vector("list", length(handles))
    private$opened <- FALSE
    handles
}
# }}}
# dataset__adopt_handles
# dataset__adopt_handles {{{
dataset__adopt_handles <- function(dataset, handles) {
    checkmate::assert_list(handles)

    private <- dataset__private(dataset)
    if (length(handles) != length(private$nc_handles)) {
        stop(
            "`handles` must have the same length as the target dataset.",
            call. = FALSE
        )
    }

    private$nc_handles <- handles
    private$opened <- all(!vapply(private$nc_handles, is.null, logical(1L)))

    invisible(dataset)
}
# }}}
# dataset__set_context
# dataset__set_context {{{
dataset__set_context <- function(dataset, context = NULL) {
    private <- dataset__private(dataset)
    if (!"context" %in% names(private)) {
        return(invisible(dataset))
    }
    if (!length(context)) {
        private$context <- list()
    } else if (is.list(context)) {
        private$context <- context
    } else {
        stop("`context` must be a list or `NULL`.", call. = FALSE)
    }

    invisible(dataset)
}
# }}}
# Verify that a caller-supplied mirai runtime pool is an open pool object
# before borrowing it for async dataset operations.
# dataset__validate_runtime_pool {{{
dataset__validate_runtime_pool <- function(runtime_pool) {
    if (
        !inherits(runtime_pool, "epwshiftr_mirai_pool") ||
            !is.character(runtime_pool$profile) ||
            length(runtime_pool$profile) != 1L ||
            is.na(runtime_pool$profile) ||
            !nzchar(runtime_pool$profile)
    ) {
        stop(
            "`runtime_pool` must be an open mirai runtime pool.",
            call. = FALSE
        )
    }
    if (isTRUE(runtime_pool$closed)) {
        stop("Cannot borrow a closed mirai runtime pool.", call. = FALSE)
    }
    invisible(runtime_pool)
}
# }}}

# Temporarily bind a caller-owned mirai runtime pool to an EsgDataset so async
# reads within `expr` reuse that pool without spawning per-slice dispatchers.
# dataset__with_async_pool {{{
dataset__with_async_pool <- function(dataset, runtime_pool, expr) {
    if (!is.null(runtime_pool)) {
        dataset__validate_runtime_pool(runtime_pool)
    }
    private <- dataset__private(dataset)
    previous <- private$runtime_pool
    private$runtime_pool <- runtime_pool
    on.exit(
        {
            private$runtime_pool <- previous
        },
        add = TRUE
    )
    force(expr)
}
# }}}

# Return the currently borrowed mirai runtime pool bound to `dataset`, or NULL.
# dataset__runtime_pool {{{
dataset__runtime_pool <- function(dataset) {
    dataset__private(dataset)$runtime_pool
}
# }}}

# Open a single-worker mirai runtime pool for dataset async reads, normalizing
# launch failures into `epwshiftr_async_unavailable` so callers can fall back.
# dataset__open_async_pool {{{
dataset__open_async_pool <- function(operation = "read variable data") {
    tryCatch(
        mirai_runtime__open_pool(
            n = 1L,
            dispatcher = TRUE,
            prefix = "epwshiftr.esgdataset",
            bootstrap = FALSE,
            output = FALSE
        ),
        error = function(e) {
            stop(dataset__async_unavailable(operation, e))
        }
    )
}
# }}}

# Close all cached worker-local NetCDF handles across every worker in
# `runtime_pool` and clear the worker-local handle cache option.
# dataset__close_worker_handles {{{
dataset__close_worker_handles <- function(
    runtime_pool,
    timeout = 5,
    quiet = FALSE
) {
    if (is.null(runtime_pool) || isTRUE(runtime_pool$closed)) {
        return(invisible(0L))
    }
    dataset__validate_runtime_pool(runtime_pool)
    checkmate::assert_number(timeout, lower = 0.01, finite = TRUE)
    checkmate::assert_flag(quiet)

    cache_option <- DATASET_WORKER_HANDLE_OPTION
    close_on_workers <- function() {
        counts <- mirai_runtime__await(
            mirai::everywhere(
                {
                    cache <- getOption(cache_option)
                    closed <- 0L
                    if (
                        is.environment(cache) &&
                            is.environment(cache$handles)
                    ) {
                        keys <- ls(cache$handles, all.names = TRUE)
                        for (k in keys) {
                            h <- get(k, envir = cache$handles, inherits = FALSE)
                            rm(list = k, envir = cache$handles)
                            if (!is.null(h)) {
                                try(RNetCDF::close.nc(h), silent = TRUE)
                                closed <- closed + 1L
                            }
                        }
                        cache$order <- character()
                    }
                    opts <- list(NULL)
                    names(opts) <- cache_option
                    options(opts)
                    closed
                },
                cache_option = cache_option,
                .compute = runtime_pool$profile
            ),
            timeout = timeout,
            timeout_message = "Timed out closing worker NetCDF handles."
        )
        if (!is.list(counts)) {
            counts <- as.list(counts)
        }
        sum(vapply(
            counts,
            function(x) {
                if (is.numeric(x) && length(x) == 1L && !is.na(x)) {
                    as.integer(x)
                } else {
                    0L
                }
            },
            integer(1L)
        ))
    }

    if (isTRUE(quiet)) {
        return(invisible(tryCatch(
            close_on_workers(),
            error = function(e) 0L
        )))
    }

    invisible(close_on_workers())
}
# }}}

# Flush worker-local NetCDF handles (when not forcing immediate kill) and close
# a dataset mirai runtime pool cleanly.
# dataset__close_async_pool {{{
dataset__close_async_pool <- function(
    runtime_pool,
    force = FALSE,
    timeout = 5,
    quiet = TRUE
) {
    if (is.null(runtime_pool) || isTRUE(runtime_pool$closed)) {
        return(invisible(NULL))
    }
    if (!isTRUE(force)) {
        dataset__close_worker_handles(
            runtime_pool,
            timeout = min(timeout, 2),
            quiet = TRUE
        )
    }
    mirai_runtime__close_pool(
        runtime_pool,
        force = force,
        timeout = timeout,
        quiet = quiet
    )
    invisible(NULL)
}
# }}}

# Acquire a single session-scoped mirai runtime pool for `dataset` when no pool
# is already borrowed, binding it across `expr` and closing worker handles and
# the pool cleanly on exit, error, timeout, or cancellation.
# dataset__with_session_async_pool {{{
dataset__with_session_async_pool <- function(
    dataset,
    expr,
    operation = "read variable data"
) {
    if (!is.null(dataset__runtime_pool(dataset))) {
        return(force(expr))
    }
    pool <- dataset__open_async_pool(operation = operation)
    completed <- FALSE
    on.exit(
        {
            state <- dataset__private(dataset)$async_state
            should_force <- !isTRUE(completed) &&
                state %in% c("running", "cancelled", "timed_out")
            dataset__close_async_pool(
                pool,
                force = should_force,
                quiet = TRUE
            )
        },
        add = TRUE
    )
    dataset__with_async_pool(dataset, pool, {
        out <- force(expr)
        completed <- TRUE
        out
    })
}
# }}}

# Lazily open and attach a dataset-owned mirai runtime pool reused across
# multiple async reads until `dataset$close()` or explicit error cleanup.
# dataset__ensure_owned_async_pool {{{
dataset__ensure_owned_async_pool <- function(
    dataset,
    operation = "read variable data"
) {
    private <- dataset__private(dataset)
    if (!is.null(private$runtime_pool)) {
        return(private$runtime_pool)
    }
    if (
        !is.null(private$owned_runtime_pool) &&
            !isTRUE(private$owned_runtime_pool$closed)
    ) {
        return(private$owned_runtime_pool)
    }
    pool <- dataset__open_async_pool(operation = operation)
    private$owned_runtime_pool <- pool
    pool
}
# }}}

# Close and clear any mirai runtime pool owned directly by `dataset`.
# dataset__close_owned_async_pool {{{
dataset__close_owned_async_pool <- function(
    dataset,
    force = FALSE,
    timeout = 5
) {
    private <- dataset__private(dataset)
    pool <- private$owned_runtime_pool
    if (is.null(pool)) {
        return(invisible(NULL))
    }
    private$owned_runtime_pool <- NULL
    if (identical(private$runtime_pool, pool)) {
        private$runtime_pool <- NULL
    }
    dataset__close_async_pool(
        pool,
        force = force,
        timeout = timeout,
        quiet = TRUE
    )
    invisible(NULL)
}
# }}}

# Temporarily bind a progress callback on an EsgDataset for the duration of
# `expr`, restoring any prior callback on exit without exposing private state.
# dataset__with_progress_callback {{{
dataset__with_progress_callback <- function(dataset, callback, expr) {
    if (!is.null(callback) && !is.function(callback)) {
        stop("`callback` must be a function or NULL.", call. = FALSE)
    }
    private <- dataset__private(dataset)
    previous <- private$progress_callback
    private$progress_callback <- callback
    on.exit(
        {
            private$progress_callback <- previous
        },
        add = TRUE
    )
    force(expr)
}
# }}}

# Normalize a target longitude into the coordinate convention ([0, 360) or
# [-180, 180]) used by `grid_lon`.
# dataset__normalize_lon_for_grid {{{
dataset__normalize_lon_for_grid <- function(lon, grid_lon) {
    grid_lon <- grid_lon[!is.na(grid_lon)]
    if (!length(grid_lon)) {
        return(lon)
    }
    if (min(grid_lon) >= 0 && lon < 0) {
        return((lon + 360) %% 360)
    }
    if (max(grid_lon) <= 180 && lon > 180) {
        return(((lon + 180) %% 360) - 180)
    }
    lon
}
# }}}

# Assert that `dataset` currently holds open NetCDF handles.
# dataset__check_open {{{
dataset__check_open <- function(dataset) {
    dataset__private(dataset)$check_open()
}
# }}}

# Validate `async` and `timeout` arguments using the dataset's async contract.
# dataset__validate_async_request {{{
dataset__validate_async_request <- function(dataset, async, timeout) {
    dataset__private(dataset)$validate_async_request(async, timeout)
}
# }}}

# Normalize a region time range against the dataset's recorded time filter.
# dataset__normalize_region_time {{{
dataset__normalize_region_time <- function(dataset, time) {
    dataset__private(dataset)$normalize_region_time(time)
}
# }}}

# Return cached NetCDF dimension metadata (ids, names, lengths) for `variable`.
# dataset__var_dim_meta {{{
dataset__var_dim_meta <- function(dataset, variable, index = 1L) {
    dataset__private(dataset)$get_var_dim_meta(variable, index = index)
}
# }}}

# Return the declared NetCDF attribute names for `variable` in file `index`.
# dataset__var_att_names {{{
dataset__var_att_names <- function(dataset, variable, index = 1L) {
    info <- dataset$var_inq(variable, index)
    handle <- dataset__private(dataset)$nc_handles[[index]]
    vapply(
        seq_len(info$natts) - 1L,
        function(id) {
            RNetCDF::att.inq.nc(handle, variable, id)$name
        },
        character(1L)
    )
}
# }}}

# Read the cached selected CF time bounds entry for file `index`, if present.
# dataset__cached_time_bounds {{{
dataset__cached_time_bounds <- function(dataset, index = 1L) {
    dataset__private(dataset)$metadata_cache[[sprintf("time_bounds_%d", index)]]
}
# }}}

# Store a verified CF time bounds selection in the dataset's per-file cache.
# dataset__cache_time_bounds {{{
dataset__cache_time_bounds <- function(dataset, index, indices, bounds) {
    private <- dataset__private(dataset)
    private$metadata_cache[[sprintf("time_bounds_%d", index)]] <- list(
        indices = indices,
        bounds = bounds
    )
    invisible(bounds)
}
# }}}

# Pre-fetch CF time bounds for a selected native index set and cache them on
# `dataset` so subsequent window reads reuse the fetched intervals.
# dataset__prime_time_bounds {{{
dataset__prime_time_bounds <- function(dataset, index = 1L, axis, indices) {
    bounds <- dataset__time_bounds(
        dataset,
        index,
        axis$units,
        axis$calendar,
        axis$length,
        indices
    )
    dataset__cache_time_bounds(dataset, index, indices, bounds)
}
# }}}

# Validate spatiotemporal dimensions, ordinary CF time axis semantics, and
# variable cell_methods statistics shared by single-site and multi-site reads.
# dataset__validate_region_slice {{{
dataset__validate_region_slice <- function(dataset, variable, index, time) {
    meta <- dataset__var_dim_meta(dataset, variable, index = index)
    required_dims <- c("time", "lat", "lon")
    missing_dims <- setdiff(required_dims, meta$names)
    if (length(missing_dims)) {
        stop(
            sprintf(
                "Variable '%s' in file index %d is missing required dimension(s): [%s].",
                variable,
                index,
                paste(sprintf("'%s'", missing_dims), collapse = ", ")
            ),
            call. = FALSE
        )
    }

    extra_dims <- setdiff(meta$names, required_dims)
    if (length(extra_dims)) {
        extra_lengths <- meta$lengths[match(extra_dims, meta$names)]
        if (any(extra_lengths != 1L)) {
            stop(
                sprintf(
                    "Variable '%s' in file index %d has unsupported non-spatiotemporal dimension(s): [%s].",
                    variable,
                    index,
                    paste(
                        sprintf(
                            "'%s'",
                            extra_dims[extra_lengths != 1L]
                        ),
                        collapse = ", "
                    )
                ),
                call. = FALSE
            )
        }
    }

    time_info <- dataset__time_axis(dataset, index)
    dataset__require_ordinary_time(time_info)
    dataset__time_statistics(dataset, index, variable, time_info)
    # Calendar-native range matching is required for 360-day and other
    # non-Gregorian axes whose POSIXct values are only surrogates.
    time_idx <- cf_time__range_indices(
        time_info$values,
        time_info$coordinates,
        time
    )

    list(
        meta = meta,
        extra_dims = extra_dims,
        time_info = time_info,
        time_idx = time_idx
    )
}
# }}}

# dataset__close_handles
# dataset__close_handles {{{
dataset__close_handles <- function(urls, handles) {
    checkmate::assert_character(urls, any.missing = FALSE)
    checkmate::assert_list(handles)
    if (length(urls) != length(handles)) {
        stop("`urls` and `handles` must have the same length.", call. = FALSE)
    }
    if (!length(handles) || all(vapply(handles, is.null, logical(1L)))) {
        return(invisible(NULL))
    }

    holder <- EsgDataset$new(urls)
    dataset__adopt_handles(holder, handles)
    holder$close()
    invisible(NULL)
}
# }}}

# vim: fdm=marker :
