#' @include utils.R state-primitives.R
NULL

# Copernicus Data Store transport
CDS__DEFAULT_URL <- "https://cds.climate.copernicus.eu/api"
CDS__TERMINAL_STATUSES <- c(
    "successful",
    "failed",
    "rejected",
    "dismissed",
    "deleted"
)

# Parse the simple key-value configuration format used by both current ECMWF
# and legacy CDS client configuration files without evaluating user content.
# cds__read_config_file {{{
cds__read_config_file <- function(path) {
    path <- path.expand(path)
    if (!file.exists(path)) {
        return(list())
    }
    lines <- readLines(path, warn = FALSE)
    lines <- trimws(lines)
    lines <- lines[nzchar(lines) & !startsWith(lines, "#")]
    output <- list()
    for (line in lines) {
        separator <- regexpr(":", line, fixed = TRUE)[[1L]]
        if (separator < 1L) {
            next
        }
        name <- trimws(substr(line, 1L, separator - 1L))
        value <- trimws(substr(line, separator + 1L, nchar(line)))
        if (nzchar(name) && nzchar(value)) {
            output[[name]] <- value
        }
    }
    output
}
# }}}

# Resolve CDS configuration in the same precedence order as the official
# client while accepting the established `.cdsapirc` file as a fallback.
# cds__config {{{
cds__config <- function(require_key = TRUE) {
    checkmate::assert_flag(require_key)
    modern_path <- Sys.getenv(
        "ECMWF_DATASTORES_RC_FILE",
        unset = "~/.ecmwfdatastoresrc"
    )
    modern <- cds__read_config_file(modern_path)
    legacy <- cds__read_config_file("~/.cdsapirc")
    url <- Sys.getenv(
        "ECMWF_DATASTORES_URL",
        unset = Sys.getenv(
            "CDSAPI_URL",
            unset = state__coalesce(
                modern$url,
                state__coalesce(
                    legacy$url,
                    CDS__DEFAULT_URL
                )
            )
        )
    )
    key <- Sys.getenv(
        "ECMWF_DATASTORES_KEY",
        unset = Sys.getenv(
            "CDSAPI_KEY",
            unset = Sys.getenv(
                "CDS_API_KEY",
                # Sys.getenv evaluates fallback arguments even when a key is
                # present, so absent config files must yield a string, not NULL.
                unset = state__coalesce(
                    modern$key,
                    state__coalesce(legacy$key, "")
                )
            )
        )
    )
    url <- sub("/+$", "", url)
    if (isTRUE(require_key) && (is.null(key) || !nzchar(key))) {
        cli::cli_abort(
            c(
                "A Copernicus Data Store API key is required to retrieve ERA data.",
                "i" = paste(
                    "Set `ECMWF_DATASTORES_KEY` or add `key:` to",
                    "`~/.ecmwfdatastoresrc` or `~/.cdsapirc`."
                )
            ),
            class = c(
                "epwshiftr_cds_auth_error",
                "epwshiftr_cds_request_error"
            ),
            code = "missing_credentials"
        )
    }
    if (!is.null(key) && grepl(":", key, fixed = TRUE)) {
        cli::cli_abort(
            c(
                "The configured CDS key uses the retired `UID:key` form.",
                "i" = "Replace it with the personal access token shown in the current CDS profile."
            ),
            class = c(
                "epwshiftr_cds_auth_error",
                "epwshiftr_cds_request_error"
            ),
            code = "retired_credentials"
        )
    }
    list(url = url, key = key)
}
# }}}

# Store only a plain origin/base path; URL credentials, query strings, and
# fragments are never valid persistent provider identities.
# cds__validate_origin {{{
cds__validate_origin <- function(config) {
    checkmate::assert_list(config, names = "unique")
    if (
        !checkmate::test_string(config$url, min.chars = 1L) ||
            !grepl("^https?://[^/@?#]+(/[^?#]*)?$", config$url) ||
            (!is.null(config$key) &&
                nzchar(config$key) &&
                grepl(config$key, config$url, fixed = TRUE))
    ) {
        cli::cli_abort(
            "Provider URL must not contain credentials, queries or fragments."
        )
    }
    invisible(config$url)
}
# }}}

# Format a millisecond-precision UTC timestamp without inheriting local timezone.
# cds__timestamp {{{
cds__timestamp <- function() {
    format(state__now_utc(), "%Y-%m-%dT%H:%M:%OS3Z", tz = "UTC")
}
# }}}

# Resolve `.` and `..` URL path segments without introducing another HTTP
# dependency into the provider transport.
# cds__normalize_url_path {{{
cds__normalize_url_path <- function(url) {
    parsed <- regmatches(
        url,
        regexec("^(https?://[^/]+)(/[^?#]*)?([?#].*)?$", url)
    )[[1L]]
    if (!length(parsed)) {
        return(url)
    }
    origin <- parsed[[2L]]
    path <- state__coalesce(parsed[[3L]], "/")
    suffix <- state__coalesce(parsed[[4L]], "")
    stack <- character()
    for (part in strsplit(path, "/", fixed = TRUE)[[1L]]) {
        if (!nzchar(part) || identical(part, ".")) {
            next
        }
        if (identical(part, "..")) {
            if (length(stack)) {
                stack <- stack[-length(stack)]
            }
        } else {
            stack <- c(stack, part)
        }
    }
    paste0(origin, "/", paste(stack, collapse = "/"), suffix)
}
# }}}

# Join a relative API link from an OGC job response to its response URL.
# cds__absolute_url {{{
cds__absolute_url <- function(url, base) {
    checkmate::assert_string(url, min.chars = 1L)
    checkmate::assert_string(base, min.chars = 1L)
    if (grepl("^https?://", url, ignore.case = TRUE)) {
        return(cds__normalize_url_path(url))
    }
    base <- sub("[#?].*$", "", base)
    base_parts <- strsplit(base, "/", fixed = TRUE)[[1L]]
    origin <- paste(
        base_parts[seq_len(min(3L, length(base_parts)))],
        collapse = "/"
    )
    if (startsWith(url, "/")) {
        return(cds__normalize_url_path(paste0(origin, url)))
    }
    parent <- sub("/[^/]*$", "/", base)
    cds__normalize_url_path(paste0(parent, url))
}
# }}}

# Remove a configured secret from provider error text before it reaches logs,
# diagnostics, snapshots, or a persisted run failure.
# cds__redact {{{
cds__redact <- function(value, key = NULL) {
    value <- as.character(value)
    if (!is.null(key) && nzchar(key)) {
        value <- gsub(key, "<redacted>", value, fixed = TRUE)
    }
    value
}
# }}}

# Classify provider HTTP failures so callers can distinguish invalid
# authentication and unaccepted data terms from transient request failures.
# cds__http_error_classes {{{
cds__http_error_classes <- function(status_code, provider_message) {
    checkmate::assert_count(status_code)
    provider_message <- paste(as.character(provider_message), collapse = " ")
    if (identical(as.integer(status_code), 401L)) {
        return(c(
            "epwshiftr_cds_auth_error",
            "epwshiftr_cds_request_error"
        ))
    }
    licence_error <- identical(as.integer(status_code), 403L) &&
        grepl(
            "licen[cs]e|terms?.*(accept|agree)|(accept|agree).*terms?",
            provider_message,
            ignore.case = TRUE
        )
    if (licence_error) {
        return(c(
            "epwshiftr_cds_license_error",
            "epwshiftr_cds_request_error"
        ))
    }
    "epwshiftr_cds_request_error"
}
# }}}

# Verify a configured personal access token through the official CDS profile
# endpoint without requesting, staging, or downloading any climate dataset.
# cds__check_authentication {{{
cds__check_authentication <- function(config = cds__config(), timeout = 120) {
    checkmate::assert_list(config, names = "unique")
    response <- tryCatch(
        cds__call_http(
            "POST",
            paste0(config$url, "/profiles/v1/account/verification/pat"),
            key = config$key,
            timeout = timeout,
            base_url = config$url
        ),
        epwshiftr_cds_request_error = function(error) {
            if (
                !inherits(error, "epwshiftr_cds_auth_error") &&
                    identical(as.integer(error$status_code), 403L)
            ) {
                msg <- cds__redact(conditionMessage(error), config$key)
                cli::cli_abort(
                    "{msg}",
                    class = c(
                        "epwshiftr_cds_auth_error",
                        "epwshiftr_cds_request_error"
                    ),
                    status_code = error$status_code,
                    provider_message = error$provider_message,
                    code = state__coalesce(error$code, "HTTP_403")
                )
            }
            stop(error)
        }
    )
    invisible(identical(response$status_code, 200L))
}
# }}}

# Build the public CDS page where a user can inspect and accept the terms for
# one dataset. The package never accepts those terms on the user's behalf.
# cds__dataset_license_url {{{
cds__dataset_license_url <- function(dataset_id) {
    checkmate::assert_string(dataset_id, min.chars = 1L)
    paste0(
        "https://cds.climate.copernicus.eu/datasets/",
        dataset_id,
        "?tab=download#manage-licences"
    )
}
# }}}

# Mockable interactive session detector for license acceptance prompts.
# cds__interactive {{{
cds__interactive <- function() {
    interactive()
}
# }}}

# Display the dataset license URL and ask the user whether terms have been
# accepted on the CDS website. Never accepts terms on the user's behalf.
# cds__license_prompt {{{
cds__license_prompt <- function(dataset_id, license_url) {
    cli::cli_inform(c(
        "!" = "CDS access terms have not been accepted for dataset {.val {dataset_id}}.",
        "i" = "Review and accept them at {license_url}."
    ))
    choice <- utils::menu(
        choices = c(
            "Yes, I have accepted the terms (retry)",
            "No, cancel"
        ),
        title = "Have you accepted the dataset terms on CDS?"
    )
    identical(choice, 1L)
}
# }}}

# Execute one CDS HTTP request (JSON control or streaming file download) through
# curl::curl_fetch_stream(). Keeping the first five arguments backward-compatible
# allows existing mocked tests to bind cds__http() as the single HTTP seam.
# cds__http {{{
cds__http <- function(
    method,
    url,
    key = "",
    body = NULL,
    timeout = 120,
    target = NULL,
    base_url = NULL,
    max_bytes = if (is.null(target)) 1024^2 else Inf,
    remaining_fn = NULL,
    on_start = NULL,
    on_receive = NULL,
    on_write = NULL,
    on_finish = NULL
) {
    checkmate::assert_choice(method, c("GET", "POST", "DELETE"))
    checkmate::assert_string(url, min.chars = 1L)
    key <- state__coalesce(key, "")
    checkmate::assert_string(key)
    checkmate::assert_number(
        timeout,
        lower = .Machine$double.eps,
        finite = FALSE
    )
    if (!is.null(target)) {
        checkmate::assert_string(target, min.chars = 1L)
    }
    if (!is.null(base_url)) {
        checkmate::assert_string(base_url, min.chars = 1L)
        base_url <- sub("/+$", "", base_url)
    }
    checkmate::assert_number(max_bytes, lower = 0, finite = FALSE)

    total_remaining <- if (is.null(remaining_fn)) Inf else remaining_fn()
    effective_timeout <- min(timeout, total_remaining)
    if (effective_timeout <= 0) {
        timeout_code <- if (
            is.finite(total_remaining) && total_remaining <= timeout
        ) {
            "total_timeout"
        } else if (!is.null(target)) {
            "download_timeout"
        } else {
            "wait_timeout"
        }
        cli::cli_abort(
            "CDS request timed out ({timeout_code}).",
            class = c("epwshiftr_cds_timeout", "epwshiftr_cds_request_error"),
            code = timeout_code
        )
    }

    # Only transmit PRIVATE-TOKEN to the configured CDS API origin; never leak
    # credentials to external signed asset URLs or redirects.
    check_url <- cds__normalize_url_path(url)
    send_auth <- is.null(base_url) ||
        identical(check_url, base_url) ||
        startsWith(check_url, paste0(base_url, "/"))
    if (send_auth && !nzchar(key)) {
        cli::cli_abort(
            c(
                "A Copernicus Data Store API key is required to retrieve ERA data.",
                "i" = paste(
                    "Set `ECMWF_DATASTORES_KEY` or add `key:` to",
                    "`~/.ecmwfdatastoresrc` or `~/.cdsapirc`."
                )
            ),
            class = c(
                "epwshiftr_cds_auth_error",
                "epwshiftr_cds_request_error"
            ),
            code = "missing_credentials"
        )
    }

    # Prepare local connection before declaring an in-flight network attempt.
    con <- if (is.null(target)) {
        rawConnection(raw(), "wb")
    } else {
        file(target, "wb")
    }
    on.exit(close(con), add = TRUE)

    timeout_ms <- if (is.infinite(effective_timeout)) {
        0L
    } else {
        as.integer(min(.Machine$integer.max, ceiling(effective_timeout * 1000)))
    }
    connecttimeout_ms <- if (is.infinite(effective_timeout)) {
        30000L
    } else {
        as.integer(min(30000, ceiling(effective_timeout * 1000)))
    }
    handle <- curl::new_handle(
        timeout_ms = timeout_ms,
        connecttimeout_ms = connecttimeout_ms,
        followlocation = FALSE,
        failonerror = FALSE,
        customrequest = method,
        accept_encoding = "identity"
    )
    headers <- list(`User-Agent` = "epwshiftr")
    if (is.null(target)) {
        headers$Accept <- "application/json"
    }
    if (send_auth) {
        headers$`PRIVATE-TOKEN` <- key
    }
    if (!is.null(body)) {
        encoded <- as.character(jsonlite::toJSON(
            body,
            auto_unbox = TRUE,
            null = "null",
            na = "null"
        ))
        headers$`Content-Type` <- "application/json"
        curl::handle_setopt(handle, postfields = encoded)
    }
    do.call(curl::handle_setheaders, c(list(handle = handle), headers))

    if (!is.null(on_start)) {
        on_start()
    }

    received <- 0
    timeout_warning <- FALSE
    abort_condition <- NULL

    response <- tryCatch(
        withCallingHandlers(
            curl::curl_fetch_stream(
                url,
                function(chunk) {
                    count <- length(chunk)
                    received <<- received + count
                    if (!is.null(on_receive)) {
                        on_receive(count, received)
                    }
                    if (received > max_bytes) {
                        budget_code <- if (is.null(target)) {
                            "control_response_budget"
                        } else {
                            "file_budget"
                        }
                        cli::cli_abort(
                            "CDS response exceeded byte budget ({budget_code}).",
                            class = c(
                                "epwshiftr_cds_budget_error",
                                "epwshiftr_cds_request_error"
                            ),
                            code = budget_code
                        )
                    }
                    writeBin(chunk, con)
                    if (!is.null(on_write)) {
                        on_write(count, received)
                    }
                    TRUE
                },
                handle = handle
            ),
            warning = function(warning) {
                timeout_warning <<- timeout_warning ||
                    grepl(
                        "(Operation|Connection|Resolving) timed out|Timeout was reached",
                        conditionMessage(warning)
                    )
                invokeRestart("muffleWarning")
            }
        ),
        error = function(error) {
            if (
                inherits(error, "epwshiftr_cds_budget_error") ||
                    inherits(error, "epwshiftr_transfer_error")
            ) {
                if (!is.null(on_finish)) {
                    on_finish(error$code)
                }
                abort_condition <<- error
                return(NULL)
            }
            if (
                inherits(error, "curl_error_operation_timedout") ||
                    isTRUE(timeout_warning)
            ) {
                now_exhausted <- if (is.null(remaining_fn)) {
                    FALSE
                } else {
                    tryCatch(
                        remaining_fn() <= 0,
                        epwshiftr_transfer_error = function(e) TRUE,
                        epwshiftr_cds_timeout = function(e) TRUE
                    )
                }
                timeout_code <- if (
                    now_exhausted ||
                        (is.finite(total_remaining) &&
                            total_remaining <= timeout)
                ) {
                    "total_timeout"
                } else if (!is.null(target)) {
                    "download_timeout"
                } else {
                    "wait_timeout"
                }
                if (!is.null(on_finish)) {
                    on_finish(timeout_code)
                }
                cli::cli_abort(
                    "CDS request timed out ({timeout_code}).",
                    class = c(
                        "epwshiftr_cds_timeout",
                        "epwshiftr_cds_request_error"
                    ),
                    code = timeout_code
                )
            }
            if (!is.null(on_finish)) {
                on_finish("transport_failed")
            }
            msg <- cds__redact(conditionMessage(error), key)
            cli::cli_abort(
                "CDS request failed: {msg}",
                class = "epwshiftr_cds_request_error",
                code = "transport_failed"
            )
        }
    )

    if (!is.null(abort_condition)) {
        stop(abort_condition)
    }

    status <- as.integer(response$status_code)
    text <- ""
    parsed <- list()
    if (is.null(target)) {
        text <- rawToChar(rawConnectionValue(con))
        parsed <- if (nzchar(text)) {
            tryCatch(
                jsonlite::fromJSON(text, simplifyVector = FALSE),
                error = function(error) list(message = text)
            )
        } else {
            list()
        }
    }

    bad_status <- is.na(status) ||
        status < 200L ||
        status >= 300L ||
        (!is.null(target) && status != 200L)
    if (bad_status) {
        http_code <- paste0("HTTP_", status)
        if (!is.null(on_finish)) {
            on_finish(http_code)
        }
        provider_message <- if (is.null(target)) {
            state__coalesce(
                parsed$detail,
                state__coalesce(
                    parsed$title,
                    state__coalesce(parsed$message, text)
                )
            )
        } else {
            sprintf("HTTP %d", status)
        }
        provider_message <- paste(
            cds__redact(provider_message, key),
            collapse = " "
        )
        cli::cli_abort(
            c(
                "CDS returned HTTP {status}.",
                "x" = "{provider_message}"
            ),
            class = cds__http_error_classes(status, provider_message),
            status_code = status,
            provider_message = provider_message,
            code = http_code
        )
    }

    if (!is.null(on_finish)) {
        on_finish("received")
    }

    if (is.null(target)) {
        list(
            status_code = status,
            headers = response$headers,
            body = parsed,
            url = url
        )
    } else {
        list(
            status_code = status,
            headers = response$headers,
            url = url
        )
    }
}
# }}}

# Call cds__http() passing only the 5 core arguments when optional streaming or
# hook parameters are unused, preserving compatibility with existing mocks.
# cds__call_http {{{
cds__call_http <- function(
    method,
    url,
    key = "",
    body = NULL,
    timeout = 120,
    target = NULL,
    base_url = NULL,
    http_options = NULL
) {
    http_formals <- names(formals(cds__http))
    accepts_dots <- "..." %in% http_formals
    if (
        is.null(target) &&
            is.null(http_options) &&
            !"base_url" %in% http_formals &&
            !accepts_dots
    ) {
        return(cds__http(
            method,
            url,
            key = key,
            body = body,
            timeout = timeout
        ))
    }
    args <- list(
        method = method,
        url = url,
        key = key,
        body = body,
        timeout = timeout
    )
    if (!is.null(target)) {
        args$target <- target
    }
    if (!is.null(base_url) && ("base_url" %in% http_formals || accepts_dots)) {
        args$base_url <- base_url
    }
    if (!is.null(http_options)) {
        args <- c(args, http_options)
    }
    do.call(cds__http, args)
}
# }}}

# Return the unique link matching one OGC relation from a provider response.
# cds__link {{{
cds__link <- function(response, relation, required = TRUE) {
    checkmate::assert_string(relation, min.chars = 1L)
    checkmate::assert_flag(required)
    links <- state__coalesce(response$links, list())
    matches <- Filter(
        function(link) {
            identical(as.character(link$rel), relation) &&
                !is.null(link$href) &&
                nzchar(as.character(link$href))
        },
        links
    )
    if (length(matches) == 1L) {
        return(as.character(matches[[1L]]$href))
    }
    if (isTRUE(required)) {
        cli::cli_abort(
            "CDS response does not contain one unique {.val {relation}} link.",
            class = "epwshiftr_cds_response_error"
        )
    }
    NULL
}
# }}}

# Submit one dataset request and retain only the public job locator and ID.
# On license errors, guide interactive users to accept terms before retrying
# once; non-interactive sessions abort immediately with the license URL.
# cds__submit {{{
cds__submit <- function(
    dataset_id,
    request,
    config = cds__config(),
    timeout = 120,
    http_options = NULL
) {
    checkmate::assert_string(dataset_id, min.chars = 1L)
    checkmate::assert_list(request, names = "unique")
    url <- sprintf(
        "%s/retrieve/v1/processes/%s/execution",
        config$url,
        dataset_id
    )
    submit_once <- function() {
        cds__call_http(
            "POST",
            url,
            key = config$key,
            body = list(inputs = request),
            timeout = timeout,
            base_url = config$url,
            http_options = http_options
        )
    }
    abort_license <- function(error) {
        license_url <- cds__dataset_license_url(dataset_id)
        provider_msg <- paste(
            as.character(state__coalesce(error$provider_message, "")),
            collapse = " "
        )
        bullets <- c(
            "CDS access terms have not been accepted for dataset {.val {dataset_id}}.",
            "i" = "Review and accept them at {license_url}."
        )
        if (nzchar(provider_msg)) {
            bullets <- c(bullets, "x" = "{provider_msg}")
        }
        cli::cli_abort(
            bullets,
            class = c(
                "epwshiftr_cds_license_error",
                "epwshiftr_cds_request_error"
            ),
            status_code = error$status_code,
            provider_message = error$provider_message,
            code = state__coalesce(error$code, "HTTP_403"),
            license_url = license_url
        )
    }
    response <- tryCatch(
        submit_once(),
        epwshiftr_cds_license_error = function(error) {
            license_url <- cds__dataset_license_url(dataset_id)
            if (
                isTRUE(cds__interactive()) &&
                    isTRUE(cds__license_prompt(dataset_id, license_url))
            ) {
                return(tryCatch(
                    submit_once(),
                    epwshiftr_cds_license_error = abort_license
                ))
            }
            abort_license(error)
        }
    )
    monitor <- cds__absolute_url(
        cds__link(response$body, "monitor"),
        response$url
    )
    list(
        dataset_id = dataset_id,
        request_id = sub(".*/", "", monitor),
        monitor_url = monitor,
        status = as.character(state__coalesce(
            response$body$status,
            "accepted"
        ))
    )
}
# }}}

# Fetch one current job snapshot without retaining request parameters or auth.
# cds__status {{{
cds__status <- function(
    job,
    config = cds__config(),
    timeout = 120,
    http_options = NULL
) {
    checkmate::assert_list(job, names = "unique")
    response <- cds__call_http(
        "GET",
        job$monitor_url,
        key = config$key,
        timeout = timeout,
        base_url = config$url,
        http_options = http_options
    )
    list(
        dataset_id = job$dataset_id,
        request_id = job$request_id,
        monitor_url = job$monitor_url,
        status = as.character(response$body$status),
        links = state__coalesce(response$body$links, list()),
        message = state__coalesce(response$body$message, NULL)
    )
}
# }}}

# Determine whether a polling error represents a transient server or network
# condition that may succeed on retry, versus auth/license/terminal errors.
# cds__is_transient_poll_error {{{
cds__is_transient_poll_error <- function(error) {
    if (
        !inherits(error, "epwshiftr_cds_request_error") ||
            inherits(error, "epwshiftr_cds_auth_error") ||
            inherits(error, "epwshiftr_cds_license_error") ||
            inherits(error, "epwshiftr_cds_response_error") ||
            inherits(error, "epwshiftr_cds_processing_error") ||
            inherits(error, "epwshiftr_cds_timeout") ||
            inherits(error, "epwshiftr_cds_budget_error") ||
            inherits(error, "epwshiftr_transfer_error")
    ) {
        return(FALSE)
    }
    status <- error$status_code
    if (!is.null(status)) {
        status <- as.integer(status)
        return(status %in% c(408L, 429L) || (status >= 500L && status < 600L))
    }
    identical(error$code, "transport_failed") || is.null(error$code)
}
# }}}

# Poll one submitted job with bounded delays and transient retries, returning
# its successful snapshot.
# cds__wait {{{
cds__wait <- function(
    job,
    config = cds__config(),
    timeout = 86400,
    poll_interval = 1,
    reporter = NULL,
    backoff = TRUE,
    remaining_fn = NULL,
    http_options = NULL,
    max_retries = 3L
) {
    checkmate::assert_number(
        timeout,
        lower = .Machine$double.eps,
        finite = TRUE
    )
    checkmate::assert_number(poll_interval, lower = 0, finite = TRUE)
    checkmate::assert_flag(backoff)
    checkmate::assert_count(max_retries, positive = FALSE)
    started <- proc.time()[["elapsed"]]
    delay <- poll_interval
    transient_failures <- 0L
    status_formals <- names(formals(cds__status))

    fetch_status <- function(call_timeout) {
        if (
            is.null(http_options) &&
                !"http_options" %in% status_formals &&
                !"..." %in% status_formals
        ) {
            if ("timeout" %in% status_formals) {
                return(cds__status(
                    job,
                    config = config,
                    timeout = call_timeout
                ))
            }
            return(cds__status(job, config = config))
        }
        if (is.null(http_options)) {
            return(cds__status(job, config = config, timeout = call_timeout))
        }
        cds__status(
            job,
            config = config,
            timeout = call_timeout,
            http_options = http_options
        )
    }

    repeat {
        elapsed <- proc.time()[["elapsed"]] - started
        remaining <- timeout - elapsed
        total_remaining <- if (is.null(remaining_fn)) Inf else remaining_fn()
        if (remaining <= 0) {
            cli::cli_abort(
                "CDS request {.val {job$request_id}} did not finish within {timeout} seconds.",
                class = c(
                    "epwshiftr_cds_timeout",
                    "epwshiftr_cds_request_error"
                ),
                code = "wait_timeout"
            )
        }
        if (is.finite(total_remaining) && total_remaining <= 0) {
            cli::cli_abort(
                "CDS request {.val {job$request_id}} exceeded the total timeout.",
                class = c(
                    "epwshiftr_cds_timeout",
                    "epwshiftr_cds_request_error"
                ),
                code = "total_timeout"
            )
        }

        call_timeout <- min(remaining, total_remaining)
        current <- tryCatch(
            fetch_status(call_timeout),
            error = function(error) error
        )
        if (inherits(current, "error")) {
            if (
                cds__is_transient_poll_error(current) &&
                    transient_failures < max_retries
            ) {
                transient_failures <- transient_failures + 1L
                elapsed <- proc.time()[["elapsed"]] - started
                remaining <- timeout - elapsed
                total_remaining <- if (is.null(remaining_fn)) {
                    Inf
                } else {
                    remaining_fn()
                }
                budget <- min(remaining, total_remaining)
                if (budget <= 0) {
                    stop(current)
                }
                if (delay > 0) {
                    Sys.sleep(min(delay, budget, 30))
                }
                if (isTRUE(backoff) && delay > 0) {
                    delay <- min(delay * 1.5, 30)
                }
                next
            }
            stop(current)
        }

        transient_failures <- 0L
        if (
            length(current$status) != 1L ||
                is.na(current$status) ||
                !nzchar(current$status)
        ) {
            cli::cli_abort(
                "CDS returned a missing or malformed job status.",
                class = "epwshiftr_cds_response_error"
            )
        }
        if (identical(current$status, "successful")) {
            return(current)
        }
        if (
            current$status %in%
                setdiff(
                    CDS__TERMINAL_STATUSES,
                    "successful"
                )
        ) {
            msg <- cds__redact(current$message, config$key)
            bullets <- "CDS request {.val {current$request_id}} ended with status {.val {current$status}}."
            if (length(msg) && any(nzchar(msg))) {
                msg <- paste(msg, collapse = " ")
                bullets <- c(bullets, "x" = "{msg}")
            }
            cli::cli_abort(
                bullets,
                class = "epwshiftr_cds_processing_error",
                code = "provider_job_failed"
            )
        }
        elapsed <- proc.time()[["elapsed"]] - started
        remaining <- timeout - elapsed
        total_remaining <- if (is.null(remaining_fn)) Inf else remaining_fn()
        if (remaining <= 0) {
            cli::cli_abort(
                "CDS request {.val {current$request_id}} did not finish within {timeout} seconds.",
                class = c(
                    "epwshiftr_cds_timeout",
                    "epwshiftr_cds_request_error"
                ),
                code = "wait_timeout"
            )
        }
        if (is.finite(total_remaining) && total_remaining <= 0) {
            cli::cli_abort(
                "CDS request {.val {current$request_id}} exceeded the total timeout.",
                class = c(
                    "epwshiftr_cds_timeout",
                    "epwshiftr_cds_request_error"
                ),
                code = "total_timeout"
            )
        }
        if (!is.null(reporter)) {
            reporter$heartbeat(
                sprintf(
                    "ERA5 request %s is %s",
                    current$request_id,
                    current$status
                ),
                details = list(
                    unit_type = "reanalysis_request",
                    request_id = current$request_id,
                    status = current$status
                )
            )
            reporter$check_cancel("reanalysis")
        }
        if (delay > 0) {
            Sys.sleep(min(delay, remaining, total_remaining, 30))
        }
        if (isTRUE(backoff) && delay > 0) {
            delay <- min(delay * 1.5, 30)
        }
    }
}
# }}}

# Resolve the downloadable asset returned by one successful OGC job.
# cds__result {{{
cds__result <- function(
    job,
    config = cds__config(),
    timeout = 120,
    http_options = NULL
) {
    result_url <- cds__link(job, "results", required = FALSE)
    if (is.null(result_url)) {
        result_url <- paste0(job$monitor_url, "/results")
    }
    response <- cds__call_http(
        "GET",
        cds__absolute_url(result_url, job$monitor_url),
        key = config$key,
        timeout = timeout,
        base_url = config$url,
        http_options = http_options
    )
    asset <- response$body$asset$value
    if (is.null(asset$href)) {
        cli::cli_abort(
            "CDS result does not contain a downloadable asset.",
            class = "epwshiftr_cds_response_error",
            code = "invalid_asset_url"
        )
    }
    url <- cds__absolute_url(as.character(asset$href), response$url)
    if (!grepl("^https?://[^/@?#]+([/?#]|$)", url)) {
        cli::cli_abort(
            "CDS result asset URL is invalid.",
            class = "epwshiftr_cds_response_error",
            code = "invalid_asset_url"
        )
    }
    raw_size <- asset[["file:size"]]
    size <- if (is.null(raw_size)) {
        numeric()
    } else {
        if (
            !is.numeric(raw_size) ||
                length(raw_size) != 1L ||
                !is.finite(raw_size) ||
                raw_size < 0
        ) {
            cli::cli_abort(
                "CDS result contains an invalid asset size.",
                class = "epwshiftr_cds_response_error",
                code = "asset_size_mismatch"
            )
        }
        as.numeric(raw_size)
    }
    list(
        url = url,
        size = size,
        type = as.character(state__coalesce(
            asset$type,
            "application/octet-stream"
        ))
    )
}
# }}}

# Detect ZIP payloads from their signature because the CDS asset media type is
# not consistently specific enough to distinguish an archive from NetCDF.
# cds__is_zip_file {{{
cds__is_zip_file <- function(path) {
    checkmate::assert_file_exists(path)
    signature <- readBin(path, what = "raw", n = 4L)
    length(signature) >= 4L &&
        identical(
            as.integer(signature[seq_len(4L)]),
            c(0x50L, 0x4bL, 0x03L, 0x04L)
        )
}
# }}}

# Extract the single NetCDF member returned for one variable-sized CDS request.
# Archive paths are validated before extraction so provider filenames cannot
# escape the temporary directory or silently select an unrelated member.
# cds__extract_netcdf_archive {{{
cds__extract_netcdf_archive <- function(archive, directory) {
    checkmate::assert_file_exists(archive)
    checkmate::assert_directory_exists(directory)
    manifest <- tryCatch(
        utils::unzip(archive, list = TRUE),
        error = function(error) {
            msg <- conditionMessage(error)
            cli::cli_abort(
                "CDS returned an unreadable ZIP archive: {msg}",
                class = "epwshiftr_cds_response_error"
            )
        }
    )
    members <- manifest$Name[grepl("[.]nc$", manifest$Name, ignore.case = TRUE)]
    safe_member <- length(members) == 1L &&
        identical(basename(members), members) &&
        !grepl("[\\\\/]", members)
    if (!safe_member) {
        cli::cli_abort(
            "CDS ZIP results must contain one top-level NetCDF file.",
            class = "epwshiftr_cds_response_error"
        )
    }
    extracted <- tryCatch(
        utils::unzip(
            archive,
            files = members,
            exdir = directory,
            junkpaths = TRUE
        ),
        error = function(error) {
            msg <- conditionMessage(error)
            cli::cli_abort(
                "CDS NetCDF extraction failed: {msg}",
                class = "epwshiftr_cds_response_error"
            )
        }
    )
    if (length(extracted) != 1L || !file.exists(extracted)) {
        cli::cli_abort(
            "CDS ZIP extraction did not produce one NetCDF file.",
            class = "epwshiftr_cds_response_error"
        )
    }
    normalizePath(extracted, winslash = "/", mustWork = TRUE)
}
# }}}

# Download one result atomically through the single cds__http() seam and verify
# its declared size when available, cleaning up partial files on any failure.
# cds__download {{{
cds__download <- function(
    asset,
    target,
    config = cds__config(),
    timeout = Inf,
    extract_zip = TRUE,
    part_path = NULL,
    http_options = NULL
) {
    checkmate::assert_list(asset, names = "unique")
    checkmate::assert_string(target, min.chars = 1L)
    checkmate::assert_flag(extract_zip)
    if (
        is.null(asset$url) ||
            !grepl("^https?://[^/@?#]+([/?#]|$)", asset$url)
    ) {
        cli::cli_abort(
            "CDS result asset URL is invalid.",
            class = "epwshiftr_cds_download_error",
            code = "invalid_asset_url"
        )
    }
    dir.create(dirname(target), recursive = TRUE, showWarnings = FALSE)
    temporary <- if (is.null(part_path)) {
        tempfile(tmpdir = dirname(target), fileext = ".part")
    } else {
        part_path
    }
    on.exit(
        if (file.exists(temporary)) unlink(temporary, force = TRUE),
        add = TRUE
    )
    args <- c(
        list(
            method = "GET",
            url = asset$url,
            key = state__coalesce(config$key, ""),
            timeout = timeout,
            target = temporary,
            base_url = config$url
        ),
        state__coalesce(http_options, list())
    )
    do.call(cds__http, args)
    actual_size <- file.info(temporary)$size
    if (
        length(asset$size) &&
            is.finite(asset$size) &&
            !identical(as.numeric(actual_size), as.numeric(asset$size))
    ) {
        cli::cli_abort(
            "CDS result size does not match the provider manifest.",
            class = "epwshiftr_cds_download_error",
            code = "asset_size_mismatch"
        )
    }
    completed <- temporary
    if (isTRUE(extract_zip) && cds__is_zip_file(temporary)) {
        extraction_directory <- tempfile(
            "cds-netcdf-",
            tmpdir = dirname(target)
        )
        dir.create(extraction_directory)
        on.exit(
            unlink(extraction_directory, recursive = TRUE, force = TRUE),
            add = TRUE
        )
        completed <- cds__extract_netcdf_archive(
            temporary,
            extraction_directory
        )
    }
    if (file.exists(target)) {
        unlink(target, force = TRUE)
    }
    if (!file.rename(completed, target)) {
        cli::cli_abort(
            "Could not move the completed CDS result into place.",
            class = "epwshiftr_cds_download_error",
            code = "asset_publish_failed"
        )
    }
    normalizePath(target, winslash = "/", mustWork = TRUE)
}
# }}}

# Run the complete CDS submit, wait, result, and download sequence for one
# variable-sized request. Splitting ERA fields into separate jobs keeps errors
# attributable and avoids grouped archive outputs.
# cds__retrieve {{{
cds__retrieve <- function(
    dataset_id,
    request,
    target,
    config = cds__config(),
    reporter = NULL,
    timeout = 86400,
    poll_interval = 1,
    overwrite = FALSE
) {
    checkmate::assert_flag(overwrite)
    if (file.exists(target) && !isTRUE(overwrite)) {
        return(list(
            path = normalizePath(target, winslash = "/", mustWork = TRUE),
            job = NULL,
            reused = TRUE
        ))
    }
    submitted <- cds__submit(dataset_id, request, config = config)
    completed <- tryCatch(
        cds__wait(
            submitted,
            config = config,
            timeout = timeout,
            poll_interval = poll_interval,
            reporter = reporter
        ),
        epwshiftr_shift_cancelled = function(error) {
            try(cds__cancel(submitted, config = config), silent = TRUE)
            stop(error)
        }
    )
    asset <- cds__result(completed, config = config)
    path <- cds__download(asset, target, config = config)
    list(path = path, job = completed, reused = FALSE)
}
# }}}

# Cancel one provider job when a future batch integration has a remote request
# still in progress. Completed jobs are left untouched.
# cds__cancel {{{
cds__cancel <- function(job, config = cds__config()) {
    response <- cds__call_http(
        "DELETE",
        job$monitor_url,
        key = config$key,
        base_url = config$url
    )
    invisible(response$body)
}
# }}}

# vim: fdm=marker :
