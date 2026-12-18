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

# Abort with a consistent typed error whenever a CDS request requires an API
# key that is not configured in the environment or credential files.
# cds__abort_missing_credentials {{{
cds__abort_missing_credentials <- function() {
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
        cds__abort_missing_credentials()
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
cds__check_authentication <- function(
    config = cds__config(),
    timeout = 120,
    transport = cds__default_transport()
) {
    checkmate::assert_list(config, names = "unique")
    cds__assert_transport(transport)
    response <- tryCatch(
        transport$request_json(
            method = "POST",
            url = paste0(config$url, "/profiles/v1/account/verification/pat"),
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

# Construct an explicit CDS transport port exposing separate JSON control and
# streaming binary download operations.
# cds__transport_port {{{
cds__transport_port <- function(request_json, download_stream) {
    checkmate::assert_function(request_json)
    checkmate::assert_function(download_stream)
    structure(
        list(
            request_json = request_json,
            download_stream = download_stream
        ),
        class = "epwshiftr_cds_transport"
    )
}
# }}}

# Verify that an injected CDS transport implements the port contract before
# performing any control or asset transfer operation.
# cds__assert_transport {{{
cds__assert_transport <- function(transport) {
    if (
        !is.list(transport) ||
            !is.function(transport$request_json) ||
            !is.function(transport$download_stream)
    ) {
        cli::cli_abort(
            "`transport` must provide `request_json()` and `download_stream()` functions."
        )
    }
    invisible(transport)
}
# }}}

# Invoke one optional observer callback when the caller attached stream
# accounting hooks to a CDS transport operation.
# cds__curl_notify {{{
cds__curl_notify <- function(observer, event, ...) {
    if (!is.null(observer) && is.function(observer[[event]])) {
        observer[[event]](...)
    }
    invisible(NULL)
}
# }}}

# Validate transport arguments, enforce timeout and origin-scoped credentials,
# and build a configured curl handle for one CDS HTTP request.
# cds__curl_prepare_handle {{{
cds__curl_prepare_handle <- function(
    method,
    url,
    key = "",
    body = NULL,
    timeout = 120,
    base_url = NULL,
    remaining_fn = NULL,
    timeout_code_default = "wait_timeout",
    accept_json = TRUE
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
    if (!is.null(base_url)) {
        checkmate::assert_string(base_url, min.chars = 1L)
        base_url <- sub("/+$", "", base_url)
    }

    total_remaining <- if (is.null(remaining_fn)) Inf else remaining_fn()
    effective_timeout <- min(timeout, total_remaining)
    if (effective_timeout <= 0) {
        timeout_code <- if (
            is.finite(total_remaining) && total_remaining <= timeout
        ) {
            "total_timeout"
        } else {
            timeout_code_default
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
        cds__abort_missing_credentials()
    }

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
    if (isTRUE(accept_json)) {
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

    list(
        handle = handle,
        key = key,
        total_remaining = total_remaining
    )
}
# }}}

# Stream one prepared curl handle into an open connection while enforcing byte
# budgets, observer notifications, and timeout or transport error classes.
# cds__curl_stream {{{
cds__curl_stream <- function(
    url,
    handle,
    con,
    key,
    max_bytes,
    budget_code,
    timeout,
    total_remaining,
    remaining_fn,
    timeout_code_default,
    observer = NULL
) {
    cds__curl_notify(observer, "on_start")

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
                    cds__curl_notify(observer, "on_receive", count, received)
                    if (received > max_bytes) {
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
                    cds__curl_notify(observer, "on_write", count, received)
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
                cds__curl_notify(observer, "on_finish", error$code)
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
                } else {
                    timeout_code_default
                }
                cds__curl_notify(observer, "on_finish", timeout_code)
                cli::cli_abort(
                    "CDS request timed out ({timeout_code}).",
                    class = c(
                        "epwshiftr_cds_timeout",
                        "epwshiftr_cds_request_error"
                    ),
                    code = timeout_code
                )
            }
            cds__curl_notify(observer, "on_finish", "transport_failed")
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

    response
}
# }}}

# Execute one JSON control-plane request through curl::curl_fetch_stream(),
# parsing provider responses and redacting secrets before error reporting.
# cds__curl_request_json {{{
cds__curl_request_json <- function(
    method,
    url,
    key = "",
    body = NULL,
    timeout = 120,
    base_url = NULL,
    max_bytes = 1024^2,
    remaining_fn = NULL,
    observer = NULL
) {
    checkmate::assert_number(max_bytes, lower = 0, finite = FALSE)
    prepared <- cds__curl_prepare_handle(
        method = method,
        url = url,
        key = key,
        body = body,
        timeout = timeout,
        base_url = base_url,
        remaining_fn = remaining_fn,
        timeout_code_default = "wait_timeout",
        accept_json = TRUE
    )

    con <- rawConnection(raw(), "wb")
    on.exit(close(con), add = TRUE)

    response <- cds__curl_stream(
        url = url,
        handle = prepared$handle,
        con = con,
        key = prepared$key,
        max_bytes = max_bytes,
        budget_code = "control_response_budget",
        timeout = timeout,
        total_remaining = prepared$total_remaining,
        remaining_fn = remaining_fn,
        timeout_code_default = "wait_timeout",
        observer = observer
    )

    status <- as.integer(response$status_code)
    text <- rawToChar(rawConnectionValue(con))
    parsed <- if (nzchar(text)) {
        tryCatch(
            jsonlite::fromJSON(text, simplifyVector = FALSE),
            error = function(error) list(message = text)
        )
    } else {
        list()
    }

    if (is.na(status) || status < 200L || status >= 300L) {
        http_code <- paste0("HTTP_", status)
        cds__curl_notify(observer, "on_finish", http_code)
        provider_message <- state__coalesce(
            parsed$detail,
            state__coalesce(
                parsed$title,
                state__coalesce(parsed$message, text)
            )
        )
        provider_message <- paste(
            cds__redact(provider_message, prepared$key),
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

    cds__curl_notify(observer, "on_finish", "received")
    list(
        status_code = status,
        headers = response$headers,
        body = parsed,
        url = url
    )
}
# }}}

# Stream one binary asset directly to a local file through curl, enforcing
# strict HTTP 200 responses, non-redirect policy, and byte/time budgets.
# cds__curl_download_stream {{{
cds__curl_download_stream <- function(
    url,
    target,
    key = "",
    timeout = Inf,
    base_url = NULL,
    max_bytes = Inf,
    remaining_fn = NULL,
    observer = NULL
) {
    checkmate::assert_string(target, min.chars = 1L)
    checkmate::assert_number(max_bytes, lower = 0, finite = FALSE)
    prepared <- cds__curl_prepare_handle(
        method = "GET",
        url = url,
        key = key,
        body = NULL,
        timeout = timeout,
        base_url = base_url,
        remaining_fn = remaining_fn,
        timeout_code_default = "download_timeout",
        accept_json = FALSE
    )

    con <- file(target, "wb")
    on.exit(close(con), add = TRUE)

    response <- cds__curl_stream(
        url = url,
        handle = prepared$handle,
        con = con,
        key = prepared$key,
        max_bytes = max_bytes,
        budget_code = "file_budget",
        timeout = timeout,
        total_remaining = prepared$total_remaining,
        remaining_fn = remaining_fn,
        timeout_code_default = "download_timeout",
        observer = observer
    )

    status <- as.integer(response$status_code)
    if (!identical(status, 200L)) {
        http_code <- paste0("HTTP_", status)
        cds__curl_notify(observer, "on_finish", http_code)
        provider_message <- sprintf("HTTP %d", status)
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

    cds__curl_notify(observer, "on_finish", "received")
    list(
        status_code = status,
        headers = response$headers,
        url = url
    )
}
# }}}

# Create the default curl-backed CDS transport adapter implementing separate
# JSON control requests and binary file downloads.
# cds__curl_transport {{{
cds__curl_transport <- function() {
    cds__transport_port(
        request_json = cds__curl_request_json,
        download_stream = cds__curl_download_stream
    )
}
# }}}

# Return the active CDS transport adapter; tests can inject a fake transport
# explicitly or override this seam for high-level retrieval entry points.
# cds__default_transport {{{
cds__default_transport <- function() {
    cds__curl_transport()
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
    max_bytes = 1024^2,
    remaining_fn = NULL,
    observer = NULL,
    transport = cds__default_transport()
) {
    checkmate::assert_string(dataset_id, min.chars = 1L)
    checkmate::assert_list(request, names = "unique")
    cds__assert_transport(transport)
    url <- sprintf(
        "%s/retrieve/v1/processes/%s/execution",
        config$url,
        dataset_id
    )
    submit_once <- function() {
        transport$request_json(
            method = "POST",
            url = url,
            key = config$key,
            body = list(inputs = request),
            timeout = timeout,
            base_url = config$url,
            max_bytes = max_bytes,
            remaining_fn = remaining_fn,
            observer = observer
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
    max_bytes = 1024^2,
    remaining_fn = NULL,
    observer = NULL,
    transport = cds__default_transport()
) {
    checkmate::assert_list(job, names = "unique")
    cds__assert_transport(transport)
    response <- transport$request_json(
        method = "GET",
        url = job$monitor_url,
        key = config$key,
        timeout = timeout,
        base_url = config$url,
        max_bytes = max_bytes,
        remaining_fn = remaining_fn,
        observer = observer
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

# Classify errors guaranteed to have occurred before CDS accepted a remote job
# so interrupted submissions can safely transition to failed rather than ambiguous.
# cds__is_pre_job_rejection {{{
cds__is_pre_job_rejection <- function(error) {
    if (!inherits(error, "condition")) {
        return(FALSE)
    }
    inherits(error, "epwshiftr_cds_license_error") ||
        inherits(error, "epwshiftr_cds_auth_error") ||
        (inherits(error, "epwshiftr_cds_request_error") &&
            !is.null(error$status_code) &&
            as.integer(error$status_code) %in%
                c(400L, 401L, 403L, 404L, 422L))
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
    max_bytes = 1024^2,
    observer = NULL,
    max_retries = 3L,
    transport = cds__default_transport()
) {
    checkmate::assert_number(
        timeout,
        lower = .Machine$double.eps,
        finite = TRUE
    )
    checkmate::assert_number(poll_interval, lower = 0, finite = TRUE)
    checkmate::assert_flag(backoff)
    checkmate::assert_count(max_retries, positive = FALSE)
    cds__assert_transport(transport)
    started <- proc.time()[["elapsed"]]
    delay <- poll_interval
    transient_failures <- 0L

    check_wait_budget <- function(request_id) {
        elapsed <- proc.time()[["elapsed"]] - started
        remaining <- timeout - elapsed
        total_remaining <- if (is.null(remaining_fn)) Inf else remaining_fn()
        if (remaining <= 0) {
            cli::cli_abort(
                "CDS request {.val {request_id}} did not finish within {timeout} seconds.",
                class = c(
                    "epwshiftr_cds_timeout",
                    "epwshiftr_cds_request_error"
                ),
                code = "wait_timeout"
            )
        }
        if (is.finite(total_remaining) && total_remaining <= 0) {
            cli::cli_abort(
                "CDS request {.val {request_id}} exceeded the total timeout.",
                class = c(
                    "epwshiftr_cds_timeout",
                    "epwshiftr_cds_request_error"
                ),
                code = "total_timeout"
            )
        }
        list(remaining = remaining, total_remaining = total_remaining)
    }

    repeat {
        budget <- check_wait_budget(job$request_id)
        remaining <- budget$remaining
        total_remaining <- budget$total_remaining

        call_timeout <- min(remaining, total_remaining)
        current <- tryCatch(
            cds__status(
                job,
                config = config,
                timeout = call_timeout,
                max_bytes = max_bytes,
                remaining_fn = remaining_fn,
                observer = observer,
                transport = transport
            ),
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
        budget <- check_wait_budget(current$request_id)
        remaining <- budget$remaining
        total_remaining <- budget$total_remaining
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
    max_bytes = 1024^2,
    remaining_fn = NULL,
    observer = NULL,
    transport = cds__default_transport()
) {
    cds__assert_transport(transport)
    result_url <- cds__link(job, "results", required = FALSE)
    if (is.null(result_url)) {
        result_url <- paste0(job$monitor_url, "/results")
    }
    response <- transport$request_json(
        method = "GET",
        url = cds__absolute_url(result_url, job$monitor_url),
        key = config$key,
        timeout = timeout,
        base_url = config$url,
        max_bytes = max_bytes,
        remaining_fn = remaining_fn,
        observer = observer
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

# Download one result atomically through the CDS transport port and verify
# its declared size when available, cleaning up partial files on any failure.
# cds__download {{{
cds__download <- function(
    asset,
    target,
    config = cds__config(),
    timeout = Inf,
    extract_zip = TRUE,
    part_path = NULL,
    max_bytes = Inf,
    remaining_fn = NULL,
    observer = NULL,
    transport = cds__default_transport()
) {
    checkmate::assert_list(asset, names = "unique")
    checkmate::assert_string(target, min.chars = 1L)
    checkmate::assert_flag(extract_zip)
    cds__assert_transport(transport)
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
    max_attempts <- 3L
    for (attempt in seq_len(max_attempts)) {
        if (file.exists(temporary)) {
            unlink(temporary, force = TRUE, expand = FALSE)
        }
        err <- tryCatch(
            {
                transport$download_stream(
                    url = asset$url,
                    target = temporary,
                    key = state__coalesce(config$key, ""),
                    timeout = timeout,
                    base_url = config$url,
                    max_bytes = max_bytes,
                    remaining_fn = remaining_fn,
                    observer = observer
                )
                NULL
            },
            epwshiftr_cds_request_error = function(e) e
        )
        if (is.null(err)) {
            break
        }
        retryable <- identical(err$code, "transport_failed") &&
            !inherits(err, "epwshiftr_cds_timeout") &&
            !inherits(err, "epwshiftr_cds_auth_error") &&
            attempt < max_attempts
        if (!retryable) {
            stop(err)
        }
        wait_s <- as.numeric(attempt)
        if (is.function(remaining_fn)) {
            rem <- remaining_fn()
            if (is.finite(rem) && rem <= 0) {
                stop(err)
            }
            if (is.finite(rem)) {
                wait_s <- min(wait_s, rem)
            }
        }
        Sys.sleep(wait_s)
    }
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
    # Publish atomically via same-directory rename so an existing valid target is
    # never destroyed before replacement; fall back to overwrite copy only if
    # rename fails (for example on Windows overwrite semantics).
    published <- suppressWarnings(file.rename(completed, target))
    if (!isTRUE(published)) {
        published <- suppressWarnings(file.copy(
            completed,
            target,
            overwrite = TRUE
        ))
    }
    if (!isTRUE(published)) {
        cli::cli_abort(
            "Could not move the completed CDS result into place.",
            class = "epwshiftr_cds_download_error",
            code = "asset_publish_failed"
        )
    }
    normalizePath(target, winslash = "/", mustWork = TRUE)
}
# }}}

# Execute one CDS job lifecycle (submit -> optional locator persistence -> wait
# -> result -> download -> checksum) with caller-supplied hooks and transport
# controls so all CDS callers share one workflow.
# cds__execute_job {{{
cds__execute_job <- function(
    dataset_id,
    request,
    target,
    config = cds__config(),
    job = NULL,
    submit_timeout = 120,
    wait_timeout = 86400,
    result_timeout = 120,
    download_timeout = Inf,
    poll_interval = 1,
    backoff = TRUE,
    max_retries = 3L,
    reporter = NULL,
    extract_zip = TRUE,
    part_path = NULL,
    max_control_bytes = 1024^2,
    max_file_bytes = Inf,
    remaining_fn = NULL,
    observer_factory = NULL,
    hooks = list(),
    cancel_on_interrupt = FALSE,
    compute_checksum = TRUE,
    transport = cds__default_transport()
) {
    checkmate::assert_string(target, min.chars = 1L)
    checkmate::assert_list(hooks)
    checkmate::assert_flag(cancel_on_interrupt)
    checkmate::assert_flag(compute_checksum)
    cds__assert_transport(transport)
    allowed_hooks <- c(
        "before_submit",
        "on_submit_error",
        "on_submitted",
        "on_completed",
        "before_download",
        "on_downloaded",
        "on_retrieval_error"
    )
    if (length(hooks)) {
        unknown_hooks <- setdiff(names(hooks), allowed_hooks)
        if (is.null(names(hooks)) || length(unknown_hooks)) {
            cli::cli_abort(
                "Unknown CDS job lifecycle hook(s): {.val {unknown_hooks}}."
            )
        }
    }
    phase_observer <- function(phase) {
        if (is.null(observer_factory)) {
            NULL
        } else {
            observer_factory(phase)
        }
    }

    if (is.null(job)) {
        if (!is.null(hooks$before_submit)) {
            hooks$before_submit()
        }
        submitted <- tryCatch(
            cds__submit(
                dataset_id,
                request,
                config = config,
                timeout = submit_timeout,
                max_bytes = max_control_bytes,
                remaining_fn = remaining_fn,
                observer = phase_observer("submit"),
                transport = transport
            ),
            error = function(error) {
                if (!is.null(hooks$on_submit_error)) {
                    hooks$on_submit_error(
                        error,
                        cds__is_pre_job_rejection(error)
                    )
                }
                stop(error)
            }
        )
        job <- submitted
        if (!is.null(hooks$on_submitted)) {
            persisted <- hooks$on_submitted(submitted)
            if (!is.null(persisted)) {
                job <- persisted
            }
        }
    }

    run_retrieval <- function() {
        wait_once <- function() {
            cds__wait(
                job,
                config = config,
                timeout = wait_timeout,
                poll_interval = poll_interval,
                reporter = reporter,
                backoff = backoff,
                remaining_fn = remaining_fn,
                max_bytes = max_control_bytes,
                observer = phase_observer("poll"),
                max_retries = max_retries,
                transport = transport
            )
        }
        completed <- if (isTRUE(cancel_on_interrupt)) {
            tryCatch(
                wait_once(),
                epwshiftr_shift_cancelled = function(error) {
                    try(
                        cds__cancel(
                            job,
                            config = config,
                            transport = transport
                        ),
                        silent = TRUE
                    )
                    stop(error)
                }
            )
        } else {
            wait_once()
        }
        if (!is.null(hooks$on_completed)) {
            hooks$on_completed(completed)
        }
        asset <- cds__result(
            completed,
            config = config,
            timeout = result_timeout,
            max_bytes = max_control_bytes,
            remaining_fn = remaining_fn,
            observer = phase_observer("result"),
            transport = transport
        )
        if (!is.null(hooks$before_download)) {
            hooks$before_download(asset)
        }
        downloaded_path <- cds__download(
            asset,
            target,
            config = config,
            timeout = download_timeout,
            extract_zip = extract_zip,
            part_path = part_path,
            max_bytes = max_file_bytes,
            remaining_fn = remaining_fn,
            observer = phase_observer("download"),
            transport = transport
        )
        path <- if (checkmate::test_string(downloaded_path, min.chars = 1L)) {
            downloaded_path
        } else {
            target
        }
        bytes <- if (file.exists(path)) file.info(path)$size else NA_real_
        sha256 <- if (isTRUE(compute_checksum)) checksum_file(path) else NULL
        result <- list(
            path = path,
            job = completed,
            asset = asset,
            bytes = bytes,
            sha256 = sha256
        )
        if (!is.null(hooks$on_downloaded)) {
            hooks$on_downloaded(result)
        }
        result
    }

    if (is.null(hooks$on_retrieval_error)) {
        run_retrieval()
    } else {
        tryCatch(
            run_retrieval(),
            error = function(error) {
                hooks$on_retrieval_error(error)
                stop(error)
            }
        )
    }
}
# }}}

# Verify whether a cached local asset satisfies optional byte-size and SHA-256
# expectations before reusing it without network calls.
# cds__verify_cached_asset {{{
cds__verify_cached_asset <- function(
    target,
    expected_sha256 = NULL,
    expected_bytes = NULL
) {
    if (!file.exists(target)) {
        return(FALSE)
    }
    if (!is.null(expected_bytes)) {
        size <- file.info(target)$size
        if (
            is.na(size) ||
                !identical(as.numeric(size), as.numeric(expected_bytes))
        ) {
            return(FALSE)
        }
    }
    is.null(expected_sha256) ||
        identical(checksum_file(target), expected_sha256)
}
# }}}

# Classify a CDS retrieval error or interrupt into durable state metadata
# (phase, pre-job rejection, stable code, redacted message, suggested state).
# cds__classify_failure {{{
cds__classify_failure <- function(
    error,
    phase = "retrieve",
    key = NULL,
    interrupted = FALSE
) {
    pre_job <- !isTRUE(interrupted) && cds__is_pre_job_rejection(error)
    code <- if (isTRUE(interrupted)) {
        "interrupted"
    } else if (inherits(error, "epwshiftr_transfer_error")) {
        error$code
    } else if (!is.null(error$code) && nzchar(as.character(error$code))) {
        as.character(error$code)
    } else {
        "transport_failed"
    }
    suggested_state <- if (identical(phase, "submit") && !pre_job) {
        "ambiguous"
    } else if (grepl("budget|timeout", code)) {
        "budget_exhausted"
    } else {
        "failed"
    }
    list(
        error = error,
        phase = phase,
        pre_job_rejected = pre_job,
        code = code,
        redacted_message = if (isTRUE(interrupted)) {
            "interrupted"
        } else {
            cds__redact(conditionMessage(error), key)
        },
        suggested_state = suggested_state,
        interrupted = isTRUE(interrupted)
    )
}
# }}}

# Execute a durable CDS retrieval with checksum-verified reuse, existing-job
# resumption, ambiguous-submission protection, optional cross-process locking,
# pre-job rejection classification, and standardized lifecycle callbacks.
# cds__retrieve_durable {{{
cds__retrieve_durable <- function(
    dataset_id,
    request,
    target,
    config = NULL,
    state = NULL,
    overwrite = FALSE,
    lock_path = NULL,
    lock_timeout = 86400,
    on_corrupt_cache = c("redownload", "fail"),
    on_ambiguous = c("abort", "return"),
    ambiguous_detail = NULL,
    error_mode = c("abort", "capture"),
    callbacks = list(),
    executor = NULL,
    transport = NULL,
    ...
) {
    checkmate::assert_string(target, min.chars = 1L)
    checkmate::assert_flag(overwrite)
    checkmate::assert_list(callbacks)
    on_corrupt_cache <- match.arg(on_corrupt_cache)
    on_ambiguous <- match.arg(on_ambiguous)
    error_mode <- match.arg(error_mode)
    allowed <- c(
        "before_attempt",
        "on_corrupt",
        "before_submit",
        "on_submitted",
        "on_completed",
        "before_download",
        "on_downloaded",
        "on_failure"
    )
    if (length(callbacks)) {
        unknown <- setdiff(names(callbacks), allowed)
        if (is.null(names(callbacks)) || length(unknown)) {
            cli::cli_abort(
                "Unknown CDS durable retrieval callback(s): {.val {unknown}}."
            )
        }
    }
    outcome <- function(
        ok,
        status,
        reused = FALSE,
        path = NULL,
        job = NULL,
        asset = NULL,
        bytes = NA_real_,
        sha256 = NULL,
        error = NULL
    ) {
        list(
            ok = ok,
            status = status,
            reused = reused,
            path = path,
            job = job,
            asset = asset,
            bytes = bytes,
            sha256 = sha256,
            error = error
        )
    }

    run_once <- function() {
        existing_job <- NULL
        if (is.null(state)) {
            if (!isTRUE(overwrite) && file.exists(target)) {
                return(outcome(
                    TRUE,
                    "reused",
                    reused = TRUE,
                    path = normalizePath(
                        target,
                        winslash = "/",
                        mustWork = TRUE
                    ),
                    bytes = file.info(target)$size
                ))
            }
        } else {
            status <- state__coalesce(state$status, "not_submitted")
            existing_job <- state$job
            if (!isTRUE(overwrite) && identical(status, "downloaded")) {
                if (
                    cds__verify_cached_asset(
                        target,
                        state$expected_sha256,
                        state$expected_bytes
                    )
                ) {
                    return(outcome(
                        TRUE,
                        "reused",
                        reused = TRUE,
                        path = normalizePath(
                            target,
                            winslash = "/",
                            mustWork = TRUE
                        ),
                        job = existing_job,
                        bytes = state$expected_bytes,
                        sha256 = state$expected_sha256
                    ))
                }
                if (identical(on_corrupt_cache, "fail")) {
                    if (is.function(callbacks$on_corrupt)) {
                        callbacks$on_corrupt()
                    }
                    return(outcome(
                        FALSE,
                        "corrupt_cache",
                        job = existing_job,
                        error = "cached_asset_changed"
                    ))
                }
            }
            if (
                identical(status, "ambiguous") ||
                    (is.null(existing_job) &&
                        !status %in% c("not_submitted", "failed"))
            ) {
                if (identical(on_ambiguous, "abort")) {
                    if (
                        checkmate::test_string(ambiguous_detail, min.chars = 1L)
                    ) {
                        cli::cli_abort(
                            "CDS submission needs review; no remote locator was recorded. Receipt: {.path {ambiguous_detail}}."
                        )
                    }
                    cli::cli_abort(
                        "CDS submission needs review; no remote locator was recorded."
                    )
                }
                return(outcome(FALSE, "ambiguous"))
            }
        }

        if (is.function(callbacks$before_attempt)) {
            callbacks$before_attempt()
        }
        if (!is.null(executor)) {
            out <- executor(dataset_id, request, target)
            return(outcome(
                TRUE,
                if (isTRUE(out$reused)) "reused" else "downloaded",
                reused = isTRUE(out$reused),
                path = out$path,
                job = out$job,
                bytes = out$bytes,
                sha256 = out$sha256
            ))
        }

        resolved_config <- if (is.null(config)) {
            cds__config()
        } else if (is.function(config)) {
            config()
        } else {
            config
        }
        resolved_transport <- if (is.null(transport)) {
            cds__default_transport()
        } else {
            transport
        }
        phase <- if (is.null(existing_job)) "pre_submit" else "retrieve"
        hooks <- c(
            list(
                before_submit = function() {
                    if (is.function(callbacks$before_submit)) {
                        callbacks$before_submit()
                    }
                    phase <<- "submit"
                },
                on_submitted = function(submitted) {
                    persisted <- if (is.function(callbacks$on_submitted)) {
                        callbacks$on_submitted(submitted)
                    }
                    phase <<- "retrieve"
                    persisted
                }
            ),
            callbacks[intersect(
                names(callbacks),
                c("on_completed", "before_download", "on_downloaded")
            )]
        )

        execute_once <- function() {
            executed <- cds__execute_job(
                dataset_id = dataset_id,
                request = request,
                target = target,
                config = resolved_config,
                job = existing_job,
                hooks = hooks,
                transport = resolved_transport,
                ...
            )
            outcome(
                TRUE,
                "downloaded",
                path = executed$path,
                job = executed$job,
                asset = executed$asset,
                bytes = executed$bytes,
                sha256 = executed$sha256
            )
        }
        handle_failure <- function(error, interrupted = FALSE) {
            info <- cds__classify_failure(
                error,
                phase = phase,
                key = resolved_config$key,
                interrupted = interrupted
            )
            if (is.function(callbacks$on_failure)) {
                callbacks$on_failure(info)
            }
            if (identical(error_mode, "capture")) {
                return(outcome(
                    FALSE,
                    info$suggested_state,
                    job = existing_job,
                    error = info
                ))
            }
            stop(error)
        }

        if (identical(error_mode, "capture")) {
            tryCatch(
                execute_once(),
                error = function(error) handle_failure(error, FALSE),
                interrupt = function(error) handle_failure(error, TRUE)
            )
        } else {
            tryCatch(
                execute_once(),
                error = function(error) handle_failure(error, FALSE)
            )
        }
    }

    if (!is.null(lock_path)) {
        state__with_lock(lock_path, run_once(), timeout = max(30, lock_timeout))
    } else {
        run_once()
    }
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
    overwrite = FALSE,
    transport = cds__default_transport()
) {
    res <- cds__retrieve_durable(
        dataset_id = dataset_id,
        request = request,
        target = target,
        config = config,
        overwrite = overwrite,
        wait_timeout = timeout,
        poll_interval = poll_interval,
        reporter = reporter,
        cancel_on_interrupt = TRUE,
        compute_checksum = FALSE,
        transport = transport
    )
    list(path = res$path, job = res$job, reused = res$reused)
}
# }}}

# Cancel one provider job when a future batch integration has a remote request
# still in progress. Completed jobs are left untouched.
# cds__cancel {{{
cds__cancel <- function(
    job,
    config = cds__config(),
    transport = cds__default_transport()
) {
    cds__assert_transport(transport)
    response <- transport$request_json(
        method = "DELETE",
        url = job$monitor_url,
        key = config$key,
        base_url = config$url
    )
    invisible(response$body)
}
# }}}

# vim: fdm=marker :
